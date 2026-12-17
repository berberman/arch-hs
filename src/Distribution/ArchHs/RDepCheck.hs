{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}

module Distribution.ArchHs.RDepCheck
  ( DepSrc (..),
    ReverseDep (..),
    SkippedReverseDep (..),
    prettySkippedReverseDep,
    ReverseIndex,
    reverseDependencyIndex,
    reverseDependents,
    reverseCheckOwners,
    rangesForTarget,
    reverseDependencyPackages,
    reverseDependencyRanges,
    reverseDependencyRangesWithSkips,
    reverseDependencyRangesWithCandidates,
    reverseDependencyRangesFrom,
    reverseDepFails,
    versionFailures,
  )
where

import Control.Monad (forM, unless)
import Data.Either (partitionEithers)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Distribution.ArchHs.DepCheck (DepSrc (..), DependencyRanges, dependencyRanges, unmet)
import Distribution.ArchHs.Exception
import Distribution.ArchHs.ExtraDB
import Distribution.ArchHs.Hackage
import Distribution.ArchHs.Internal.Prelude
import Distribution.ArchHs.Name
import Distribution.ArchHs.PP
import Distribution.ArchHs.Types

data ReverseDep = ReverseDep
  { reverseDepName :: ArchLinuxName,
    reverseDepRanges :: [(DepSrc, VersionRange)]
  }

data SkippedReverseDep = SkippedReverseDep
  { skippedReverseDepName :: ArchLinuxName,
    skippedReverseDepError :: MyException
  }

prettySkippedReverseDep :: SkippedReverseDep -> Doc AnsiStyle
prettySkippedReverseDep SkippedReverseDep {..} =
  "Skip" <+> pretty (unArchLinuxName skippedReverseDepName) <> colon <+> viaShow skippedReverseDepError

type ReverseEffects r =
  Members '[ExtraEnv, RawHackageEnv, KnownGHCVersion, FlagAssignmentsEnv, Trace, DependencyRecord, WithMyErr, Embed IO] r

reverseDependencyRanges :: ReverseEffects r => PackageName -> Sem r [ReverseDep]
reverseDependencyRanges target = do
  (reverseDeps, skipped) <- reverseDependencyRangesWithSkips target
  mapM_ (printWarn . prettySkippedReverseDep) skipped
  pure reverseDeps

reverseDependencyRangesWithSkips :: ReverseEffects r => PackageName -> Sem r ([ReverseDep], [SkippedReverseDep])
reverseDependencyRangesWithSkips = reverseDependencyRangesWithCandidates Map.empty

-- Candidate packages can add dependency edges absent from the repository DB.
reverseDependencyRangesWithCandidates ::
  ReverseEffects r =>
  Map.Map PackageName Version ->
  PackageName ->
  Sem r ([ReverseDep], [SkippedReverseDep])
reverseDependencyRangesWithCandidates candidates target = do
  index <- reverseDependencyIndex <$> ask @ExtraDB
  reverseDependencyRangesFrom index candidates target

reverseDependencyRangesFrom ::
  ReverseEffects r =>
  ReverseIndex ->
  Map.Map PackageName Version ->
  PackageName ->
  Sem r ([ReverseDep], [SkippedReverseDep])
reverseDependencyRangesFrom index candidates target = do
  exists <- isInExtra target
  unless exists $ throw $ PkgNotFound target
  results <-
    forM (Set.toList $ reverseCheckOwners index candidates target) $ \name -> do
      let owner = toHackageName name
      eCabal <- try @MyException $ do
        version <- maybe (currentVersion owner) pure $ Map.lookup owner candidates
        getCabalIncludingDeprecated owner version
      case eCabal of
        Right cabal -> Right . ReverseDep name . rangesForTarget target <$> dependencyRanges cabal
        Left e -> pure . Left $ SkippedReverseDep name e
  pure $ case partitionEithers results of
    (skipped, reverseDeps') -> (reverseDeps', skipped)

type ReverseIndex = Map.Map ArchLinuxName (Set.Set ArchLinuxName)

-- Arch metadata determines which installed packages to inspect for each
-- target. Cabal supplies all their requirements on that target.
archDependencies :: PkgDesc -> [(DepSrc, ArchLinuxName)]
archDependencies desc =
  [ (src, _pdName dependency)
    | (src, deps) <- [(Make, _makeDepends desc), (Check, _checkDepends desc), (Run, _depends desc)],
      dependency <- deps
  ]

reverseDependencyIndex :: ExtraDB -> ReverseIndex
reverseDependencyIndex extra = Map.fromListWith Set.union
  [ (dependency, Set.singleton $ _name desc)
    | desc <- Map.elems extra,
      isHaskellPackage $ _name desc,
      (_, dependency) <- archDependencies desc
  ]

reverseDependents :: ReverseIndex -> PackageName -> Set.Set ArchLinuxName
reverseDependents index target = Map.findWithDefault Set.empty (toArchLinuxName target) index

-- Candidate owners can introduce requirements missing from the Arch index.
-- Use the same owners when loading revisions and comparing installed versions.
reverseCheckOwners :: ReverseIndex -> Map.Map PackageName Version -> PackageName -> Set.Set ArchLinuxName
reverseCheckOwners index candidates target =
  Set.delete (toArchLinuxName target) $
    reverseDependents index target `Set.union` Set.map toArchLinuxName (Map.keysSet candidates)

reverseDependencyPackages :: ExtraDB -> PackageName -> [(PkgDesc, [DepSrc])]
reverseDependencyPackages extra target =
  [ (desc, nub [src | (src, name) <- archDependencies desc, name == toArchLinuxName target])
    | desc <- Map.elems $ Map.restrictKeys extra $ reverseDependents (reverseDependencyIndex extra) target
  ]

rangesForTarget :: PackageName -> DependencyRanges -> [(DepSrc, VersionRange)]
rangesForTarget target ranges = [(src, range) | (src, dependency, range) <- ranges, dependency == target]

-- One unmet requirement makes the whole dependent/target pair incompatible.
-- A missing installed version is a failure, while an omitted candidate below
-- requests a listing without checking any version.
reverseDepFails :: Maybe Version -> ReverseDep -> Bool
reverseDepFails installed = any (unmet installed . snd) . reverseDepRanges

versionFailures :: Maybe Version -> [(DepSrc, VersionRange)] -> [(DepSrc, VersionRange)]
versionFailures Nothing _ = []
versionFailures candidate result = filter (unmet candidate . snd) result
