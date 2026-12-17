{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Distribution.ArchHs.DepCheck
  ( DependencyFailure (..),
    DepSrc (..),
    DependencyRanges,
    DirectDependencies (..),
    VersionedList,
    dependencyRanges,
    installedFailures,
    unmet,
    dependencyFailures,
    dependencyFailuresByCategory,
    dependencyFailuresWithBuildProvenance,
    directDependencyComponents,
    directDependencies,
    inRange,
  )
where

import Control.Monad (filterM)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Distribution.ArchHs.Core
import Distribution.ArchHs.Exception
import Distribution.ArchHs.ExtraDB (installedVersion)
import Distribution.ArchHs.Internal.Prelude
import Distribution.ArchHs.PP (Pretty (..))
import Distribution.ArchHs.Types
import Distribution.ArchHs.Utils

type VersionedList = [(PackageName, VersionRange)]

data DepSrc = Check | Make | Run
  deriving stock (Show, Eq, Ord)

instance Pretty DepSrc where
  pretty = \case
    Check -> "CheckDepends"
    Make -> "MakeDepends"
    Run -> "Depends"

type DependencyRanges = [(DepSrc, PackageName, VersionRange)]

unmet :: Maybe Version -> VersionRange -> Bool
unmet version range = maybe True (not . (`withinRange` range)) version

-- A missing package fails every requirement. An unreadable version cannot
-- establish a prior failure, but leaves the other package pairs intact.
installedFailures ::
  Members [ExtraEnv, WithMyErr] r =>
  Map.Map PackageName Version ->
  DependencyRanges ->
  Sem r (Set.Set PackageName)
installedFailures bundled ranges = Set.fromList . map fst <$> filterM broken (Map.toList byName)
  where
    byName = Map.fromListWith (<>) [(name, [range]) | (_, name, range) <- ranges]
    broken (name, bounds) = do
      current <- tryMaybe $ installedVersion name
      pure $ case current of
        Nothing -> False
        Just version -> any (unmet $ version <|> Map.lookup name bundled) bounds

data DirectDependencies = DirectDependencies
  { directDepends :: VersionedList,
    directMakeDepends :: VersionedList,
    componentMakeDepends :: VersionedList
  }

data DependencyFailure
  = MissingDependency PackageName VersionRange
  | DependencyOutOfRange PackageName VersionRange Version

dependencyFailures ::
  Members [KnownGHCVersion, ExtraEnv, FlagAssignmentsEnv, WithMyErr, Trace, DependencyRecord] r =>
  GenericPackageDescription ->
  Sem r [DependencyFailure]
dependencyFailures cabal = uncurry (<>) <$> dependencyFailuresByCategory cabal

dependencyFailuresByCategory ::
  Members [KnownGHCVersion, ExtraEnv, FlagAssignmentsEnv, WithMyErr, Trace, DependencyRecord] r =>
  GenericPackageDescription ->
  Sem r ([DependencyFailure], [DependencyFailure])
dependencyFailuresByCategory cabal = directDependencies cabal >>= dependencyFailuresForCategories

dependencyFailuresWithBuildProvenance ::
  Members [KnownGHCVersion, ExtraEnv, FlagAssignmentsEnv, WithMyErr, Trace, DependencyRecord] r =>
  GenericPackageDescription ->
  Sem r ([DependencyFailure], [DependencyFailure])
dependencyFailuresWithBuildProvenance cabal = do
  DirectDependencies {directDepends, componentMakeDepends} <- directDependencyComponents cabal
  dependencyFailuresForCategories (directDepends, componentMakeDepends)

dependencyFailuresForCategories ::
  Members [ExtraEnv, WithMyErr] r =>
  (VersionedList, VersionedList) ->
  Sem r ([DependencyFailure], [DependencyFailure])
dependencyFailuresForCategories (depends, makedepends) = do
  depFailures <- concat <$> traverse dependencyFailure depends
  makeDepFailures <- concat <$> traverse dependencyFailure makedepends
  pure (depFailures, makeDepFailures)

dependencyFailure :: Members [ExtraEnv, WithMyErr] r => (PackageName, VersionRange) -> Sem r [DependencyFailure]
dependencyFailure dep =
  inRange dep <&> \case
    Left (name, range) -> [MissingDependency name range]
    Right (name, range, version, False) -> [DependencyOutOfRange name range version]
    Right _ -> []

directDependencies ::
  Members [KnownGHCVersion, FlagAssignmentsEnv, Trace, DependencyRecord] r =>
  GenericPackageDescription ->
  Sem r (VersionedList, VersionedList)
directDependencies cabal = do
  DirectDependencies {directDepends, directMakeDepends} <- directDependencyComponents cabal
  pure (directDepends, directMakeDepends)

directDependencyComponents ::
  Members [KnownGHCVersion, FlagAssignmentsEnv, Trace, DependencyRecord] r =>
  GenericPackageDescription ->
  Sem r DirectDependencies
directDependencyComponents cabal = do
  (ranges, makeComponents) <- componentRanges cabal
  pure
    DirectDependencies
      { directDepends = [(name, range) | (Run, name, range) <- ranges],
        directMakeDepends = [(name, range) | (src, name, range) <- ranges, src /= Run],
        componentMakeDepends = makeComponents
      }

-- Report a distinct Cabal requirement once, even when it occurs in multiple
-- components. The component supplies the label, independent of Arch metadata.
dependencyRanges ::
  Members [KnownGHCVersion, FlagAssignmentsEnv, Trace, DependencyRecord] r =>
  GenericPackageDescription ->
  Sem r DependencyRanges
dependencyRanges cabal = fst <$> componentRanges cabal

componentRanges ::
  Members [KnownGHCVersion, FlagAssignmentsEnv, Trace, DependencyRecord] r =>
  GenericPackageDescription ->
  Sem r (DependencyRanges, VersionedList)
componentRanges cabal = do
  (libDeps, libToolsDeps, _) <- collectLibDeps id cabal
  (subLibDeps, subLibToolsDeps, _) <- collectSubLibDeps id cabal []
  (exeDeps, exeToolsDeps, _) <- collectExeDeps id cabal []
  (testDeps, testToolsDeps, _) <- collectTestDeps id cabal []
  setupDeps <- collectSetupDeps id cabal
  let flatten = mconcat . fmap snd
      l = libDeps
      lt = libToolsDeps
      sl = flatten subLibDeps
      slt = flatten subLibToolsDeps
      e = flatten exeDeps
      et = flatten exeToolsDeps
      t = flatten testDeps
      tt = flatten testToolsDeps
      mySubLibs = fmap (unqualComponentNameToPackageName . fst) subLibDeps
      notMyselfOrSubLib = (&&) <$> (/= getPkgName' cabal) <*> (`notElem` mySubLibs)
      distinct = sortOn fst . filter (notMyselfOrSubLib . fst) . nub
      depends = distinct $ l <> sl <> e
      builds = lt <> slt <> et <> setupDeps
      makeComponents = distinct $ builds <> t <> tt
      ranges =
        [(Run, name, range) | (name, range) <- depends] <>
        [(if dep `elem` builds then Make else Check, name, range) | dep@(name, range) <- makeComponents \\ depends]
  pure (ranges, makeComponents)

inRange :: Members [ExtraEnv, WithMyErr] r => (PackageName, VersionRange) -> Sem r (Either (PackageName, VersionRange) (PackageName, VersionRange, Version, Bool))
inRange (name, hRange) =
  installedVersion name <&> \case
    Just version -> Right (name, hRange, version, withinRange version hRange)
    Nothing -> Left (name, hRange)
