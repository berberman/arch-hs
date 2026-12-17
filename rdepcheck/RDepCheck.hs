{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}

module RDepCheck (FailureCounts (..), checkPackages, check, checkTargets, checkReverseDep, checkReverseDepRevisions, printRdepcheckResult) where

import Control.Monad (forM)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Distribution.ArchHs.Exception
import Distribution.ArchHs.ExtraDB (currentVersion)
import Distribution.ArchHs.Hackage (RawHackageDB)
import Distribution.ArchHs.Internal.Prelude
import Distribution.ArchHs.Name (toHackageName)
import Distribution.ArchHs.PP
import Distribution.ArchHs.RDepCheck
import Distribution.ArchHs.Types
import Distribution.Version (asVersionIntervals)
import System.Exit (exitFailure)

data FailureCounts = FailureCounts
  { newFailures :: Int,
    oldFailures :: Int
  }
  deriving stock (Eq, Show)

coordinatedVersions :: [(PackageName, Maybe Version)] -> Map.Map PackageName Version
coordinatedVersions [_] = Map.empty
coordinatedVersions targets = Map.fromList [(name, version) | (name, Just version) <- targets]

checkPackages :: ExtraDB -> [(PackageName, Maybe Version)] -> [(PackageName, Version)]
checkPackages extra targets =
  Map.toList candidates <>
    [ (toHackageName name, version)
      | name <- Set.toList owners,
        Just desc <- [Map.lookup name extra],
        Just version <- [simpleParsec $ _version desc]
    ]
  where
    candidates = coordinatedVersions targets
    index = reverseDependencyIndex extra
    owners = Set.unions [reverseCheckOwners index candidates target | (target, _) <- targets]

checkTargets ::
  Members
    [ ExtraEnv,
      RawHackageEnv,
      KnownGHCVersion,
      FlagAssignmentsEnv,
      Trace,
      DependencyRecord,
      WithMyErr,
      Embed IO
    ]
    r =>
  RawHackageDB ->
  [(PackageName, Maybe Version)] ->
  Sem r FailureCounts
checkTargets revision0 targets = do
  index <- reverseDependencyIndex <$> ask @ExtraDB
  let candidates = coordinatedVersions targets
  installedOwners <- Map.traverseWithKey (\name _ -> currentVersion name) candidates
  results <- forM targets $ \(target, mVersion) -> do
    let revisions owners = do
          let ranges = indexResults <$> reverseDependencyRangesFrom index owners target
          (,) <$> ranges <*> local @RawHackageDB (const revision0) ranges
    (latest, original) <- revisions candidates
    (installed, installedOriginal) <- if candidates == installedOwners then pure (latest, original) else revisions installedOwners
    versions <- forM mVersion $ \candidate -> do
      current <- maybe (currentVersion target) pure $ Map.lookup target installedOwners
      pure (current, candidate)
    let resultFor name = Map.findWithDefault (Left $ PkgNotFound name) name
        noRanges (Right dep) = null $ reverseDepRanges dep
        noRanges (Left _) = False
    pure $
      Map.mapWithKey
        (\name latestResult -> [(target, versions, latestResult, resultFor name original, (resultFor name installed, resultFor name installedOriginal))])
        (Map.filterWithKey (\name result -> not $ Map.member (toHackageName name) candidates && noRanges result && noRanges (resultFor name original)) latest)
  failures <- forM (Map.toList $ Map.unionsWith (<>) results) $ \(name, deps) -> do
    let checked =
          [ if length targets == 1
              then checkReverseDepRevisions versions name latest original
              else
                checkReverseDepRevisionsWithHeader
                  (annCyan $ "Target:" <+> viaPretty target <> maybe mempty ((space <>) . viaPretty . snd) versions)
                  baseline versions latest original
            | (target, versions, latest, original, baseline) <- deps
          ]
        doc =
          if length targets == 1
            then vsep $ fst <$> checked
            else vsep $ reverseDepHeader name : (indent 2 . fst <$> checked)
    embed $ putDoc $ doc <> line
    pure $ FailureCounts (sum $ newFailures . snd <$> checked) (sum $ oldFailures . snd <$> checked)
  pure $ FailureCounts (sum $ newFailures <$> failures) (sum $ oldFailures <$> failures)

check ::
  Members
    [ ExtraEnv,
      RawHackageEnv,
      KnownGHCVersion,
      FlagAssignmentsEnv,
      Trace,
      DependencyRecord,
      WithMyErr,
      Embed IO
    ]
    r =>
  RawHackageDB ->
  Maybe Version ->
  PackageName ->
  Sem r FailureCounts
check revision0 mVersion target = checkTargets revision0 [(target, mVersion)]

indexResults :: ([ReverseDep], [SkippedReverseDep]) -> Map.Map ArchLinuxName (Either MyException ReverseDep)
indexResults (checked, skipped) =
  Map.fromList $
    [(reverseDepName dep, Right dep) | dep <- checked]
      <> [(skippedReverseDepName dep, Left $ skippedReverseDepError dep) | dep <- skipped]

checkReverseDep :: Maybe (Version, Version) -> ReverseDep -> (Doc AnsiStyle, FailureCounts)
checkReverseDep versions dep =
  let (docs, counts) = checkRanges (alreadyBroken versions dep) (snd <$> versions) (reverseDepRanges dep)
   in (vsep $ reverseDepHeader (reverseDepName dep) : docs, counts)

alreadyBroken :: Maybe (Version, Version) -> ReverseDep -> Bool
alreadyBroken versions dep = maybe False (\(current, _) -> reverseDepFails (Just current) dep) versions

checkReverseDepRevisions ::
  Maybe (Version, Version) ->
  ArchLinuxName ->
  Either MyException ReverseDep ->
  Either MyException ReverseDep ->
  (Doc AnsiStyle, FailureCounts)
checkReverseDepRevisions versions name latest original =
  case (latest, original) of
    (Left a, Left b) | show a == show b ->
      (annYellow $ "Skip" <+> pretty (unArchLinuxName name) <> colon <+> viaShow a, FailureCounts 0 0)
    _ -> checkReverseDepRevisionsWithHeader (reverseDepHeader name) (latest, original) versions latest original

checkReverseDepRevisionsWithHeader ::
  Doc AnsiStyle ->
  (Either MyException ReverseDep, Either MyException ReverseDep) ->
  Maybe (Version, Version) ->
  Either MyException ReverseDep ->
  Either MyException ReverseDep ->
  (Doc AnsiStyle, FailureCounts)
checkReverseDepRevisionsWithHeader header (installed, installedOriginal) versions latest original
  | sameResult latest original && latestOld == originalOld =
      let (docs, counts) = resultDetails latestOld latest
       in (vsep $ header : docs, counts)
  | otherwise =
      ( vsep $
          header
            : revisionDocs annCyan "latest revision" latestOld latest
              <> revisionDocs annBlue "revision 0" originalOld original,
        snd $ resultDetails latestOld latest
      )
  where
    installedFailure = either (const False) (alreadyBroken versions)
    latestOld = installedFailure installed
    originalOld = installedFailure installedOriginal

    sameResult (Right a) (Right b) =
      [(src, asVersionIntervals range) | (src, range) <- reverseDepRanges a]
        == [(src, asVersionIntervals range) | (src, range) <- reverseDepRanges b]
    sameResult (Left a) (Left b) = show a == show b
    sameResult _ _ = False

    resultDetails baseline (Right dep) = checkRanges baseline (snd <$> versions) $ reverseDepRanges dep
    resultDetails _ (Left err) = ([indent 2 $ annYellow $ "unchecked:" <+> viaShow err], FailureCounts 0 0)

    revisionDocs style label baseline result =
      let (docs, counts) = resultDetails baseline result
          status = case (versions, result) of
            (Just _, Right _) -> space <> parens (prettyFailureCounts counts)
            _ -> mempty
       in indent 2 (style $ annBold label <> status <> colon) : fmap (indent 2) docs

reverseDepHeader :: ArchLinuxName -> Doc AnsiStyle
reverseDepHeader name = annMagneta $ "Reverse dependency" <> colon <+> annBold (pretty $ unArchLinuxName name)

checkRanges :: Bool -> Maybe Version -> [(DepSrc, VersionRange)] -> ([Doc AnsiStyle], FailureCounts)
checkRanges existing candidate ranges = (rangeDocs <> errors, counts)
  where
    failures = versionFailures candidate ranges
    (style, label, counts)
      | existing = (annYellow, "rdep-old:", FailureCounts 0 (length failures))
      | otherwise = (annRed, "rdep:", FailureCounts (length failures) 0)
    rangeDocs = [indent 2 $ pretty src <> colon <+> rangeColor range (viaPretty range) | (src, range) <- ranges]
    rangeColor range =
      case candidate of
        Nothing -> annBlue
        Just version | withinRange version range -> annGreen
        Just _ -> style
    errors = maybe [] (\version -> versionErrors style label version failures) candidate

printRdepcheckResult :: IO (Either MyException FailureCounts) -> IO ()
printRdepcheckResult io = do
  result <- io
  case result of
    Left err -> do
      printError $ "Runtime Exception" <> colon <+> viaShow err
      exitFailure
    Right counts@FailureCounts {..}
      | newFailures > 0 -> do
          printError $ "Reverse dependency range check(s) failed:" <+> prettyFailureCounts counts
          exitFailure
      | oldFailures > 0 ->
          printWarn $ "Existing reverse dependency range failure(s):" <+> prettyFailureCounts counts
      | otherwise -> printSuccess "Success!"

prettyFailureCounts :: FailureCounts -> Doc AnsiStyle
prettyFailureCounts FailureCounts {..} =
  (if newFailures == 0 then annGreen else annRed) ("rdep=" <> pretty newFailures)
    <> comma
      <+> (if oldFailures == 0 then annGreen else annYellow) ("rdep-old=" <> pretty oldFailures)

versionErrors :: (Doc AnsiStyle -> Doc AnsiStyle) -> Doc AnsiStyle -> Version -> [(DepSrc, VersionRange)] -> [Doc AnsiStyle]
versionErrors style label version result =
  [ indent 2 $ style $
      label
        <+> annBold (viaPretty version)
        <+> "is outside"
        <+> pretty src
        <+> "range"
        <+> parens (viaPretty range)
    | (src, range) <- result
  ]
