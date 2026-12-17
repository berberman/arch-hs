{-# LANGUAGE CPP #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE TypeApplications #-}

module Main (main) where

import qualified Algebra.Graph.Labelled.AdjacencyMap as Graph
import qualified Check as Sync
import qualified Check.Options as SyncOptions
import qualified Conduit as C
import Control.Exception (bracket, try)
import Control.Monad (forM_, void)
import Data.Bifunctor (first)
import qualified Data.ByteString.Char8 as B8
import qualified Data.Conduit.Tar as Tar
import Data.List (intercalate, isInfixOf, isPrefixOf, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromJust, listToMaybe, mapMaybe)
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8)
import Diff (CabalSource (..), diffCabal, inRange)
import Distribution.ArchHs.Core (getDependencies)
import Distribution.ArchHs.Exception
import Distribution.ArchHs.ExtraDB (defaultExtraDBPath, loadExtraDB)
import Distribution.ArchHs.GitSource (GitSourceVersions, PackageVersionSource (..), SourceLocations, gitSourceVersions, loadGitSourceDBFromNames, mergeGitSourceDB, missingPackageNames, sourceLocations)
#ifdef ALPM
import Distribution.ArchHs.ExtraDB (loadExtraDBFFI)
#endif
import Distribution.ArchHs.Hackage (getCabalIncludingDeprecated, getNewerVersions, loadHackageDBs, loadHackageDBsWithRevisions, loadRawHackageDB, loadRawHackageRevisions)
import Distribution.ArchHs.Name (ghcProvidedPackages, isGHCLibs, isHaskellPackage, toArchLinuxName, toHackageName)
import Distribution.ArchHs.Options (ParserResult (..), argument, defaultPrefs, execParserPure, info, optFlagAssignmentParser, optPackageNameReader)
import Distribution.ArchHs.PP (AnsiStyle, Doc)
import qualified Distribution.ArchHs.PkgBuild as PkgBuild
import Distribution.ArchHs.PkgDesc (parseDescEntry)
import Distribution.ArchHs.RDepCheck (DepSrc (..), ReverseDep (..), reverseDependencyIndex)
import Distribution.ArchHs.Types
import Distribution.CabalSpecVersion (cabalSpecLatest, showCabalSpecVersion)
import qualified Distribution.Hackage.DB.Parsed as Hackage
import qualified Distribution.Hackage.DB.Unparsed as RawHackage
import Distribution.Package (packageName, packageVersion)
import Distribution.PackageDescription (GenericPackageDescription, packageDescription, specVersion)
import Distribution.PackageDescription.Parsec (parseGenericPackageDescriptionMaybe)
import Distribution.Parsec (simpleParsec)
import Distribution.Types.Flag (lookupFlagAssignment, mkFlagName)
import Distribution.Types.PackageName (PackageName, mkPackageName, unPackageName)
import Distribution.Types.Version (Version)
import Distribution.Types.VersionRange (VersionRange, anyVersion)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import qualified Plan
import qualified PlanSpec
import Polysemy (run, runM)
import Polysemy.Error (runError)
import Polysemy.Reader (runReader)
import Polysemy.State (evalState)
import Polysemy.Trace (ignoreTrace)
import qualified RDepCheck
import qualified RDepCheck.Args as RDepArgs
import qualified Submit
import Submit.CSV
import System.Directory (createDirectory, createDirectoryIfMissing, doesFileExist, getTemporaryDirectory, removeDirectoryRecursive, removeFile)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.IO (hClose, hFlush, openBinaryTempFile, stdout)
import System.Process (callProcess)
import Test.Hspec
import Utils (linkedHaskellPackageDescs)
import qualified Web.ArchLinux.Types as Arch

main :: IO ()
main = hspec $ do
  PlanSpec.spec
  describe "PKGBUILD template" $ do
    it "preserves configure continuations and spacing before the build command" $ do
      let output = PkgBuild.applyTemplate templatePkgBuild
      output `shouldContain` unlines
        [ "  runhaskell Setup configure -O --enable-shared --enable-debug-info --enable-executable-dynamic --disable-library-vanilla \\",
          "    --prefix=/usr --docdir=/usr/share/doc/$pkgname --datasubdir=$pkgname --enable-tests \\",
          "    --dynlibdir=/usr/lib --libsubdir=\\$compiler/site-local/\\$pkgid \\",
          "    --ghc-option=-optl-Wl\\,-z\\,relro\\,-z\\,now \\",
          "    --ghc-option='-pie' ",
          "",
          "  runhaskell Setup build $MAKEFLAGS"
        ]

    it "continues configure flags on the following line" $ do
      let output = PkgBuild.applyTemplate templatePkgBuild {PkgBuild._flags = "-fexample -f-another"}
      output `shouldContain` unlines
        [ "    --ghc-option='-pie' \\",
          "    -fexample -f-another",
          "",
          "  runhaskell Setup build $MAKEFLAGS"
        ]

    it "preserves prepare, check, and license installation blocks" $ do
      let output = PkgBuild.applyTemplate templatePkgBuild
            { PkgBuild._enableUusi = True,
              PkgBuild._removeBoundsWithUusi = ["aeson", "text"]
            }
      output `shouldContain` "prepare() {\n  cd $_hkgname-$pkgver\n  uusi -u aeson -u text\n}\n\nbuild() {"
      output `shouldContain` "check() {\n  cd $_hkgname-$pkgver\n  runhaskell Setup test --show-details=direct\n}\n\npackage() {"
      output `shouldContain` "  runhaskell Setup copy --destdir=\"$pkgdir\"\n  install -D -m644 LICENSE -t \"$pkgdir\"/usr/share/licenses/$pkgname/"

    it "retains the 0BSD license mapping across Cabal-syntax versions" $
      PkgBuild.mapLicense <$> simpleParsec "0BSD" `shouldBe` Just Arch.N_0BSD

  describe "package name arguments" $ do
    forM_
      [ ("aeson", "aeson"),
        ("haskell-aeson", "aeson"),
        ("QuickCheck", "QuickCheck"),
        ("haskell-quickcheck", "QuickCheck"),
        ("haskell-cabal-syntax", "Cabal-syntax"),
        ("elm-compiler", "elm"),
        ("shellcheck", "ShellCheck"),
        ("ShellCheck", "ShellCheck"),
        ("agda", "Agda"),
        ("ghc", "ghc"),
        ("haskell-src-exts", "haskell-src-exts"),
        ("haskell-gi", "haskell-gi"),
        ("my-new-package", "my-new-package")
      ] $ \(input, expected) ->
        it ("resolves " <> input <> " as " <> expected) $
          case execParserPure defaultPrefs (info (argument optPackageNameReader mempty) mempty) [input] of
            Success name -> name `shouldBe` mkPackageName expected
            _ -> expectationFailure "expected a package name"

    it "merges flag assignments under the resolved name with the same precedence" $
      case execParserPure defaultPrefs (info optFlagAssignmentParser mempty)
        ["--flag", "haskell-quickcheck:first:false", "--flag", "QuickCheck:second:true", "--flag", "QuickCheck:first:true"] of
        Success flags -> do
          Map.keys flags `shouldBe` [mkPackageName "QuickCheck"]
          let assignment = flags Map.! mkPackageName "QuickCheck"
          lookupFlagAssignment (mkFlagName "first") assignment `shouldBe` Just False
          lookupFlagAssignment (mkFlagName "second") assignment `shouldBe` Just True
        _ -> expectationFailure "expected flag assignments"

  describe "reverse dependency target arguments" $ do
    forM_
      [ (["aeson"], [("aeson", Nothing)]),
        (["aeson", "3.0"], [("aeson", Just "3.0")]),
        (["aeson", "text"], [("aeson", Nothing), ("text", Nothing)]),
        (["aeson", "3.0", "text", "2.1"], [("aeson", Just "3.0"), ("text", Just "2.1")]),
        (["aeson", "text", "2.1"], [("aeson", Nothing), ("text", Just "2.1")]),
        (["aeson", "3.0", "text"], [("aeson", Just "3.0"), ("text", Nothing)]),
        (["haskell-aeson", "3.0", "QuickCheck", "shellcheck", "0.10"], [("aeson", Just "3.0"), ("QuickCheck", Nothing), ("ShellCheck", Just "0.10")]),
        (["haskell-src-exts", "haskell-diff", "1.0"], [("haskell-src-exts", Nothing), ("Diff", Just "1.0")])
      ] $ \(args, expected) ->
        it ("parses " <> unwords args) $
          case execParserPure defaultPrefs (info RDepArgs.cmdOptions mempty) args of
            Success (Right opts) ->
              RDepArgs.optTargets opts `shouldBe` [(mkPackageName name, parseVersion <$> version) | (name, version) <- expected]
            _ -> expectationFailure "expected valid targets"
    forM_ [[], ["3.0"], ["aeson", "3.0", "2.1"], ["aeson", "3..0"], ["haskell-"], ["haskell-aeson", "3..0"]] $ \args ->
      it ("rejects " <> show args) $
        case execParserPure defaultPrefs (info RDepArgs.cmdOptions mempty) args of
          Success (Right _) -> expectationFailure "expected invalid targets"
          _ -> pure ()

  describe "combined reverse dependency results" $ do
    forM_
      [ ("accepts coordinated upgrades", Just "<2", Just ">=2", RDepCheck.FailureCounts 0 0),
        ("rejects incompatible candidates", Just "<2", Just "<2", RDepCheck.FailureCounts 1 0),
        ("checks newly added dependencies", Nothing, Just "<2", RDepCheck.FailureCounts 1 0),
        ("does not classify newly introduced failures as old", Just "<2", Just ">=3", RDepCheck.FailureCounts 1 0),
        ("retains existing failure classification", Just "<1", Just "<1", RDepCheck.FailureCounts 0 1),
        ("drops removed dependencies", Just "<2", Nothing, RDepCheck.FailureCounts 0 0)
      ] $ \(label, installedRange, candidateRange, expected) ->
        it label $ do
          let (_, _, baseExtra, target) = syncDepCheckDBs [] [("shared", [Run], "<2")]
              shared = mkPackageName "shared"
              extra = case installedRange of
                Just _ -> baseExtra
                Nothing -> Map.adjust (\desc -> desc {_depends = []}) (toArchLinuxName shared) baseExtra
              cabal name version range = B8.pack $ unlines $
                ["cabal-version: 1.24", "name: " <> name, "version: " <> version, "build-type: Simple"]
                  <> maybe [] (\r -> ["library", "  build-depends: Diff " <> r]) range
              entries =
                [ ("Diff/2.0/Diff.cabal", cabal "Diff" "2.0" Nothing),
                  ("shared/1.0/shared.cabal", cabal "shared" "1.0" installedRange),
                  ("shared/2.0/shared.cabal", cabal "shared" "2.0" candidateRange)
                ]
          withIndexEntries entries $ \path -> do
            (latest, original) <- loadRawHackageRevisions [(target, parseVersion "2.0"), (shared, parseVersion "1.0"), (shared, parseVersion "2.0")] path
            (result, _) <- captureStdout $ runRdepTargets extra latest original [(target, Just $ parseVersion "2.0"), (shared, Just $ parseVersion "2.0")]
            case result of
              Right counts -> counts `shouldBe` expected
              Left err -> expectationFailure $ show err
            -- Omitting a candidate keeps that dependent at its installed version.
            (installedResult, _) <- captureStdout $ runRdepTargets extra latest original [(target, Just $ parseVersion "2.0"), (shared, Nothing)]
            let installedFailures = case installedRange of
                  Nothing -> RDepCheck.FailureCounts 0 0
                  Just "<1" -> RDepCheck.FailureCounts 0 1
                  Just _ -> RDepCheck.FailureCounts 1 0
            case installedResult of
              Right counts -> counts `shouldBe` installedFailures
              Left err -> expectationFailure $ show err

    it "keeps a setup failure as a warning when a coordinated upgrade moves it to runtime" $ do
      let (_, raw, extra, target) = syncDepCheckDBs [] [("shared", [Make], "<1")]
          shared = mkPackageName "shared"
          candidate = B8.pack $ unlines
            ["cabal-version: 2.2", "name: shared", "version: 2.0", "library", "  build-depends: Diff <2"]
          versions = Map.adjust
            (\package -> package {RawHackage.versions = Map.insert (parseVersion "2.0")
              (RawHackage.VersionData candidate B8.empty) (RawHackage.versions package)})
            shared raw
          targets = [(target, Just $ parseVersion "2.0"), (shared, Just $ parseVersion "2.0")]
      (result, output) <- captureStdout $ runRdepTargets extra versions versions targets
      case result of
        Right counts -> counts `shouldBe` RDepCheck.FailureCounts 0 1
        Left err -> expectationFailure $ show err
      output `shouldContain` "rdep-old:"
      output `shouldContain` "is outside Depends range (<2)"

    it "uses installed Cabal requirements missing from Arch metadata in coordinated checks" $ do
      let (_, _, extra, target) = syncDepCheckDBs [] [("shared", [], "<1")]
          shared = mkPackageName "shared"
          targets = [(target, Just $ parseVersion "2.0"), (shared, Just $ parseVersion "2.0")]
          entries =
            [ ("Diff/2.0/Diff.cabal", B8.pack $ sourceCabal "Diff" "2.0"),
              ("shared/1.0/shared.cabal", B8.pack $ sourceCabal "shared" "1.0" <> "  build-depends: Diff <2\n"),
              ("shared/1.0/shared.cabal", B8.pack $ sourceCabal "shared" "1.0" <> "  build-depends: Diff <1\n"),
              ("shared/2.0/shared.cabal", B8.pack $ sourceCabal "shared" "2.0" <> "  build-depends: Diff <2\n")
            ]
      withIndexEntries entries $ \path -> do
        (latest, original) <- loadRawHackageRevisions (RDepCheck.checkPackages extra targets) path
        (result, output) <- captureStdout $ runRdepTargets extra latest original targets
        case result of
          Right counts -> counts `shouldBe` RDepCheck.FailureCounts 0 1
          Left err -> expectationFailure $ show err
        let revisionLines = filter (isInfixOf "revision") $ lines output
        length revisionLines `shouldBe` 2
        head revisionLines `shouldContain` "rdep-old=1"
        last revisionLines `shouldContain` "rdep=1"
        plan <- PlanSpec.runPlanDB False [("Diff", Just "2.0"), ("shared", Just "2.0")] extra latest
        Plan.planIsReady plan `shouldBe` True
        show (Plan.prettyPlanResult plan) `shouldContain` "dep-old: shared requires Diff <2"

    it "compares candidate revisions and counts only the latest candidate's failures" $ do
      let (_, _, extra, target) = syncDepCheckDBs [] [("shared", [Run], "<2")]
          shared = mkPackageName "shared"
          cabal name version range = B8.pack $ unlines $
            ["cabal-version: 1.24", "name: " <> name, "version: " <> version, "build-type: Simple"]
              <> maybe [] (\r -> ["library", "  build-depends: Diff " <> r]) range
          entries =
            [ ("Diff/2.0/Diff.cabal", cabal "Diff" "2.0" Nothing),
              ("shared/1.0/shared.cabal", cabal "shared" "1.0" $ Just "<2"),
              ("shared/2.0/shared.cabal", cabal "shared" "2.0" $ Just "<2"),
              ("shared/2.0/shared.cabal", cabal "shared" "2.0" $ Just ">=2")
            ]
      withIndexEntries entries $ \path -> do
        (latest, original) <- loadRawHackageRevisions [(target, parseVersion "2.0"), (shared, parseVersion "1.0"), (shared, parseVersion "2.0")] path
        (result, output) <- captureStdout $ runRdepTargets extra latest original [(target, Just $ parseVersion "2.0"), (shared, Just $ parseVersion "2.0")]
        case result of
          Right counts -> counts `shouldBe` RDepCheck.FailureCounts 0 0
          Left err -> expectationFailure $ show err
        output `shouldContain` "latest revision"
        output `shouldContain` "revision 0"
        output `shouldContain` ">=2"
        output `shouldContain` "<2"

    it "prints a shared dependent once and totals each target's failures" $ do
      let (_, _, baseExtra, target) = syncDepCheckDBs [] [("shared", [Run], "<2")]
          other = mkPackageName "other"
          otherArch = toArchLinuxName other
          shared = toArchLinuxName $ mkPackageName "shared"
          extra = Map.adjust (\desc -> desc {_depends = _depends desc <> [PkgDependent otherArch Nothing]}) shared $
            Map.insert otherArch ((baseExtra Map.! toArchLinuxName target) {_name = otherArch}) baseExtra
          cabal = B8.pack $ unlines ["cabal-version: 1.24", "name: shared", "version: 1.0", "build-type: Simple", "library", "  build-depends: Diff <2, other <1"]
          candidate name = B8.pack $ unlines ["cabal-version: 1.24", "name: " <> name, "version: 2.0", "build-type: Simple"]
      withIndexEntries [("shared/1.0/shared.cabal", cabal), ("Diff/2.0/Diff.cabal", candidate "Diff"), ("other/2.0/other.cabal", candidate "other")] $ \path -> do
        (latest, original) <- loadRawHackageRevisions [(mkPackageName "shared", parseVersion "1.0"), (target, parseVersion "2.0"), (other, parseVersion "2.0")] path
        (result, output) <- captureStdout $ runRdepTargets extra latest original [(target, Just $ parseVersion "2.0"), (other, Just $ parseVersion "2.0")]
        case result of
          Right counts -> counts `shouldBe` RDepCheck.FailureCounts 1 1
          Left err -> expectationFailure $ show err
        length (filter (isInfixOf "Reverse dependency:") $ lines output) `shouldBe` 1
        output `shouldContain` "Target: Diff 2.0"
        output `shouldContain` "Target: other 2.0"
        output `shouldContain` "rdep:"
        output `shouldContain` "rdep-old:"

  describe "live pacman extra database" $ do
    it "loads current extra.db and finds parseable Haskell package metadata" $ do
      extra <- loadLiveExtraDB
      samples <- requireHaskellSamples extra

      forM_ samples $ \(archName, desc@PkgDesc {_version}) -> do
        _name desc `shouldBe` archName
        _version `shouldSatisfy` not . null
        unPackageName (toHackageName archName) `shouldSatisfy` not . null
        archName `shouldSatisfy` isHaskellPackage

    it "keeps raw Arch EVR for a real Haskell package with pkgrel" $ do
      extra <- loadLiveExtraDB
      (_, PkgDesc {_version, _rawVersion}) <- requireHaskellPackage extra
      _rawVersion `shouldSatisfy` (_version `isPrefixOf`)
      drop (length _version) _rawVersion `shouldSatisfy` isPkgrelSuffix

    it "keeps build timestamps for real Haskell packages" $ do
      extra <- loadLiveExtraDB
      samples <- requireHaskellSamples extra
      forM_ samples $ \(_, desc) ->
        _buildDate desc `shouldSatisfy` maybe False (> 0)

#ifdef ALPM
    it "loads the same build timestamps through libalpm" $ do
      extra <- loadLiveExtraDB
      samples <- requireHaskellSamples extra
      alpmExtra <- loadExtraDBFFI
      forM_ samples $ \(name, desc) ->
        (_buildDate <$> Map.lookup name alpmExtra) `shouldBe` Just (_buildDate desc)
#endif

    it "renders Hackage distro CSV rows from current extra.db and parses them back" $ do
      extra <- loadLiveExtraDB
      let rows = take 20 $ liveDistroRows extra
      rows `shouldSatisfy` not . null
      parseDistroCSV (renderDistroCSV rows) `shouldBe` rows

  describe "unified package diffs" $ do
    let cabal release body = B8.pack $ unlines $
          ["cabal-version: 1.24", "name: sample", "version: " <> release, "build-type: Simple"] <> body
        plainOutput ('\ESC' : '[' : rest) = plainOutput $ drop 1 $ dropWhile (/= 'm') rest
        plainOutput (character : rest) = character : plainOutput rest
        plainOutput [] = []
        compareEntries entries = withIndexEntries entries $ \path -> do
          (result, output) <- captureStdout $
            runM . runError @MyException . evalState (Map.empty :: Map.Map PackageName [VersionRange])
              . ignoreTrace . runReader (Offline path) . runReader (Map.empty :: FlagAssignments)
              . runReader (parseVersion "9.6.7") . runReader (ghcExtraDB "9.6.7")
              $ diffCabal (mkPackageName "sample") (parseVersion "1.0") (parseVersion "2.0")
          first show result `shouldBe` Right ()
          pure $ plainOutput $ Text.unpack $ decodeUtf8 $ B8.pack output
        compareCabals old new = compareEntries
          [("sample/1.0/sample.cabal", cabal "1.0" old), ("sample/2.0/sample.cabal", cabal "2.0" new)]
        library dependencies = ["library", "  build-depends: " <> dependencies]
        flag name description def manual =
          ["flag " <> name, "  description: " <> description, "  default: " <> def, "  manual: " <> manual]

    it "keeps the original report sections and marks changed metadata" $ do
      output <- compareCabals
        ["synopsis: Old synopsis", "license: BSD3", "homepage: https://example.org/old", "-- old source comment"]
        ["synopsis: New synopsis", "license: MIT", "homepage: https://example.org/new", "-- new source comment"]
      output `shouldContain` "Package: sample\n- Version: 1.0\n+ Version: 2.0"
      output `shouldContain` "- Synopsis: Old synopsis\n+ Synopsis: New synopsis"
      output `shouldContain` "- License: BSD-3-Clause\n+ License: MIT"
      output `shouldContain` "- URL: https://example.org/old\n+ URL: https://example.org/new"
      forM_ ["Depends:", "MakeDepends:", "Flags:"] $ \heading -> output `shouldContain` heading
      forM_ ["cabal-version:", "source comment", "--- sample-", "+++ sample-", "@@"] $ \raw -> output `shouldNotContain` raw

    it "shows unchanged dependencies once and puts range changes next to each other" $ do
      output <- compareCabals
        (library "base >=4 && <5, bytestring >=0.10 && <0.11")
        (library "base >=4 && <5, bytestring >=0.11 && <0.12, text >=2")
      output `shouldContain` unlines
        ["Depends:", "    base  >=4 && <5", "  - bytestring  >=0.10 && <0.11", "  + bytestring  >=0.11 && <0.12", "  + text  >=2"]
      length (filter (isInfixOf "base  >=4 && <5") $ lines output) `shouldBe` 1
      output `shouldNotContain` replicate 38 '-'

    it "uses the same unified presentation for build dependencies" $ do
      let testSuite range = library "base >=4 && <5" <>
            ["test-suite tests", "  type: exitcode-stdio-1.0", "  main-is: Main.hs", "  build-depends: base >=4 && <5, doctest " <> range]
      output <- compareCabals (testSuite ">=0.11 && <0.17") (testSuite ">=0.11 && <0.18")
      output `shouldContain` "MakeDepends:\n  - doctest  >=0.11 && <0.17\n  + doctest  >=0.11 && <0.18"

    it "shows removed dependencies and retains empty sections" $ do
      output <- compareCabals (library "text >=1") []
      output `shouldContain` "Depends:\n  - text  >=1"
      output `shouldContain` "MakeDepends:\n  []"
      output `shouldContain` "Flags:\n  []"

    it "shows flag field changes together while displaying unchanged flags once" $ do
      let stable = flag "stable" "Keep this flag" "True" "True"
      output <- compareCabals
        (flag "debug" "Old description" "False" "True" <> stable)
        (flag "debug" "New description" "True" "False" <> stable)
      output `shouldContain` "Flags:\n    sample\n      ⚐ debug:"
      output `shouldContain` unlines
        ["  -         Old description", "  -       default: False", "  -       isManual: True",
         "  +         New description", "  +       default: True", "  +       isManual: False"]
      length (filter (isInfixOf "⚐ stable:") $ lines output) `shouldBe` 1
      length (filter (isInfixOf "Keep this flag") $ lines output) `shouldBe` 1

    forM_ [(False, "+"), (True, "-")] $ \(removed, marker) ->
      it ("marks a whole " <> (if removed then "removed" else "added") <> " flag") $ do
        let newFlag = flag "debug" "Debug output" "False" "True"
        output <- compareCabals (if removed then newFlag else []) (if removed then [] else newFlag)
        output `shouldContain` ("  " <> marker <> "   ⚐ debug:")
        output `shouldContain` ("  " <> marker <> "       default: False")
        output `shouldContain` ("  " <> marker <> "       isManual: True")

    it "retains unchanged metadata, dependencies, and flags without change markers" $ do
      let body = ["synopsis: Same synopsis"] <> flag "debug" "Debug output" "False" "True" <> library "base >=4 && <5"
      output <- compareCabals body body
      output `shouldContain` "Synopsis: Same synopsis"
      length (filter (isInfixOf "base  >=4 && <5") $ lines output) `shouldBe` 1
      length (filter (isInfixOf "⚐ debug:") $ lines output) `shouldBe` 1
      filter (isPrefixOf "  -") (lines output) `shouldBe` []
      filter (isPrefixOf "  +") (lines output) `shouldBe` []

    forM_ [("unavailable >=1", "does not provide this package"), ("system-cxx-std-lib >=2", "provides")] $ \(dependency, warning) ->
      it ("compares revision 0 metadata while retaining checks for " <> dependency) $ do
        let oldPath = "sample/1.0/sample.cabal"
            newPath = "sample/2.0/sample.cabal"
        output <- compareEntries
          [(oldPath, cabal "1.0" ["synopsis: Old original"]),
           (oldPath, cabal "1.0" ["synopsis: Revised old"]),
           (newPath, cabal "2.0" $ ["synopsis: New original"] <> library dependency),
           (newPath, cabal "2.0" ["synopsis: Revised new"])]
        output `shouldContain` "- Synopsis: Old original\n+ Synopsis: New original"
        output `shouldNotContain` "Revised old"
        output `shouldNotContain` "Revised new"
        output `shouldContain` warning

  describe "diff dependency range checks" $ do
    forM_ [("system-cxx-std-lib", "1.0"), ("rts", "1.0.2")] $ \(package, release) ->
      it ("checks " <> package <> " without a repository package or provides entry") $ do
        let extra = ghcExtraDB "9.6.7"
            placeholderName = mkPackageName package
        first show (runInRange extra placeholderName (parseRange $ "==" <> release))
          `shouldBe` Right (Right (placeholderName, parseRange $ "==" <> release, parseVersion release, True))
        first show (runInRange extra placeholderName (parseRange ">=2"))
          `shouldBe` Right (Right (placeholderName, parseRange ">=2", parseVersion release, False))

    it "uses the repository compiler's runtime version rather than the host compiler's" $ do
      let placeholderName = mkPackageName "rts"
      forM_ [("9.12.3", "1.0.2"), ("9.12.4", "1.0.3")] $ \(compiler, release) ->
        first show (runInRange (ghcExtraDB compiler) placeholderName (parseRange $ "==" <> release))
          `shouldBe` Right (Right (placeholderName, parseRange $ "==" <> release, parseVersion release, True))

    it "does not invent placeholders for older or unknown compilers" $ do
      let placeholderName = mkPackageName "system-cxx-std-lib"
      forM_ ["9.2.8", "99.0.1"] $ \compiler ->
        first show (runInRange (ghcExtraDB compiler) placeholderName anyVersion)
          `shouldBe` Right (Left (placeholderName, anyVersion))

    it "honors explicit compiler provides before placeholder fallback versions" $ do
      let placeholderName = mkPackageName "system-cxx-std-lib"
          extra = Map.adjust (\desc -> desc {_provides = [PkgDependent (toArchLinuxName placeholderName) (Just "2.0")]})
            (ArchLinuxName "ghc") (ghcExtraDB "9.6.7")
      first show (runInRange extra placeholderName (parseRange ">=2"))
        `shouldBe` Right (Right (placeholderName, parseRange ">=2", parseVersion "2.0", True))

    it "uses ghc-libs placeholder metadata when no compiler entry is present" $ do
      let compiler = ghcExtraDB "9.6.7" Map.! ArchLinuxName "ghc"
          extra = Map.singleton (ArchLinuxName "ghc-libs") compiler {_name = ArchLinuxName "ghc-libs"}
          placeholderName = mkPackageName "system-cxx-std-lib"
      first show (runInRange extra placeholderName anyVersion)
        `shouldBe` Right (Right (placeholderName, anyVersion, parseVersion "1.0", True))

    it "does not hide a malformed explicit placeholder version with a fallback" $ do
      let extra = ghcExtraDB "9.6.7"
          placeholderName = mkPackageName "system-cxx-std-lib"
          placeholderArch = toArchLinuxName placeholderName
          desc = (extra Map.! ArchLinuxName "ghc") {_name = placeholderArch, _version = "invalid"}
      case runInRange (Map.insert placeholderArch desc extra) placeholderName anyVersion of
        Left (VersionNoParse rawVersion) -> rawVersion `shouldBe` "invalid"
        result -> expectationFailure $ "expected VersionNoParse, got: " <> show result

    it "does not report a newly added compiler placeholder as missing in diff output" $ do
      let cabal release deps = B8.pack $ unlines $
            ["cabal-version: 1.24", "name: sample", "version: " <> release, "build-type: Simple"]
              <> if null deps then [] else ["library", "  build-depends: " <> deps]
      withIndexEntries [("sample/1.0/sample.cabal", cabal "1.0" ""), ("sample/2.0/sample.cabal", cabal "2.0" "system-cxx-std-lib ==1.0")] $ \path -> do
        (result, output) <- captureStdout $
          runM . runError @MyException . evalState (Map.empty :: Map.Map PackageName [VersionRange])
            . ignoreTrace . runReader (Offline path) . runReader (Map.empty :: FlagAssignments)
            . runReader (parseVersion "9.6.7") . runReader (ghcExtraDB "9.6.7")
            $ diffCabal (mkPackageName "sample") (parseVersion "1.0") (parseVersion "2.0")
        first show result `shouldBe` Right ()
        output `shouldContain` "system-cxx-std-lib"
        output `shouldNotContain` "does not provide this package"

    it "uses a live extra.db version when checking a Hackage dependency range" $ do
      extra <- loadLiveExtraDB
      (hackageName, expectedVersion) <- requireParseableHackagePackage extra

      case runInRange extra hackageName anyVersion of
        Right (Right (actualName, _, actualVersion, inBounds)) -> do
          actualName `shouldBe` hackageName
          actualVersion `shouldBe` expectedVersion
          inBounds `shouldBe` True
        result ->
          expectationFailure $ "expected successful range check, got: " <> show result

    it "reports a malformed live package version as VersionNoParse instead of crashing" $ do
      extra <- loadLiveExtraDB
      (archName, desc) <- requireHaskellPackage extra
      let hackageName = toHackageName archName
          badVersion = _version desc <> "_not_cabal"
          poisonedExtra = Map.insert archName (desc {_version = badVersion}) extra

      case runInRange poisonedExtra hackageName anyVersion of
        Left (VersionNoParse rawVersion) ->
          rawVersion `shouldBe` badVersion
        result ->
          expectationFailure $ "expected VersionNoParse, got: " <> show result

  describe "Hackage preferred-version handling" $ do
    it "does not report masked versions as newer candidates" $ do
      let (preferred, _, name, version100, version101) = maskedHackageDBs
      assertGetNewerVersions preferred name version100 []
      assertGetNewerVersions preferred name version101 []

    it "can still load an exact masked cabal from the raw Hackage DB" $ do
      let (_, raw, name, _, version101) = maskedHackageDBs
      case runGetCabalIncludingDeprecated raw name version101 of
        Right cabal -> do
          let desc = packageDescription cabal
          packageName desc `shouldBe` name
          packageVersion desc `shouldBe` version101
        Left err ->
          expectationFailure $ "expected masked cabal lookup to succeed, got: " <> show err

  describe "pacman build timestamp parsing" $ do
    forM_ ["100", "4000000000"] $ \timestamp ->
      it ("reads build timestamp " <> timestamp) $
        (_buildDate <$> parseDescEntry (syncDescEntry "example" "1.0-1" $ Just timestamp))
          `shouldBe` Just (Just $ read timestamp)

    forM_ [Nothing, Just "", Just "invalid", Just "0", Just "-1"] $ \timestamp ->
      it ("keeps packages with missing or invalid build timestamps: " <> show timestamp) $
        (_buildDate <$> parseDescEntry (syncDescEntry "example" "1.0-1" timestamp))
          `shouldBe` Just Nothing

  describe "sync sorting arguments" $ do
    forM_
      [ ([], Nothing, False),
        (["--reverse"], Nothing, True),
        (["--sort", "name"], Just SyncOptions.SortName, False),
        (["--sort", "updated"], Just SyncOptions.SortUpdated, False),
        (["--sort=pkgrel"], Just SyncOptions.SortPkgrel, False),
        (["--sort", "updated", "--reverse"], Just SyncOptions.SortUpdated, True)
      ] $ \(args, sortKey, reverseOrder) ->
        it ("parses sorting options " <> show args) $
          case execParserPure defaultPrefs (info SyncOptions.checkOptionsParser mempty) args of
            Success options -> options `shouldBe` SyncOptions.CheckOptions False False False sortKey reverseOrder
            _ -> expectationFailure "expected sorting arguments to parse"

    it "combines sorting with existing check options" $
      case execParserPure defaultPrefs (info SyncOptions.checkOptionsParser mempty)
        ["--show-ghc-libs", "--depcheck", "--verbose", "--sort", "pkgrel", "--reverse"] of
        Success options -> options `shouldBe` SyncOptions.CheckOptions True True True (Just SyncOptions.SortPkgrel) True
        _ -> expectationFailure "expected combined check arguments to parse"

    forM_ [["--sort", "unknown"], ["--sort"], ["--reverse", "true"]] $ \args ->
      it ("rejects malformed sorting options " <> show args) $
        case execParserPure defaultPrefs (info SyncOptions.checkOptionsParser mempty) args of
          Success _ -> expectationFailure "expected malformed sorting arguments to fail"
          _ -> pure ()

  describe "sync package sorting" $ do
    forM_ [False, True] $ \depCheck ->
      forM_
        [ ("preserves the existing default order", Nothing, False, ["golf", "foxtrot", "echo", "delta", "charlie", "bravo", "alpha"]),
          ("reverses the default order", Nothing, True, ["alpha", "bravo", "charlie", "delta", "echo", "foxtrot", "golf"]),
          ("sorts by Arch package name", Just SyncOptions.SortName, False, ["alpha", "bravo", "charlie", "delta", "echo", "foxtrot", "golf"]),
          ("reverses package name sorting", Just SyncOptions.SortName, True, ["golf", "foxtrot", "echo", "delta", "charlie", "bravo", "alpha"]),
          ("sorts newest builds first with missing dates last and alphabetical ties", Just SyncOptions.SortUpdated, False, ["bravo", "charlie", "delta", "alpha", "echo", "foxtrot", "golf"]),
          ("sorts oldest builds first with missing dates last and alphabetical ties", Just SyncOptions.SortUpdated, True, ["alpha", "charlie", "delta", "bravo", "echo", "foxtrot", "golf"]),
          ("sorts lowest numeric pkgrel and subreleases first ignoring epochs", Just SyncOptions.SortPkgrel, False, ["alpha", "echo", "delta", "charlie", "bravo", "foxtrot", "golf"]),
          ("sorts highest pkgrel first with reverse, missing releases last and alphabetical ties", Just SyncOptions.SortPkgrel, True, ["bravo", "charlie", "delta", "alpha", "echo", "foxtrot", "golf"])
        ] $ \(label, sortKey, reverseOrder, expected) ->
          it (label <> ", depcheck=" <> show depCheck) $ do
            let (hackage, raw, extra) = syncSortDBs
                options = SyncOptions.CheckOptions False depCheck True sortKey reverseOrder
            (result, output) <- captureStdout $ runSyncCheckWithOptions extra hackage raw options
            show result `shouldBe` "Right ()"
            let packages = [package | entry <- lines output, package <- expected, ("haskell-" <> package) `isInfixOf` entry]
            packages `shouldBe` expected
            let candidates = filter (isInfixOf "has newer versions") $ lines output
            length candidates `shouldBe` length expected
            forM_ candidates $ \entry -> do
              entry `shouldContain` "1.1"
              entry `shouldContain` "1.2"
            if depCheck
              then do
                length (filter (isInfixOf "missing requires >=1") $ lines output) `shouldBe` 2 * length expected
                let details = filter (\entry -> "haskell-" `isInfixOf` entry || "dep:" `isInfixOf` entry) $ lines output
                [listToMaybe [package | package <- expected, ("haskell-" <> package) `isInfixOf` entry] | entry <- details]
                  `shouldBe` concatMap (\package -> [Just package, Nothing, Nothing]) expected
              else output `shouldNotContain` "dep:"

  describe "sync with unsupported cabal formats" $ do
    it "lists newer versions without parsing their cabal files" $ do
      let (preferred, _, _, name) = unsupportedHackageDBs
      assertGetNewerVersions preferred name (parseVersion "1.0") [parseVersion "1.1", parseVersion "2.0.0"]

    it "links packages by index name without parsing the latest cabal file" $ do
      let (preferred, _, extra, name) = unsupportedHackageDBs
      linked <- runM . runReader preferred . runReader extra $ linkedHaskellPackageDescs
      [(archName, _version desc, hackageName) | (archName, desc, hackageName) <- linked]
        `shouldBe` [(toArchLinuxName name, "1.0", name)]

    it "finishes a version check with an unsupported latest cabal file" $ do
      let (preferred, _, extra, _) = unsupportedHackageDBs
      result <- runSyncCheck extra preferred Map.empty False False
      show result `shouldBe` "Right ()"

    it "continues dependency checking past an unsupported cabal file" $ do
      let (preferred, raw, extra, _) = unsupportedHackageDBs
      result <- runSyncCheck extra preferred raw False True
      show result `shouldBe` "Right ()"

  describe "GHC-provided package classification" $ do
    forM_ ["rts", "system-cxx-std-lib"] $ \package ->
      it ("recognizes " <> package <> " without repository provides") $ do
        let name = mkPackageName package
        isGHCLibs name `shouldBe` True
        name `shouldSatisfy` (`elem` ghcProvidedPackages Map.empty)

    forM_ modernGHCPackages $ \package ->
      it ("keeps standalone " <> package <> " outside the unconditional bundled list") $
        isGHCLibs (mkPackageName package) `shouldBe` False

  describe "sync GHC-provided packages" $ do
    forM_ [False, True] $ \depCheck -> do
      it ("excludes bundled tools and libraries by default, depcheck=" <> show depCheck) $ do
        let (hackage, raw, extra) = syncGHCDBs
        (result, output) <- captureStdout $ runSyncCheck extra hackage raw False depCheck
        show result `shouldBe` "Right ()"
        forM_ (["hsc2hs", "haddock", "bundled-library", "base", "rts", "system-cxx-std-lib"] <> modernGHCPackages) $ \package ->
          output `shouldNotContain` ("haskell-" <> package)
        output `shouldContain` "haskell-standalone"

      it ("includes bundled tools and libraries with show-ghc-libs, depcheck=" <> show depCheck) $ do
        let (hackage, raw, extra) = syncGHCDBs
        (result, output) <- captureStdout $ runSyncCheck extra hackage raw True depCheck
        show result `shouldBe` "Right ()"
        forM_ (["hsc2hs", "haddock", "bundled-library", "base", "rts", "system-cxx-std-lib", "standalone"] <> modernGHCPackages) $ \package ->
          output `shouldContain` ("haskell-" <> package)

      it ("still checks hsc2hs when it is not provided by GHC, depcheck=" <> show depCheck) $ do
        let (hackage, raw, extra) = syncGHCDBs
        (result, output) <- captureStdout $ runSyncCheck (Map.delete (ArchLinuxName "ghc") extra) hackage raw False depCheck
        show result `shouldBe` "Right ()"
        output `shouldContain` "haskell-hsc2hs"

      it ("checks newer bundled libraries when installed as standalone packages, depcheck=" <> show depCheck) $ do
        let (hackage, raw, extra) = syncGHCDBs
        (result, output) <- captureStdout $ runSyncCheck (Map.delete (ArchLinuxName "ghc-libs") extra) hackage raw False depCheck
        show result `shouldBe` "Right ()"
        forM_ modernGHCPackages $ \package ->
          output `shouldContain` ("haskell-" <> package)
        forM_ ["rts", "system-cxx-std-lib"] $ \package ->
          output `shouldNotContain` ("haskell-" <> package)

    forM_ [True, False] $ \provided ->
      it ("links GHC-provided CSV rows to the compiler and standalone rows to their packages, provided=" <> show provided) $ do
        let (hackage, _, extra) = syncGHCDBs
            repository = if provided then extra else Map.delete (ArchLinuxName "ghc-libs") extra
            compilerPackages = ["hsc2hs", "haddock", "base", "rts", "system-cxx-std-lib"]
              <> [package | provided, package <- "bundled-library" : modernGHCPackages]
        result <- runM . runError @MyException . runReader hackage . runReader repository $ Submit.genCSV
        case result of
          Left err -> expectationFailure $ show err
          Right rows -> forM_ rows $ \(package, _, url) -> do
            let target = if package `elem` compilerPackages then "ghc" else "haskell-" <> package
            url `shouldBe` "https://archlinux.org/packages/extra/x86_64/" <> target

  describe "sync direct dependency failure classification" $ do
    forM_
      [ ("warns about unchanged upper bounds", ["ansi-wl-pprint ^>=1.0.2"], ["ansi-wl-pprint ^>=1.0.2"], "existing: dep-old=1"),
        ("warns about changed bounds that remain unmet", ["ansi-wl-pprint <1"], ["ansi-wl-pprint <1.1"], "existing: dep-old=1"),
        ("blocks tightened caret bounds that newly exclude the installed version", ["ansi-wl-pprint ^>=1.1.1"], ["ansi-wl-pprint ^>=1.0.2"], "blocked: dep=1"),
        ("blocks newly unmet lower bounds", ["ansi-wl-pprint >=1"], ["ansi-wl-pprint >=2"], "blocked: dep=1"),
        ("blocks exclusions that allow newer versions", ["ansi-wl-pprint >=1"], ["ansi-wl-pprint <1 || >=2"], "blocked: dep=1"),
        ("blocks empty candidate ranges", ["ansi-wl-pprint >=1"], ["ansi-wl-pprint >=2 && <1"], "blocked: dep=1"),
        ("blocks newly added dependencies", [], ["ansi-wl-pprint ^>=1.0.2"], "blocked: dep=1"),
        ("drops failures repaired by the candidate", ["ansi-wl-pprint ^>=1.0.2"], ["ansi-wl-pprint ^>=1.0.2 || ^>=1.1.1"], "ok"),
        ("drops removed dependencies", ["ansi-wl-pprint ^>=1.0.2"], [], "ok")
      ] $ \(label, installedDeps, candidateDeps, expected) ->
        it label $ do
          let (hackage, raw, baseExtra, name) = syncDepCheckDBsWithVersions [("1.0", installedDeps), ("2.0", candidateDeps)] []
              dependency = toArchLinuxName $ mkPackageName "ansi-wl-pprint"
              desc = (baseExtra Map.! toArchLinuxName name) {_name = dependency, _version = "1.1.1", _rawVersion = "1.1.1-1"}
              extra = Map.insert dependency desc baseExtra
          output <- runSyncDepCheckDBs True (hackage, raw, extra, name)
          output `shouldContain` ("2.0 (" <> expected <> ")")
          if expected == "existing: dep-old=1"
            then do
              output `shouldContain` "dep-old: ansi-wl-pprint requires"
              output `shouldNotContain` "dep: ansi-wl-pprint"
            else output `shouldNotContain` "dep-old:"

    it "blocks the tightened hasql-pool bound until hasql-notifications relaxes it again" $ do
      let (hackage, raw, baseExtra, name) = syncDepCheckDBsWithVersions
            [ ("1.0", ["hasql-pool >=0.4 && <1.1"]),
              ("1.1", ["hasql-pool >=0.5 && <0.6"]),
              ("1.2", ["hasql-pool >=0.4.3.1 && <1.1"])
            ] []
          dependency = toArchLinuxName $ mkPackageName "hasql-pool"
          desc = (baseExtra Map.! toArchLinuxName name) {_name = dependency, _version = "0.10.0.1", _rawVersion = "0.10.0.1-2"}
      output <- runSyncDepCheckDBs True (hackage, raw, Map.insert dependency desc baseExtra, name)
      output `shouldContain` "1.1 (blocked: dep=1), 1.2 (ok)"
      output `shouldContain` "dep: hasql-pool requires >=0.5 && <0.6, [extra] has 0.10.0.1"

    it "blocks pantry's new static-bytes failure and warns about the already missing persistent-template" $ do
      let (hackage, raw, baseExtra, name) = syncDepCheckDBsWithVersions
            [ ("1.0", ["static-bytes >=0.1.1", "persistent-template"]),
              ("2.0", ["static-bytes >=0.1.1 && <0.2", "persistent-template"])
            ] []
          dependency = toArchLinuxName $ mkPackageName "static-bytes"
          desc = (baseExtra Map.! toArchLinuxName name) {_name = dependency, _version = "0.2.0", _rawVersion = "0.2.0-1"}
      output <- runSyncDepCheckDBs True (hackage, raw, Map.insert dependency desc baseExtra, name)
      output `shouldContain` "2.0 (blocked: dep=1, dep-old=1)"
      output `shouldContain` "dep: static-bytes requires >=0.1.1 && <0.2, [extra] has 0.2.0"
      output `shouldContain` "dep-old: persistent-template requires >=0, [extra] missing"

    it "warns about missing dependencies already required by the installed version" $ do
      output <- runSyncDepCheckDBs False $
        syncDepCheckDBsWithVersions [("1.0", ["missing >=1"]), ("2.0", ["missing >=2"])] []
      output `shouldContain` "2.0 (existing: dep-old=1)"
      output `shouldNotContain` "blocked:"
      output `shouldNotContain` "dep-old:"

    it "combines new and existing direct and reverse dependency failures" $ do
      output <- runSyncDepCheckDBs True $
        syncDepCheckDBsWithVersions
          [("1.0", ["missing >=1"]), ("2.0", ["missing >=1", "new-missing >=1"])]
          [("new", [Run], "<2"), ("old", [Run], "<1")]
      output `shouldContain` "2.0 (blocked: dep=1, dep-old=1, rdep=1, rdep-old=1)"
      output `shouldContain` "dep: new-missing requires >=1, [extra] missing"
      output `shouldContain` "dep-old: missing requires >=1, [extra] missing"

    it "shows existing direct and reverse failures together as warnings" $ do
      output <- runSyncDepCheckDBs False $
        syncDepCheckDBsWithVersions [("1.0", ["missing >=1"]), ("2.0", ["missing >=1"])] [("old", [Run], "<1")]
      output `shouldContain` "2.0 (existing: dep-old=1, rdep-old=1)"
      output `shouldNotContain` "blocked:"

    it "compares every candidate against the installed version" $ do
      output <- runSyncDepCheckDBs False $
        syncDepCheckDBsWithVersions [("1.0", []), ("1.1", ["missing >=1"]), ("2.0", ["missing >=1"]), ("3.0", ["missing >=1"])] []
      forM_ ["1.1", "2.0", "3.0"] $ \version ->
        output `shouldContain` (version <> " (blocked: dep=1)")
      output `shouldNotContain` "dep-old="

    it "counts both failed ranges when a missing runtime dependency is also needed for setup" $ do
      let (_, baseRaw, extra, name) = syncDepCheckDBsWithVersions [("1.0", ["missing <1"]), ("2.0", ["missing <1"])] []
          raw = Map.adjust
            (\package ->
              package
                { RawHackage.versions = Map.adjust
                    (\version -> version {RawHackage.cabalFile = RawHackage.cabalFile version <> B8.pack "custom-setup\n  setup-depends: missing >=2\n"})
                    (parseVersion "2.0")
                    (RawHackage.versions package)
                })
            name
            baseRaw
      output <- runSyncDepCheckDBs True (Hackage.parseDB raw, raw, extra, name)
      output `shouldContain` "2.0 (existing: dep-old=2)"
      output `shouldContain` "dep-old: missing requires >=2, [extra] missing"
      output `shouldContain` "dep-old: missing requires <1, [extra] missing"

    it "compares a runtime requirement with the installed test requirement on the same package" $ do
      let (_, baseRaw, extra, name) = syncDepCheckDBsWithVersions [("1.0", []), ("2.0", ["missing >=2"])] []
          testDeps = B8.pack "test-suite checks\n  type: exitcode-stdio-1.0\n  main-is: Test.hs\n  build-depends: missing >=1\n"
          raw = Map.adjust
            (\package -> package {RawHackage.versions = Map.adjust
              (\version -> version {RawHackage.cabalFile = RawHackage.cabalFile version <> testDeps})
              (parseVersion "1.0") (RawHackage.versions package)})
            name baseRaw
      output <- runSyncDepCheckDBs True (Hackage.parseDB raw, raw, extra, name)
      output `shouldContain` "2.0 (existing: dep-old=1)"
      output `shouldContain` "dep-old: missing requires >=2, [extra] missing"

    it "warns when changed build dependency bounds were already failing" $ do
      let (_, baseRaw, extra, name) = syncDepCheckDBsWithVersions [("1.0", ["missing <1"]), ("2.0", ["missing <1"])] []
          withTest release range =
            Map.adjust
              (\package ->
                package
                  { RawHackage.versions = Map.adjust
                      (\version ->
                        version
                          { RawHackage.cabalFile =
                              RawHackage.cabalFile version
                                <> B8.pack
                                  ( unlines
                                      [ "test-suite checks",
                                        "  type: exitcode-stdio-1.0",
                                        "  main-is: Test.hs",
                                        "  build-depends: missing " <> range
                                      ]
                                  )
                          }
                      )
                      (parseVersion release)
                      (RawHackage.versions package)
                  }
              )
              name
          raw = withTest "2.0" "==0.9" $ withTest "1.0" "<1" baseRaw
      output <- runSyncDepCheckDBs True (Hackage.parseDB raw, raw, extra, name)
      output `shouldContain` "2.0 (existing: dep-old=2)"
      output `shouldNotContain` "blocked:"
      output `shouldContain` "dep-old: missing requires <1, [extra] missing"
      output `shouldContain` "dep-old: missing requires ==0.9, [extra] missing"
      output `shouldNotContain` "dep: missing requires ==0.9"

    it "reads installed metadata even when that version is deprecated" $ do
      let (_, baseRaw, extra, name) = syncDepCheckDBsWithVersions [("1.0", ["missing >=1"]), ("2.0", ["missing >=1"])] []
          raw = Map.adjust (\package -> package {RawHackage.preferredVersions = B8.pack "Diff >1"}) name baseRaw
      output <- runSyncDepCheckDBs False (Hackage.parseDB raw, raw, extra, name)
      output `shouldContain` "2.0 (existing: dep-old=1)"

    forM_ [False, True] $ \unparseable ->
      it ("keeps failures blocking without readable installed metadata, unparseable=" <> show unparseable) $ do
        let (_, baseRaw, extra, name) = syncDepCheckDBsWithVersions [("1.0", ["missing >=1"]), ("2.0", ["missing >=1"])] []
            changeVersions =
              if unparseable
                then Map.adjust (\version -> version {RawHackage.cabalFile = B8.pack "cabal-version: 999.0\nname: Diff\nversion: 1.0\n"}) (parseVersion "1.0")
                else Map.delete (parseVersion "1.0")
            raw = Map.adjust (\package -> package {RawHackage.versions = changeVersions $ RawHackage.versions package}) name baseRaw
        output <- runSyncDepCheckDBs False (Hackage.parseDB raw, raw, extra, name)
        output `shouldContain` "2.0 (blocked: dep=1)"
        output `shouldNotContain` "dep-old="

  describe "sync reverse dependency failure classification" $ do
    it "counts newly broken and already unmet ranges separately" $ do
      output <- runSyncDepCheck True [] [("new", [Run], "<2"), ("old", [Run], "<1")]
      output `shouldContain` "2.0 (blocked: rdep=1, rdep-old=1)"
      output `shouldContain` "rdep: haskell-new Depends requires <2"
      output `shouldContain` "rdep-old: haskell-old Depends requires <1"
      output `shouldNotContain` "rdep: haskell-old"
      output `shouldNotContain` "rdep-old: haskell-new"

    it "marks candidates with only existing failures differently from new blockers" $ do
      output <- runSyncDepCheck False [] [("old", [Run], "<1")]
      output `shouldContain` "1.1 (existing: rdep-old=1)"
      output `shouldContain` "2.0 (existing: rdep-old=1)"
      output `shouldNotContain` "blocked:"
      output `shouldNotContain` "(ok)"
      output `shouldNotContain` "rdep-old:"

    it "stops counting an existing failure once the candidate satisfies its range" $ do
      output <- runSyncDepCheck False [] [("recovered", [Run], ">=2")]
      output `shouldContain` "1.1 (existing: rdep-old=1)"
      output `shouldContain` "2.0 (ok)"
      output `shouldContain` "3.0 (ok)"

    it "compares every candidate against the installed version" $ do
      output <- runSyncDepCheck False [] [("new", [Run], "<2")]
      output `shouldContain` "1.1 (ok)"
      output `shouldContain` "2.0 (blocked: rdep=1)"
      output `shouldContain` "3.0 (blocked: rdep=1)"
      output `shouldNotContain` "rdep-old="

    it "retains other installed failures when a dependency has an unreadable version" $ do
      let (hackage, raw, base, target) = syncDepCheckDBsWithVersions
            [("1.0", ["bravo <1", "charlie"]), ("2.0", ["bravo <1"])] []
          desc package version = (base Map.! toArchLinuxName target) {_name = package, _version = version}
          bravo = toArchLinuxName $ mkPackageName "bravo"
          charlie = toArchLinuxName $ mkPackageName "charlie"
          extra = Map.insert bravo (desc bravo "1.0") $ Map.insert charlie (desc charlie "1.0a") base
      output <- runSyncDepCheckDBs True (hackage, raw, extra, target)
      output `shouldContain` "2.0 (existing: dep-old=1)"
      plan <- PlanSpec.runPlanDB False [("Diff", Just "2.0")] extra raw
      Plan.planIsReady plan `shouldBe` True
      show (Plan.prettyPlanResult plan) `shouldContain` "dep-old: Diff requires bravo <1"

    it "counts a shared setup and test bound once when classifying the whole pair" $ do
      output <- runSyncDepCheck True [] [("both", [Run], "<2"), ("both", [Make, Check], "<1")]
      output `shouldContain` "2.0 (existing: rdep-old=2)"
      output `shouldContain` "rdep-old: haskell-both Depends requires <2"
      output `shouldContain` "rdep-old: haskell-both MakeDepends requires <1"
      output `shouldNotContain` "rdep-old: haskell-both CheckDepends requires <1"

    it "counts distinct setup and test bounds once each in all three commands" $ do
      let dbs@(_, raw, extra, target) = syncDepCheckDBs [] [("both", [Make], "<2"), ("both", [Check], "<1.5")]
      output <- runSyncDepCheckDBs True dbs
      output `shouldContain` "2.0 (blocked: rdep=2)"
      output `shouldContain` "rdep: haskell-both MakeDepends requires <2"
      output `shouldContain` "rdep: haskell-both CheckDepends requires <1.5"
      (result, _) <- captureStdout $ runRdepCheck extra raw (Just $ parseVersion "2.0") target
      case result of
        Right counts -> counts `shouldBe` RDepCheck.FailureCounts 2 0
        Left err -> expectationFailure $ show err
      plan <- PlanSpec.runPlanDB False [("Diff", Just "2.0")] extra raw
      length (Plan.planProblems plan) `shouldBe` 2
      show (Plan.prettyPlanResult plan) `shouldContain` "rdep: haskell-both CheckDepends requires Diff <1.5"

    it "keeps the warning when an update fixes setup but breaks runtime for the same package" $ do
      output <- runSyncDepCheck True [] [("both", [Run], "<2"), ("both", [Make], ">=2")]
      output `shouldContain` "2.0 (existing: rdep-old=1)"
      output `shouldContain` "rdep-old: haskell-both Depends requires <2"
      output `shouldNotContain` "rdep: haskell-both"

    it "checks a runtime bound even when extra only lists a build dependency" $ do
      let (hackage, raw, baseExtra, target) = syncDepCheckDBs [] [("both", [Run], "<2"), ("both", [Make], ">=0")]
          extra = Map.adjust (\desc -> desc {_depends = []}) (toArchLinuxName $ mkPackageName "both") baseExtra
      output <- runSyncDepCheckDBs True (hackage, raw, extra, target)
      output `shouldContain` "2.0 (blocked: rdep=1)"
      output `shouldContain` "rdep: haskell-both Depends requires <2"

    it "checks all component ranges even when the first runtime bound was satisfied" $ do
      let (_, baseRaw, extra, target) = syncDepCheckDBs [] [("both", [Run], "<2")]
          executable = B8.pack "executable tool\n  main-is: Main.hs\n  build-depends: Diff <1\n"
          raw = Map.adjust
            (\package -> package {RawHackage.versions = Map.map
              (\version -> version {RawHackage.cabalFile = RawHackage.cabalFile version <> executable})
              (RawHackage.versions package)})
            (mkPackageName "both") baseRaw
      output <- runSyncDepCheckDBs True (Hackage.parseDB raw, raw, extra, target)
      output `shouldContain` "2.0 (existing: rdep-old=2)"
      output `shouldContain` "rdep-old: haskell-both Depends requires <2"
      output `shouldContain` "rdep-old: haskell-both Depends requires <1"

    it "keeps direct dependency failures blocking alongside existing reverse failures" $ do
      output <- runSyncDepCheck False ["missing >=1"] [("old", [Run], "<1")]
      output `shouldContain` "2.0 (blocked: dep=1, rdep-old=1)"

  describe "standalone reverse dependency failure classification" $ do
    it "counts all failing sources as existing if any source already failed" $ do
      let reverseDep =
            ReverseDep (toArchLinuxName $ mkPackageName "both")
              [(Run, parseRange "<2"), (Make, parseRange "<1"), (Check, parseRange "<1.5")]
          (doc, counts) = RDepCheck.checkReverseDep (Just (parseVersion "1.0", parseVersion "2.0")) reverseDep
      counts `shouldBe` RDepCheck.FailureCounts 0 3
      show doc `shouldContain` "rdep-old: 2.0 is outside Depends range (<2)"
      show doc `shouldContain` "rdep-old: 2.0 is outside MakeDepends range (<1)"
      show doc `shouldContain` "rdep-old: 2.0 is outside CheckDepends range (<1.5)"

    it "uses the current extra version and totals failures across reverse dependencies" $ do
      let (_, raw, extra, name) = syncDepCheckDBs [] [("new", [Run], "<2"), ("old", [Make, Check], "<1")]
      result <- runRdepCheck extra raw (Just $ parseVersion "2.0") name
      case result of
        Right counts -> counts `shouldBe` RDepCheck.FailureCounts 1 1
        Left err -> expectationFailure $ show err

    it "drops existing failures when the candidate satisfies the range" $ do
      let (_, raw, extra, name) = syncDepCheckDBs [] [("recovered", [Run], ">=2")]
      result <- runRdepCheck extra raw (Just $ parseVersion "2.0") name
      case result of
        Right counts -> counts `shouldBe` RDepCheck.FailureCounts 0 0
        Left err -> expectationFailure $ show err

    it "lists ranges without checking or parsing the current version when no candidate is given" $ do
      let (_, raw, extra, name) = syncDepCheckDBs [] [("old", [Run], "<1")]
          badExtra = Map.adjust (\desc -> desc {_version = "not-a-version"}) (toArchLinuxName name) extra
          reverseDep = ReverseDep (toArchLinuxName $ mkPackageName "old") [(Run, parseRange "<1")]
          (doc, counts) = RDepCheck.checkReverseDep Nothing reverseDep
      counts `shouldBe` RDepCheck.FailureCounts 0 0
      show doc `shouldContain` "Depends: <1"
      show doc `shouldNotContain` "rdep:"
      show doc `shouldNotContain` "rdep-old:"
      result <- runRdepCheck badExtra raw Nothing name
      case result of
        Right actual -> actual `shouldBe` RDepCheck.FailureCounts 0 0
        Left err -> expectationFailure $ show err

    it "reports an unparseable current version instead of guessing the failure classification" $ do
      let (_, raw, extra, name) = syncDepCheckDBs [] [("old", [Run], "<1")]
          badExtra = Map.adjust (\desc -> desc {_version = "not-a-version"}) (toArchLinuxName name) extra
      result <- runRdepCheck badExtra raw (Just $ parseVersion "2.0") name
      case result of
        Left (VersionNoParse version) -> version `shouldBe` "not-a-version"
        other -> expectationFailure $ "expected VersionNoParse, got: " <> show other

    it "exits unsuccessfully only for newly unmet ranges" $ do
      forM_
        [ (RDepCheck.FailureCounts 0 0, Right ()),
          (RDepCheck.FailureCounts 0 2, Right ()),
          (RDepCheck.FailureCounts 1 0, Left $ ExitFailure 1),
          (RDepCheck.FailureCounts 1 2, Left $ ExitFailure 1)
        ]
        $ \(counts, expected) -> do
          result <- try @ExitCode $ RDepCheck.printRdepcheckResult $ pure $ Right counts
          result `shouldBe` expected

  describe "Hackage index revision loading" $ do
    it "retains first cabal files while preserving latest metadata and preferred versions" $ do
      let name = mkPackageName "sample"
          version = parseVersion "1.0"
          original = B8.pack $ unlines ["cabal-version: 1.24", "name: sample", "version: 1.0", "library", "  build-depends: base <5"]
          latest = B8.pack $ unlines ["cabal-version: 1.24", "name: sample", "version: 1.0", "library", "  build-depends: base <6"]
          unchanged = B8.pack $ unlines ["cabal-version: 1.24", "name: sample", "version: 2.0"]
          entries =
            [ ("sample/1.0/package.json", B8.pack "{}"),
              ("sample/1.0/sample.cabal", original),
              ("sample/preferred-versions", B8.pack "sample >=2"),
              ("sample/2.0/sample.cabal", unchanged),
              ("sample/1.0/sample.cabal", latest),
              ("sample/1.0/package.json", B8.pack "{ }"),
              ("sample/preferred-versions", B8.pack "sample <2"),
              ("metadata-only/1.0/package.json", B8.pack "{}")
            ]
          getVersion raw release = RawHackage.versions (raw Map.! name) Map.! release
      withIndexEntries entries $ \path -> do
        expected <- loadRawHackageDB path
        (preferred, raw, revision0) <- loadHackageDBsWithRevisions path
        raw `shouldBe` expected
        Map.keys (preferred Map.! name) `shouldBe` [version]
        RawHackage.cabalFile (getVersion raw version) `shouldBe` latest
        RawHackage.cabalFile (getVersion revision0 version) `shouldBe` original
        RawHackage.metaFile (getVersion revision0 version) `shouldBe` B8.pack "{ }"
        RawHackage.preferredVersions (revision0 Map.! name) `shouldBe` B8.pack "sample <2"
        getVersion revision0 (parseVersion "2.0") `shouldBe` getVersion raw (parseVersion "2.0")
        revision0 Map.! mkPackageName "metadata-only" `shouldBe` raw Map.! mkPackageName "metadata-only"

    it "does not mistake an empty revision 0 for an unseen cabal file" $ do
      let name = mkPackageName "sample"
          version = parseVersion "1.0"
          latest = B8.pack $ unlines ["cabal-version: 1.24", "name: sample", "version: 1.0"]
      withIndexEntries [("sample/1.0/sample.cabal", B8.empty), ("sample/1.0/sample.cabal", latest)] $ \path -> do
        (_, raw, revision0) <- loadHackageDBsWithRevisions path
        RawHackage.cabalFile (RawHackage.versions (raw Map.! name) Map.! version) `shouldBe` latest
        RawHackage.cabalFile (RawHackage.versions (revision0 Map.! name) Map.! version) `shouldBe` B8.empty

  describe "Repository source fallback" $ do
    it "groups Git extension warnings by tag, checking only active modules in the right package" $ do
      let (_, _, extra, name) = syncDepCheckDBs [] []
          metadata = sourceCabal "Diff" "1.1" <> unlines
            [ "  hs-source-dirs: src", "  exposed-modules: Diff.Example",
              "  if impl(ghc >=9.12)", "    other-modules: Future",
              "executable disabled", "  buildable: False", "  main-is: Disabled.hs"
            ]
          files =
            [ ("pkg/Diff.cabal", metadata),
              ("pkg/src/Diff/Example.hs", "-- {-# LANGUAGE NamedDefaults #-}\n{-# LANGUAGE CPP, MultilineStrings #-}\n"),
              ("pkg/src/Future.hs", "{-# LANGUAGE OrPatterns #-}"),
              ("pkg/Disabled.hs", "{-# LANGUAGE RequiredTypeArguments #-}"),
              ("src/Diff/Example.hs", "{-# LANGUAGE ExtendedLiterals #-}"),
              ("worker/Diff.cabal", sourceCabal "Diff" "1.1" <> "  build-depends: missing-worker-dep\n")
            ]
      withGitSourceRepo "Diff" files "v1.1" $ \repo -> do
        callProcess "git" ["-C", repo, "tag", "2.0-release"]
        writeFile (repo </> "pkg/src/Diff/Example.hs") ""
        source <- loadGitSourceDBFromNames (takeDirectory repo) [name]
        let (hackage, raw) = mergeGitSourceDB source Map.empty Map.empty
            check depCheck locations = captureStdout $ runSyncCheckWithSources (gitSourceVersions source Map.empty)
              locations extra hackage raw (SyncOptions.CheckOptions False depCheck False Nothing False)
        (result, output) <- check True (sourceLocations source Map.empty)
        show result `shouldBe` "Right ()"
        output `shouldContain` "1.1 (deps ok, GHC warning)"
        output `shouldContain` "Diff 1.1, 2.0 uses MultilineStrings"
        output `shouldContain` "requires GHC >=9.12.1"
        output `shouldContain` "pkg/src/Diff/Example.hs:2"
        forM_ ["NamedDefaults", "OrPatterns", "RequiredTypeArguments", "ExtendedLiterals"] $ \ext ->
          output `shouldNotContain` ext
        (_, plain) <- check False (sourceLocations source Map.empty)
        plain `shouldNotContain` "MultilineStrings"
        (_, hackageOnly) <- check True (sourceLocations source raw)
        hackageOnly `shouldNotContain` "MultilineStrings"

    it "checks OPTIONS_GHC in an executable from a Mercurial release" $
      withSourceDirectory "Diff" $ \repo -> do
        let hg args = callProcess "hg" ("--cwd" : repo : args)
            (_, _, extra, name) = syncDepCheckDBs [] []
        hg ["init"]
        writeFile (repo </> "Diff.cabal") $ sourceCabal "Diff" "1.0" <> "executable tool\n  main-is: Run.hs\n"
        writeFile (repo </> "Run.hs") "{-# OPTIONS_GHC -Wall -XExtendedLiterals #-}\n"
        hg ["commit", "-Aq", "-u", "arch-hs", "-m", "release"]
        hg ["tag", "-u", "arch-hs", "1.1-release"]
        source <- loadGitSourceDBFromNames (takeDirectory repo) [name]
        let (hackage, raw) = mergeGitSourceDB source Map.empty Map.empty
        (result, output) <- captureStdout $ runSyncCheckWithSources (gitSourceVersions source Map.empty)
          (sourceLocations source Map.empty) extra hackage raw (SyncOptions.CheckOptions False True False Nothing False)
        show result `shouldBe` "Right ()"
        output `shouldContain` "Diff 1.1 uses ExtendedLiterals"
        output `shouldContain` "Run.hs:1"

    it "retries newer Git cabal-version declarations for both sync and reverse dependency checks" $ do
      let name = mkPackageName "oama"
          version = parseVersion "0.19.0"
          body = unlines ["name: oama", "version: 0.19.0", "library", "  build-depends: Diff <2"]
          content = "cabal-version:      999.0\n" <> body
          supported = showCabalSpecVersion cabalSpecLatest
      withGitSourceRepo "oama" [("oama.cabal", content)] "0.19.0" $ \repo -> do
        callProcess "git" ["-C", repo, "tag", "v0.20.0"]
        (source, output) <- captureStdout $ loadGitSourceDBFromNames (takeDirectory repo) [name]
        let (hackage, raw) = mergeGitSourceDB source Map.empty Map.empty
            (_, _, extra, target) = syncDepCheckDBs [] [("oama", [Run], "<2")]
            installed = Map.adjust (\desc -> desc {_version = "0.19.0"}) (toArchLinuxName name) extra
        output `shouldContain` ("Using cabal-version " <> supported <> " for oama 0.19.0, 0.20.0")
        output `shouldContain` "999.0 is unsupported"
        specVersion (packageDescription $ Hackage.cabalFile $ hackage Map.! name Map.! version) `shouldBe` cabalSpecLatest
        RawHackage.cabalFile (RawHackage.versions (raw Map.! name) Map.! version)
          `shouldBe` B8.pack ("cabal-version: " <> supported <> "\n" <> body)
        case runGetCabalIncludingDeprecated raw name (parseVersion "0.20.0") of
          Right cabalFile -> packageVersion (packageDescription cabalFile) `shouldBe` parseVersion "0.20.0"
          Left err -> expectationFailure $ show err
        result <- runRdepCheck installed raw (Just $ parseVersion "2.0") target
        case result of
          Right counts -> counts `shouldBe` RDepCheck.FailureCounts 1 0
          Left err -> expectationFailure $ show err
        readFile (repo </> "oama.cabal") `shouldReturn` content

    it "keeps supported files unchanged and skips invalid files even after a retry" $ do
      let name = mkPackageName "example"
          content = sourceCabal "example" "1.0"
          files =
            [ ("example.cabal", content),
              ("broken.cabal", "cabal-version: 999.0\nname: broken\nversion: invalid\n"),
              ("invalid.cabal", "cabal-version: 3.2\nname: invalid\nversion: 1.0\n")
            ]
      withGitSourceRepo "example" files "1.0" $ \repo -> do
        (source, output) <- captureStdout $ loadGitSourceDBFromNames (takeDirectory repo) [name]
        let (hackage, raw) = mergeGitSourceDB source Map.empty Map.empty
        Map.keys hackage `shouldBe` [name]
        Map.keys raw `shouldBe` [name]
        RawHackage.cabalFile (RawHackage.versions (raw Map.! name) Map.! parseVersion "1.0") `shouldBe` B8.pack content
        output `shouldNotContain` "Using cabal-version"
        output `shouldContain` "Skipping metadata from example 1.0"
        output `shouldContain` "999.0"
        output `shouldNotContain` "cabal-version 3.2"

    it "retries newer Mercurial metadata and keeps the release tag version" $
      withSourceDirectory "example" $ \repo -> do
        let hg args = callProcess "hg" ("--cwd" : repo : args)
            name = mkPackageName "example"
            version = parseVersion "1.2"
        hg ["init"]
        writeFile (repo </> "example.cabal") "cabal-version: 999.0\nname: example\nversion: 0.1\nlibrary\n"
        hg ["commit", "-Aq", "-u", "arch-hs", "-m", "release"]
        hg ["tag", "-u", "arch-hs", "1.2-release"]
        (source, output) <- captureStdout $ loadGitSourceDBFromNames (takeDirectory repo) [name]
        let (_, raw) = mergeGitSourceDB source Map.empty Map.empty
        output `shouldContain` "for example 1.2"
        gitSourceVersions source Map.empty `shouldBe` Map.singleton name (Map.singleton version (FromMercurialSource "example"))
        case runGetCabalIncludingDeprecated raw name version of
          Right cabalFile -> packageVersion (packageDescription cabalFile) `shouldBe` version
          Left err -> expectationFailure $ show err

    it "reads tagged Hedgewars server metadata from Mercurial and ignores untagged tip" $
      withSourceDirectory "hedgewars" $ \repo -> do
        let hg args = callProcess "hg" ("--cwd" : repo : args)
            name = mkPackageName "hedgewars-server"
            path = repo </> "gameServer" </> "hedgewars-server.cabal"
            version = parseVersion "1.0.3"
        hg ["init"]
        createDirectory (takeDirectory path)
        writeFile path (sourceCabal "hedgewars-server" "0.1")
        hg ["commit", "-Aq", "-u", "arch-hs", "-m", "release"]
        hg ["tag", "-u", "arch-hs", "1.0.3-release"]
        hg ["tag", "-u", "arch-hs", "iOS-2.2"]
        writeFile path (sourceCabal "hedgewars-server" "1.1.0")
        hg ["commit", "-u", "arch-hs", "-m", "development"]
        source <- loadGitSourceDBFromNames (takeDirectory repo) [name]
        let (hackage, raw) = mergeGitSourceDB source Map.empty Map.empty
        gitSourceVersions source Map.empty `shouldBe` Map.singleton name (Map.singleton version (FromMercurialSource "hedgewars"))
        gitSourceVersions source hackage `shouldBe` Map.empty
        case runGetCabalIncludingDeprecated raw name version of
          Right cabalFile -> packageVersion (packageDescription cabalFile) `shouldBe` version
          Left err -> expectationFailure $ show err

    it "only selects package versions absent from Hackage" $ do
      let present = mkPackageName "present"
          absent = mkPackageName "absent"
          version = parseVersion "1.2.3"
          otherVersion = parseVersion "2.0"
          hackage = Map.singleton present (Map.singleton version ())
      missingPackageNames (\name -> Map.lookup name hackage)
        [ (present, Nothing),
          (present, Just version),
          (present, Just otherVersion),
          (absent, Nothing)
        ]
        `shouldBe` [present, absent]

    it "indexes a source repository by its Cabal package name" $ do
      let name = mkPackageName "elm"
          version = parseVersion "0.19.1"
      withGitSourceRepo
        "elm"
        [("elm.cabal", sourceCabal "elm" "0.19.0")]
        "v0.19.1"
        $ \repo -> do
          source <- loadGitSourceDBFromNames (takeDirectory repo) [name]
          let (hackage, raw) = mergeGitSourceDB source Map.empty Map.empty
          packageVersion (packageDescription $ Hackage.cabalFile $ hackage Map.! name Map.! version) `shouldBe` version
          case runGetCabalIncludingDeprecated raw name version of
            Right cabalFile ->
              unPackageName (packageName $ packageDescription cabalFile) `shouldBe` "elm"
            Left err -> expectationFailure $ show err

    it "accepts the Arch package base for a preset-resolved source name" $ do
      let name = mkPackageName "elm"
      withGitSourceRepo
        "elm-compiler"
        [("elm.cabal", sourceCabal "elm" "0.19.1")]
        "0.19.1"
        $ \repo -> do
          source <- loadGitSourceDBFromNames (takeDirectory repo) [name]
          let (hackage, _) = mergeGitSourceDB source Map.empty Map.empty
          Map.member name hackage `shouldBe` True

    it "selects the ghc source only by its exact name" $ do
      let exact = mkPackageName "ghc"
          prefixed = mkPackageName "ghc-lib-parser"
      withGitSourceRepo
        "ghc"
        [("ghc.cabal", sourceCabal "ghc" "9.6.7")]
        "9.6.7"
        $ \repo -> do
          prefixedSource <- loadGitSourceDBFromNames (takeDirectory repo) [prefixed]
          let (prefixedHackage, _) = mergeGitSourceDB prefixedSource Map.empty Map.empty
          Map.null prefixedHackage `shouldBe` True

          source <- loadGitSourceDBFromNames (takeDirectory repo) [exact]
          let (hackage, _) = mergeGitSourceDB source Map.empty Map.empty
          Map.member exact hackage `shouldBe` True

    it "indexes all Cabal packages in an exactly matched repository" $ do
      let root = mkPackageName "tamarin-prover"
          theory = mkPackageName "tamarin-prover-theory"
          version = parseVersion "1.12.0"
      withGitSourceRepo
        "tamarin-prover"
        [ ("tamarin-prover.cabal", sourceCabal "tamarin-prover" "1.12.0"),
          ("lib/theory/tamarin-prover-theory.cabal", sourceCabal "tamarin-prover-theory" "1.12.0")
        ]
        "1.12.0"
        $ \repo -> do
          source <- loadGitSourceDBFromNames (takeDirectory repo) [root]
          let (hackage, raw) = mergeGitSourceDB source Map.empty Map.empty
          Map.member root hackage `shouldBe` True
          Map.member theory hackage `shouldBe` True
          Map.member (mkPackageName "tamarin-prover-utils") hackage `shouldBe` False
          case runGetCabalIncludingDeprecated raw theory version of
            Right _ -> pure ()
            Left err -> expectationFailure $ show err

    it "keeps an existing Hackage entry when merging a Git fallback" $ do
      let name = mkPackageName "elm"
          version = parseVersion "0.19.1"
          existing = B8.pack $ sourceCabal "elm" "0.19.1"
          raw =
            Map.singleton name
              (RawHackage.PackageData (B8.pack "elm <1") (Map.singleton version (RawHackage.VersionData existing B8.empty)))
      withGitSourceRepo
        "elm"
        [("elm.cabal", sourceCabal "elm" "0.19.1")]
        "0.19.1"
        $ \repo -> do
          source <- loadGitSourceDBFromNames (takeDirectory repo) [name]
          let existingCabal = fromJust $ parseGenericPackageDescriptionMaybe existing
              hackage = Map.singleton name (Map.singleton version (Hackage.VersionData existingCabal Map.empty))
          let (mergedHackage, merged) = mergeGitSourceDB source hackage raw
          RawHackage.cabalFile (RawHackage.versions (merged Map.! name) Map.! version) `shouldBe` existing
          unPackageName (packageName $ packageDescription $ Hackage.cabalFile $ mergedHackage Map.! name Map.! version)
            `shouldBe` "elm"

    it "labels newer versions from Git provenance" $ do
      let name = mkPackageName "postgrest"
          archName = toArchLinuxName name
          currentVersion = parseVersion "10.1.1"
          newerVersion = parseVersion "10.2.0"
          versionData version =
            RawHackage.VersionData
              (B8.pack $ sourceCabal "postgrest" version)
              B8.empty
          raw =
            Map.singleton name $
              RawHackage.PackageData B8.empty $
                Map.fromList
                  [ (currentVersion, versionData "10.1.1"),
                    (newerVersion, versionData "10.2.0")
                  ]
          hackage = Hackage.parseDB raw
          gitVersions =
            Map.singleton name $
              Map.fromList
                [ (currentVersion, FromGitSource "postgrest-git"),
                  (newerVersion, FromGitSource "postgrest-git")
                ]
          desc =
            PkgDesc
              { _name = archName,
                _version = "10.1.1",
                _rawVersion = "10.1.1-1",
                _buildDate = Nothing,
                _desc = "REST API for any Postgres database",
                _url = Nothing,
                _provides = [],
                _optDepends = [],
                _replaces = [],
                _conflicts = [],
                _depends = [],
                _makeDepends = [],
                _checkDepends = []
              }
          extra = Map.singleton archName desc
          options = SyncOptions.CheckOptions False False True Nothing False
      (result, output) <- captureStdout $ runSyncCheckWithSources gitVersions Map.empty extra hackage raw options
      show result `shouldBe` "Right ()"
      output `shouldContain` "Git"
      output `shouldContain` "postgrest-git"
      output `shouldContain` "has newer version"
      output `shouldContain` "10.2.0"

  describe "PKGBUILD dependency resolution" $ do
    it "uses the extra version when a dependency's latest Cabal file cannot be parsed" $ do
      let (_, _, extra, dependency) = unsupportedHackageDBs
          target = mkPackageName "sample"
          cabal format name version body = B8.pack $ unlines $
            ["cabal-version: " <> format, "name: " <> name, "version: " <> version, "build-type: Simple"] <> body
          entries =
            [ ("sample/1.0/sample.cabal", cabal "1.24" "sample" "1.0" ["library", "  build-depends: Diff"]),
              ("Diff/preferred-versions", B8.pack "Diff >=2"),
              ("Diff/1.0/Diff.cabal", cabal "1.24" "Diff" "1.0" ["library", "  build-depends: fallback-child"]),
              ("Diff/2.0/Diff.cabal", cabal "999.0" "Diff" "2.0" []),
              ("fallback-child/1.0/fallback-child.cabal", cabal "1.24" "fallback-child" "1.0" [])
            ]
      withIndexEntries entries $ \path -> do
        (hackage, raw) <- loadHackageDBs path
        let resolve repo name =
              runM . runError @MyException . ignoreTrace
                . evalState (Set.empty :: Set.Set PackageName)
                . evalState (Map.empty :: Map.Map PackageName [VersionRange])
                . runReader (parseVersion "9.6.7") . runReader (Map.empty :: FlagAssignments)
                . runReader hackage . runReader raw . runReader (repo :: ExtraDB)
                $ getDependencies [] Nothing name
        resolve extra target >>= \case
          Right (graph, _, _) -> Graph.hasEdge dependency (mkPackageName "fallback-child") graph `shouldBe` True
          Left err -> expectationFailure $ show err
        forM_ [(extra, dependency), (Map.empty, target)] $ \(repo, name) ->
          resolve repo name >>= \case
            Left (CabalNoParse pkg version) -> (pkg, version) `shouldBe` (dependency, parseVersion "2.0")
            other -> expectationFailure $ "expected CabalNoParse, got: " <> show other

  describe "reverse dependency revision comparisons" $ do
    it "loads the first and last index entries for exact versions, including deprecated releases" $ do
      let name = mkPackageName "revised"
          version = parseVersion "1.0"
          cabal range = B8.pack $ unlines ["cabal-version: 1.24", "name: revised", "version: 1.0", "build-type: Simple", "library", "  build-depends: Diff " <> range]
          entries =
            [ ("revised/1.0/revised.cabal", cabal "<2"),
              ("revised/preferred-versions", B8.pack "revised <1"),
              ("revised/1.0/revised.cabal", cabal "<3"),
              ("revised/2.0/revised.cabal", B8.pack "unrequested version"),
              ("revised/1.0/revised.cabal", cabal "<1")
            ]
          (_, _, extra, target) = syncDepCheckDBs [] [("revised", [Run], "<1")]
      withIndexEntries entries $ \path -> do
        (latest, original) <- loadRawHackageRevisions [(name, version)] path
        result <- runRdepCheckRevisions extra latest original (Just $ parseVersion "2.0") target
        case result of
          Right counts -> counts `shouldBe` RDepCheck.FailureCounts 0 1
          Left err -> expectationFailure $ show err
        originalResult <- runRdepCheck extra original (Just $ parseVersion "2.0") target
        case originalResult of
          Right counts -> counts `shouldBe` RDepCheck.FailureCounts 1 0
          Left err -> expectationFailure $ show err
        case runGetCabalIncludingDeprecated latest name (parseVersion "2.0") of
          Left (VersionNotFound _ _) -> pure ()
          other -> expectationFailure $ "expected unrequested version to be absent, got: " <> show other

    it "shows both ranges and their new/old classifications while returning latest counts" $ do
      let (doc, counts) = revisionComparison (Just $ parseVersion "2.0") "<1" "<2"
      counts `shouldBe` RDepCheck.FailureCounts 0 1
      show doc `shouldContain` "latest revision (rdep=0, rdep-old=1):"
      show doc `shouldContain` "revision 0 (rdep=1, rdep-old=0):"
      show doc `shouldContain` "rdep-old: 2.0 is outside Depends range (<1)"
      show doc `shouldContain` "rdep: 2.0 is outside Depends range (<2)"

    it "checks all installed ranges separately for each revision" $ do
      let name = toArchLinuxName $ mkPackageName "revised"
          revision setup = Right $ ReverseDep name [(Run, parseRange "<2"), (Make, parseRange setup)]
          versions = Just (parseVersion "1.0", parseVersion "2.0")
          (doc, counts) = RDepCheck.checkReverseDepRevisions versions name (revision ">=2") (revision ">=1")
      counts `shouldBe` RDepCheck.FailureCounts 0 1
      show doc `shouldContain` "latest revision (rdep=0, rdep-old=1):"
      show doc `shouldContain` "revision 0 (rdep=1, rdep-old=0):"

    it "shows when a revision changes whether the candidate is accepted" $ do
      let (doc, counts) = revisionComparison (Just $ parseVersion "2.0") "<2" "<3"
      counts `shouldBe` RDepCheck.FailureCounts 1 0
      show doc `shouldContain` "latest revision (rdep=1, rdep-old=0):"
      show doc `shouldContain` "revision 0 (rdep=0, rdep-old=0):"
      show doc `shouldContain` "Depends: <3"

    it "does not duplicate equal or equivalent dependency ranges" $ do
      forM_ ["<2", ">=0 && <2"] $ \original -> do
        let (doc, counts) = revisionComparison (Just $ parseVersion "2.0") "<2" original
        counts `shouldBe` RDepCheck.FailureCounts 1 0
        show doc `shouldContain` "Depends: <2"
        show doc `shouldNotContain` "latest revision"
        show doc `shouldNotContain` "revision 0"

    it "shows changed ranges when listing without a candidate version" $ do
      let (doc, counts) = revisionComparison Nothing "<2" "<3"
      counts `shouldBe` RDepCheck.FailureCounts 0 0
      show doc `shouldContain` "latest revision:"
      show doc `shouldContain` "revision 0:"
      show doc `shouldContain` "Depends: <2"
      show doc `shouldContain` "Depends: <3"
      show doc `shouldNotContain` "rdep="

    it "shows the available result if either revision cannot be parsed" $ do
      let name = mkPackageName "revised"
          archName = toArchLinuxName name
          parsed = Right $ ReverseDep archName [(Run, parseRange "<2")]
          failed = Left $ CabalNoParse name $ parseVersion "1.0"
          versions = Just (parseVersion "1.0", parseVersion "2.0")
      forM_ [(parsed, failed, RDepCheck.FailureCounts 1 0), (failed, parsed, RDepCheck.FailureCounts 0 0)] $
        \(latest, original, expected) -> do
          let (doc, counts) = RDepCheck.checkReverseDepRevisions versions archName latest original
          counts `shouldBe` expected
          show doc `shouldContain` "latest revision"
          show doc `shouldContain` "revision 0"
          show doc `shouldContain` "unchecked: Unable to parse"
          show doc `shouldContain` "rdep: 2.0 is outside Depends range (<2)"

templatePkgBuild :: PkgBuild.PkgBuild
templatePkgBuild = PkgBuild.PkgBuild
  { PkgBuild._hkgName = "vcr",
    PkgBuild._pkgName = "haskell-vcr",
    PkgBuild._pkgVer = "0.1.0",
    PkgBuild._pkgDesc = "Record and replay HTTP interactions",
    PkgBuild._url = "https://github.com/assertible/vcr#readme",
    PkgBuild._license = "MIT",
    PkgBuild._depends = "",
    PkgBuild._makeDepends = "",
    PkgBuild._sha256sums = "'checksum'",
    PkgBuild._licenseFile = Just "LICENSE",
    PkgBuild._enableUusi = False,
    PkgBuild._removeBoundsWithUusi = [],
    PkgBuild._flags = ""
  }

loadLiveExtraDB :: IO ExtraDB
loadLiveExtraDB = do
  exists <- doesFileExist defaultExtraDBPath
  if exists
    then loadExtraDB defaultExtraDBPath
    else skip $ "pacman database not found: " <> defaultExtraDBPath

requireHaskellSamples :: ExtraDB -> IO [(ArchLinuxName, PkgDesc)]
requireHaskellSamples extra = do
  let samples = take 20 . sortOn (unArchLinuxName . fst) $ haskellPackages extra
  if null samples
    then skip "current extra.db has no Haskell packages"
    else pure samples

requireHaskellPackage :: ExtraDB -> IO (ArchLinuxName, PkgDesc)
requireHaskellPackage extra =
  case listToMaybe $ haskellPackages extra of
    Just sample -> pure sample
    Nothing -> skip "current extra.db has no Haskell packages"

requireParseableHackagePackage :: ExtraDB -> IO (PackageName, Version)
requireParseableHackagePackage extra =
  case listToMaybe $ parseableHaskellPackages extra of
    Just sample -> pure sample
    Nothing -> skip "current extra.db has no Haskell packages with Cabal-style versions"

isPkgrelSuffix :: String -> Bool
isPkgrelSuffix ('-' : rest) = not (null rest)
isPkgrelSuffix _ = False

haskellPackages :: ExtraDB -> [(ArchLinuxName, PkgDesc)]
haskellPackages =
  filter (isHaskellPackage . fst) . Map.toList

parseableHaskellPackages :: ExtraDB -> [(PackageName, Version)]
parseableHaskellPackages =
  mapMaybe
    ( \(archName, PkgDesc {_version}) ->
        case simpleParsec _version of
          Just version -> Just (toHackageName archName, version)
          Nothing -> Nothing
    )
    . haskellPackages

liveDistroRows :: ExtraDB -> DistroCSV
liveDistroRows =
  sortOn
    (\(name, _, _) -> name)
    . fmap toRow
    . haskellPackages
  where
    toRow (archName, PkgDesc {_version}) =
      ( unPackageName hackageName,
        _version,
        "https://archlinux.org/packages/extra/x86_64/" <> packagePath hackageName archName
      )
      where
        hackageName = toHackageName archName

    packagePath hackageName archName
      | isGHCLibs hackageName = "ghc"
      | otherwise = unArchLinuxName archName

runInRange :: ExtraDB -> PackageName -> VersionRange -> Either MyException (Either (PackageName, VersionRange) (PackageName, VersionRange, Version, Bool))
runInRange extra name range =
  run
    . runError @MyException
    . runReader extra
    $ inRange (name, range)

ghcExtraDB :: String -> ExtraDB
ghcExtraDB compiler =
  let (_, _, extra) = syncGHCDBs
      desc = extra Map.! ArchLinuxName "ghc"
   in Map.singleton (ArchLinuxName "ghc") desc {_version = compiler, _rawVersion = compiler <> "-1", _provides = []}

maskedHackageDBs :: (Hackage.HackageDB, RawHackage.HackageDB, PackageName, Version, Version)
maskedHackageDBs =
  (Hackage.parseDB raw, raw, name, version100, version101)
  where
    name = mkPackageName "masked"
    version100 = parseVersion "1.0.0"
    version101 = parseVersion "1.0.1"
    raw =
      Map.singleton
        name
        ( RawHackage.PackageData
            (B8.pack "masked <1.0.1 || >1.0.1")
            ( Map.fromList
                [ (version100, RawHackage.VersionData (cabalFile "1.0.0") (B8.pack "{}")),
                  (version101, RawHackage.VersionData (cabalFile "1.0.1") (B8.pack "{}"))
                ]
            )
        )

    cabalFile version =
      B8.pack $
        unlines
          [ "cabal-version: 1.12",
            "name: masked",
            "version: " <> version,
            "build-type: Simple"
          ]

parseVersion :: String -> Version
parseVersion raw =
  case simpleParsec raw of
    Just version -> version
    Nothing -> error $ "test fixture version does not parse: " <> raw

parseRange :: String -> VersionRange
parseRange raw =
  case simpleParsec raw of
    Just range -> range
    Nothing -> error $ "test fixture range does not parse: " <> raw

runGetNewerVersions :: Hackage.HackageDB -> PackageName -> Version -> Either MyException [Version]
runGetNewerVersions hackage name version =
  run
    . runError @MyException
    . runReader hackage
    $ getNewerVersions name version

assertGetNewerVersions :: Hackage.HackageDB -> PackageName -> Version -> [Version] -> Expectation
assertGetNewerVersions hackage name version expected =
  case runGetNewerVersions hackage name version of
    Right actual -> actual `shouldBe` expected
    Left err -> expectationFailure $ "expected newer versions, got: " <> show err

runGetCabalIncludingDeprecated :: RawHackage.HackageDB -> PackageName -> Version -> Either MyException GenericPackageDescription
runGetCabalIncludingDeprecated hackage name version =
  run
    . runError @MyException
    . runReader hackage
    $ getCabalIncludingDeprecated name version

unsupportedHackageDBs :: (Hackage.HackageDB, RawHackage.HackageDB, ExtraDB, PackageName)
unsupportedHackageDBs =
  (Hackage.parseDB raw, raw, Map.singleton archName desc, name)
  where
    name = mkPackageName "Diff"
    archName = toArchLinuxName name
    raw =
      Map.singleton name $
        RawHackage.PackageData
          (B8.pack "Diff <3")
          ( Map.fromList
              [ (parseVersion "1.1", versionData "1.12" "1.1"),
                (parseVersion "2.0.0", versionData "999.0" "2.0.0"),
                (parseVersion "3.0", versionData "999.0" "3.0")
              ]
          )

    -- Use a future format so the regression survives upgrades of Cabal itself.
    versionData format version =
      RawHackage.VersionData
        ( B8.pack $
            unlines
              [ "cabal-version: " <> format,
                "name: Diff",
                "version: " <> version,
                "build-type: Simple"
              ]
        )
        B8.empty

    desc =
      PkgDesc
        { _name = archName,
          _version = "1.0",
          _rawVersion = "1.0-1",
          _buildDate = Nothing,
          _desc = "Diff algorithm in pure Haskell",
          _url = Nothing,
          _provides = [],
          _optDepends = [],
          _replaces = [],
          _conflicts = [],
          _depends = [],
          _makeDepends = [],
          _checkDepends = []
        }

syncGHCDBs :: (Hackage.HackageDB, RawHackage.HackageDB, ExtraDB)
syncGHCDBs = (Hackage.parseDB raw, raw, extra)
  where
    packages = ["hsc2hs", "haddock", "bundled-library", "base", "rts", "system-cxx-std-lib", "standalone"] <> modernGHCPackages
    raw = Map.fromList
      [ ( mkPackageName package,
          RawHackage.PackageData B8.empty $ Map.singleton (parseVersion "1.1") $
            RawHackage.VersionData
              (B8.pack $ unlines ["cabal-version: 1.12", "name: " <> package, "version: 1.1", "build-type: Simple"])
              B8.empty
        )
        | package <- packages
      ]
    extra = Map.fromList $
      [ (archName, desc archName []) | package <- packages, let archName = toArchLinuxName $ mkPackageName package ]
        <> [ ( archName,
               desc archName [PkgDependent (toArchLinuxName $ mkPackageName package) (Just "1.0") | package <- bundled]
             )
             | (provider, bundled) <- [("ghc", ["hsc2hs", "haddock"]), ("ghc-libs", "bundled-library" : modernGHCPackages)],
               let archName = ArchLinuxName provider
           ]
    desc package provides =
      PkgDesc
        { _name = package,
          _version = "1.0",
          _rawVersion = "1.0-1",
          _buildDate = Nothing,
          _desc = "GHC-provided package fixture",
          _url = Nothing,
          _provides = provides,
          _optDepends = [],
          _replaces = [],
          _conflicts = [],
          _depends = [],
          _makeDepends = [],
          _checkDepends = []
        }

modernGHCPackages :: [String]
modernGHCPackages =
  [ "file-io", "ghc-byteorder", "ghc-experimental", "ghc-internal", "ghc-platform", "ghc-toolchain",
    "haddock-api", "haddock-library", "os-string", "semaphore-compat", "template-haskell-lift", "template-haskell-quasiquoter"
  ]

runSyncCheck :: ExtraDB -> Hackage.HackageDB -> RawHackage.HackageDB -> Bool -> Bool -> IO (Either MyException ())
runSyncCheck extra hackage raw includeGHC depCheck =
  runSyncCheckWithOptions extra hackage raw $ SyncOptions.CheckOptions includeGHC depCheck True Nothing False

runSyncCheckWithOptions :: ExtraDB -> Hackage.HackageDB -> RawHackage.HackageDB -> SyncOptions.CheckOptions -> IO (Either MyException ())
runSyncCheckWithOptions extra hackage raw options =
  runSyncCheckWithSources Map.empty Map.empty extra hackage raw options

runSyncCheckWithSources :: GitSourceVersions -> SourceLocations -> ExtraDB -> Hackage.HackageDB -> RawHackage.HackageDB -> SyncOptions.CheckOptions -> IO (Either MyException ())
runSyncCheckWithSources gitVersions locations extra hackage raw options =
  runM
    . runError @MyException
    . evalState (Map.empty :: Map.Map PackageName [VersionRange])
    . ignoreTrace
    . runReader (Map.empty :: FlagAssignments)
    . runReader (parseVersion "9.6.6")
    . runReader raw
    . runReader hackage
    . runReader extra
    $ Sync.check gitVersions locations options

syncDescEntry :: String -> ArchLinuxVersion -> Maybe String -> Text.Text
syncDescEntry package version buildDate =
  Text.pack $ unlines $
    ["%NAME%", "haskell-" <> package, "", "%VERSION%", version, "", "%DESC%", "Sync sorting fixture", ""]
      <> maybe [] (\timestamp -> ["%BUILDDATE%", timestamp, ""]) buildDate

syncSortDBs :: (Hackage.HackageDB, RawHackage.HackageDB, ExtraDB)
syncSortDBs = (Hackage.parseDB raw, raw, extra)
  where
    packages =
      [ ("alpha", "1.0-2", Just "100"),
        ("bravo", "1.0-10", Just "300"),
        ("charlie", "3:1.0-2.10", Just "200"),
        ("delta", "1.0-2.2", Just "200"),
        ("echo", "1.0-2", Nothing),
        ("foxtrot", "1.0", Just "invalid"),
        ("golf", "1.0-invalid", Just "0")
      ]
    raw = Map.fromList
      [ ( mkPackageName package,
          RawHackage.PackageData B8.empty $ Map.fromList
            [ ( parseVersion version,
                RawHackage.VersionData
                  (B8.pack $ unlines $
                    ["cabal-version: 1.12", "name: " <> package, "version: " <> version, "build-type: Simple"]
                      <> (if version == "1.0" then [] else ["library", "  build-depends: missing >=1"]))
                  B8.empty
              )
              | version <- ["1.0", "1.1", "1.2"]
            ]
        )
        | (package, _, _) <- packages
      ]
    extra = Map.fromList
      [ (toArchLinuxName $ mkPackageName package, desc)
        | (package, version, buildDate) <- packages,
          let desc = case parseDescEntry $ syncDescEntry package version buildDate of
                Just parsed -> parsed
                Nothing -> error $ "invalid sync sorting fixture: " <> package
      ]

runRdepCheck :: ExtraDB -> RawHackage.HackageDB -> Maybe Version -> PackageName -> IO (Either MyException RDepCheck.FailureCounts)
runRdepCheck extra raw = runRdepCheckRevisions extra raw raw

runRdepCheckRevisions :: ExtraDB -> RawHackage.HackageDB -> RawHackage.HackageDB -> Maybe Version -> PackageName -> IO (Either MyException RDepCheck.FailureCounts)
runRdepCheckRevisions extra latest original version name =
  runRdepTargets extra latest original [(name, version)]

runRdepTargets :: ExtraDB -> RawHackage.HackageDB -> RawHackage.HackageDB -> [(PackageName, Maybe Version)] -> IO (Either MyException RDepCheck.FailureCounts)
runRdepTargets extra latest original targets =
  runM
    . runError @MyException
    . evalState (Map.empty :: Map.Map PackageName [VersionRange])
    . ignoreTrace
    . runReader (Map.empty :: FlagAssignments)
    . runReader (parseVersion "9.6.6")
    . runReader latest
    . runReader extra
    $ RDepCheck.checkTargets original targets

sourceCabal :: String -> String -> String
sourceCabal name version =
  unlines
    [ "cabal-version: 1.24",
      "name: " <> name,
      "version: " <> version,
      "build-type: Simple",
      "library"
    ]

withGitSourceRepo :: String -> [(FilePath, String)] -> String -> (FilePath -> IO a) -> IO a
withGitSourceRepo sourceName files tag action =
  withSourceDirectory sourceName $ \repo -> do
    callProcess "git" ["init", "-q", repo]
    callProcess "git" ["-C", repo, "config", "user.email", "arch-hs@example.invalid"]
    callProcess "git" ["-C", repo, "config", "user.name", "arch-hs"]
    forM_ files $ \(path, content) -> do
      let target = repo </> path
      createDirectoryIfMissing True (takeDirectory target)
      writeFile target content
    callProcess "git" ["-C", repo, "add", "."]
    callProcess "git" ["-C", repo, "commit", "-qm", tag]
    callProcess "git" ["-C", repo, "tag", tag]
    action repo

withSourceDirectory :: String -> (FilePath -> IO a) -> IO a
withSourceDirectory sourceName action = do
  temporary <- getTemporaryDirectory
  bracket
    ( do
        (root, handle) <- openBinaryTempFile temporary "arch-hs-source"
        hClose handle
        removeFile root
        createDirectory root
        let repo = root </> sourceName
        createDirectory repo
        pure root
    )
    removeDirectoryRecursive
    $ \root -> action (root </> sourceName)

captureStdout :: IO a -> IO (a, String)
captureStdout action = do
  tmp <- getTemporaryDirectory
  bracket (openBinaryTempFile tmp "arch-hs-output") (\(path, handle) -> hClose handle >> removeFile path) $ \(path, handle) -> do
    result <- bracket (hDuplicate stdout) (\saved -> hFlush stdout >> hDuplicateTo saved stdout >> hClose saved) $ \_ -> do
      hDuplicateTo handle stdout
      action
    hClose handle
    output <- B8.readFile path
    pure (result, B8.unpack output)

revisionComparison :: Maybe Version -> String -> String -> (Doc AnsiStyle, RDepCheck.FailureCounts)
revisionComparison candidate latest original =
  RDepCheck.checkReverseDepRevisions
    ((\version -> (parseVersion "1.0", version)) <$> candidate)
    name
    (Right $ ReverseDep name [(Run, parseRange latest)])
    (Right $ ReverseDep name [(Run, parseRange original)])
  where
    name = toArchLinuxName $ mkPackageName "revised"

withIndexEntries :: [(FilePath, B8.ByteString)] -> (FilePath -> IO a) -> IO a
withIndexEntries entries action = do
  tmp <- getTemporaryDirectory
  bracket (openBinaryTempFile tmp "arch-hs-index.tar") (\(path, handle) -> hClose handle >> removeFile path) $ \(path, handle) -> do
    hClose handle
    C.runConduitRes $
      forM_ entries
        ( \(entryPath, bytes) -> do
            C.yield $ Left $
              Tar.FileInfo
                { Tar.filePath = B8.pack entryPath,
                  Tar.fileUserId = 0,
                  Tar.fileUserName = B8.empty,
                  Tar.fileGroupId = 0,
                  Tar.fileGroupName = B8.empty,
                  Tar.fileMode = 0o644,
                  Tar.fileSize = fromIntegral $ B8.length bytes,
                  Tar.fileType = Tar.FTNormal,
                  Tar.fileModTime = 0
                }
            C.yield $ Right bytes
        )
        C..| void Tar.tar
        C..| C.sinkFile path
    action path

runSyncDepCheck :: Bool -> [String] -> [(String, [DepSrc], String)] -> IO String
runSyncDepCheck verbose deps reverseDeps =
  runSyncDepCheckDBs verbose $ syncDepCheckDBs deps reverseDeps

runSyncDepCheckDBs :: Bool -> (Hackage.HackageDB, RawHackage.HackageDB, ExtraDB, PackageName) -> IO String
runSyncDepCheckDBs verbose (hackage, raw, extra, name) = do
  let currentVersion = parseVersion "1.0"
  result <-
    runM
      . runError @MyException
      . evalState (Map.empty :: Map.Map PackageName [VersionRange])
      . ignoreTrace
      . runReader (Map.empty :: FlagAssignments)
      . runReader (parseVersion "9.6.6")
      . runReader raw
      . runReader hackage
      . runReader extra
      $ do
        versions <- getNewerVersions name currentVersion
        (checked, skipped) <- Sync.checkNewerVersions (reverseDependencyIndex extra) True name currentVersion versions
        pure (show $ Sync.prettyNewerVersions Map.empty verbose (toArchLinuxName name) "1.0-7" name currentVersion checked Map.empty, length skipped)
  case result of
    Right (output, skipped) -> do
      skipped `shouldBe` 0
      pure output
    Left err -> do
      expectationFailure $ "expected dependency check to succeed, got: " <> show err
      pure ""

syncDepCheckDBs :: [String] -> [(String, [DepSrc], String)] -> (Hackage.HackageDB, RawHackage.HackageDB, ExtraDB, PackageName)
syncDepCheckDBs deps = syncDepCheckDBsWithVersions $ ("1.0", []) : [(version, deps) | version <- ["1.1", "2.0", "3.0"]]

syncDepCheckDBsWithVersions :: [(String, [String])] -> [(String, [DepSrc], String)] -> (Hackage.HackageDB, RawHackage.HackageDB, ExtraDB, PackageName)
syncDepCheckDBsWithVersions candidates reverseDeps =
  (Hackage.parseDB raw, raw, extra, name)
  where
    name = mkPackageName "Diff"
    archName = toArchLinuxName name
    grouped = Map.fromListWith (<>) [(rdep, [(sources, range)]) | (rdep, sources, range) <- reverseDeps]
    raw =
      Map.fromList $
        (name, packageData [(version, candidate deps) | (version, deps) <- candidates] "Diff")
          : [(mkPackageName rdep, packageData [("1.0", components ranges)] rdep) | (rdep, ranges) <- Map.toList grouped]

    packageData versions package =
      RawHackage.PackageData B8.empty . Map.fromList $
        [ ( parseVersion version,
            RawHackage.VersionData
              (B8.pack $ unlines $ ["cabal-version: 2.2", "name: " <> package, "version: " <> version, "build-type: Simple"] <> body)
              B8.empty
          )
          | (version, body) <- versions
        ]

    candidate deps =
      if null deps
        then []
        else ["library", "  build-depends: " <> intercalate ", " deps]

    components ranges =
      concat
        [ body
          | (sources, range) <- ranges,
            (include, body) <-
              [ (Run `elem` sources, ["library", "  build-depends: Diff " <> range]),
                (Make `elem` sources, ["custom-setup", "  setup-depends: Diff " <> range]),
                (Check `elem` sources, ["test-suite checks", "  type: exitcode-stdio-1.0", "  main-is: Test.hs", "  build-depends: Diff " <> range])
              ],
            include
        ]

    extra =
      Map.fromList $
        (archName, desc archName)
          : [ ( rdepName,
                (desc rdepName)
                  { _depends = [PkgDependent archName Nothing | any (elem Run . fst) ranges],
                    _makeDepends = [PkgDependent archName Nothing | any (elem Make . fst) ranges],
                    _checkDepends = [PkgDependent archName Nothing | any (elem Check . fst) ranges]
                  }
              )
              | (rdep, ranges) <- Map.toList grouped,
                let rdepName = toArchLinuxName $ mkPackageName rdep
            ]

    desc package =
      PkgDesc
        { _name = package,
          _version = "1.0",
          _rawVersion = "1.0-7",
          _buildDate = Nothing,
          _desc = "Dependency check fixture",
          _url = Nothing,
          _provides = [],
          _optDepends = [],
          _replaces = [],
          _conflicts = [],
          _depends = [],
          _makeDepends = [],
          _checkDepends = []
        }

skip :: String -> IO a
skip reason = pendingWith reason >> error "unreachable"
