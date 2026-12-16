{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

module Distribution.ArchHs.Extensions
  ( ExtensionRequirements,
    ExtensionWarnings,
    extensionRequirements,
    checkExtensions,
    prettyExtensionWarnings,
  )
where

import Control.Monad (forM)
import Data.Char (isAlphaNum, isSpace, toUpper)
import Data.Foldable (toList)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import qualified Data.Set as Set
import Distribution.ArchHs.Core (evalComponent)
import Distribution.ArchHs.GitSource
import Distribution.ArchHs.Internal.Prelude
import Distribution.ArchHs.PP
import Distribution.ArchHs.Types (FlagAssignmentsEnv, KnownGHCVersion)
import Distribution.Compiler (CompilerFlavor (GHC))
import qualified Distribution.ModuleName as ModuleName
import Distribution.PackageDescription
import Distribution.Utils.Path (getSymbolicPath)
import System.Exit (ExitCode (..))
import System.FilePath (dropExtension, normalise)
import System.IO.Error (catchIOError)
import System.Process (readProcessWithExitCode)

-- The source paths are only demanded for packages supplied by a repository.
data ExtensionRequirements = Requirements [String] [FilePath]

type ExtensionWarnings = Map.Map Version (Map.Map String (Maybe String))

extensionRequirements ::
  Members [KnownGHCVersion, FlagAssignmentsEnv, Trace] r =>
  GenericPackageDescription -> Sem r ExtensionRequirements
extensionRequirements cabal = do
  libs <- traverse (evalComponent cabal) $ toList (condLibrary cabal) <> map snd (condSubLibraries cabal)
  exes <- traverse (evalComponent cabal . snd) $ condExecutables cabal
  tests <- traverse (evalComponent cabal . snd) $ condTestSuites cabal
  let components =
        [(libBuildInfo lib, map ModuleName.toFilePath $ exposedModules lib) | lib <- libs]
          <> [(buildInfo exe, [mainPath $ modulePath exe]) | exe <- exes]
          <> [(testBuildInfo test, testMain $ testInterface test) | test <- tests]
      active = filter (buildable . fst) components
      extensions info = map prettyShow (allExtensions info)
        <> map prettyShow (toList (defaultLanguage info) <> otherLanguages info)
        <> optionExtensions (hcOptions GHC info)
      files (info, entryPoints) =
        [ dir </> path
          | dir <- case hsSourceDirs info of
              [] -> ["."]
              dirs -> map getSymbolicPath dirs,
            path <- entryPoints <> map ModuleName.toFilePath (otherModules info)
        ]
  pure $ Requirements (concatMap (extensions . fst) active) (concatMap files active)
  where
#if MIN_VERSION_Cabal_syntax(3,14,0)
    mainPath = dropExtension . getSymbolicPath
#else
    mainPath = dropExtension
#endif
    testMain (TestSuiteExeV10 _ path) = [mainPath path]
    testMain (TestSuiteLibV09 _ name) = [ModuleName.toFilePath name]
    testMain (TestSuiteUnsupported _) = []

optionExtensions :: [String] -> [String]
optionExtensions = mapMaybe (stripPrefix "-X")

-- A proposed compiler may not be installed. In that case only report known
-- introduction versions, never extrapolate from the host's language list.
introduced :: String -> Maybe Version
introduced ext = lookup (fromMaybe ext $ stripPrefix "No" ext)
  [ (name, mkVersion [9, minor, 1])
    | (minor, names) <-
        [ (8, ["ExtendedLiterals", "TypeAbstractions"]),
          (10, ["GHC2024", "ListTuplePuns", "RequiredTypeArguments"]),
          (12, ["MultilineStrings", "NamedDefaults", "OrPatterns"]),
          (14, ["ExplicitLevelImports", "ImplicitStagePersistence"])
        ],
      name <- names
  ]

supportedLanguages :: Version -> IO (Maybe (Set.Set String))
supportedLanguages target = do
  version <- query "--numeric-version"
  if version == [prettyShow target]
    then do
      languages <- query "--supported-languages"
      pure $ if null languages then Nothing else Just $ Set.fromList languages
    else pure Nothing
  where
    query flag = flip catchIOError (const $ pure []) $ do
      (status, output, _) <- readProcessWithExitCode "ghc" [flag] ""
      pure $ if status == ExitSuccess then lines output else []

checkExtensions ::
  Version -> SourceLocations -> [((PackageName, Version), ExtensionRequirements)] ->
  IO (Map.Map PackageName ExtensionWarnings)
checkExtensions _ _ [] = pure Map.empty
checkExtensions target locations candidates = do
  supported <- supportedLanguages target
  let unsupported ext = case supported of
        Just languages -> Set.notMember ext languages
        Nothing -> maybe False (target <) $ introduced ext
      metadata =
        [(key, ext, Nothing) | (key, Requirements exts _) <- candidates, ext <- exts, unsupported ext]
      -- Batch all selected revisions in each repository, including monorepos.
      repos = Map.fromListWith (Map.unionWith (<>))
        [ (repo, Map.singleton ref [(key, Set.fromList [normalise (dir </> path) | path <- paths])])
          | (key, Requirements _ paths) <- candidates,
            Just (SourceLocation repo ref dir) <- [Map.lookup key locations]
        ]
  matches <- forM (Map.toList repos) $ \(repo, refs) -> do
    hits <- grepPragmas repo (Map.keys refs)
    pure
      [ (key, ext, Just (path <> ":" <> number))
        | hit <- hits,
          ref : path : number : rest <- [splitOn ":" hit],
          ext <- pragmaExtensions (intercalate ":" rest),
          unsupported ext,
          (key, files) <- Map.findWithDefault [] ref refs,
          Set.member (dropExtension path) files
      ]
  -- Report one representative source location per extension and release.
  pure $ Map.fromListWith (Map.unionWith $ Map.unionWith (<|>))
    [(name, Map.singleton version $ Map.singleton ext location) | ((name, version), ext, location) <- metadata <> concat matches]

grepPragmas :: PackageVersionSource -> [String] -> IO [String]
grepPragmas repo refs = case repo of
  FromGitSource dir -> grep "git" $
    ["-C", dir, "grep", "--no-color", "--threads=1", "-n", "-F", "{-#"] <> refs <> ["--", "*.hs", "*.lhs", "*.hsc"]
  FromMercurialSource dir -> grep "hg" $
    ["--cwd", dir, "grep", "-n", "-T", "{node}:{path}:{lineno}:{texts % \"{text}\"}\\n"]
      <> concatMap (\ref -> ["-r", ref]) refs <> ["{-#", "glob:**.hs", "glob:**.lhs", "glob:**.hsc"]
  FromHackage -> pure []
  where
    grep command args = flip catchIOError (failed . show) $ do
      (status, output, err) <- readProcessWithExitCode command args ""
      case status of
        ExitSuccess -> pure $ lines output
        ExitFailure 1 -> pure []
        _ -> failed err
    failed err = printWarn ("Unable to check source pragmas in" <+> viaShow repo <+> pretty err) >> pure []

pragmaExtensions :: String -> [String]
pragmaExtensions input = case stripPrefix "{-#" (dropWhile isSpace input) of
  Just body | first : _ : _ <- splitOn "#-}" body ->
    case words first of
      keyword : args -> case map toUpper keyword of
        "LANGUAGE" -> filter valid $ concatMap (splitOn ",") args
        "OPTIONS_GHC" -> filter valid $ optionExtensions args
        _ -> []
      _ -> []
  _ -> []
  where
    valid name = not (null name) && all isAlphaNum name

prettyExtensionWarnings :: Version -> PackageName -> ExtensionWarnings -> [Doc AnsiStyle]
prettyExtensionWarnings target name warnings =
  [ annYellow $ "⚠" <+> viaPretty name <+> hsep (punctuate comma $ map viaPretty $ sort versions)
      <+> "uses" <+> pretty ext <+> parens (requirement ext)
      <> maybe mempty (\path -> space <> "at" <+> pretty path) location
    | ((ext, location), versions) <- Map.toList grouped
  ]
  where
    requirement ext = case introduced ext of
      Just version | target < version -> "requires GHC >=" <> viaPretty version <> comma <+> "target" <+> viaPretty target
      _ -> "unsupported by GHC" <+> viaPretty target
    grouped = Map.fromListWith (<>)
      [ ((ext, location), [version])
        | (version, extensions) <- Map.toList warnings, (ext, location) <- Map.toList extensions
      ]
