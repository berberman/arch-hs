{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module Distribution.ArchHs.GitSource
  ( GitSourceDB (..),
    GitSourceVersions,
    PackageVersionSource (..),
    SourceLocation (..),
    SourceLocations,
    sourceLocations,
    defaultSrcDest,
    emptyGitSourceDB,
    gitSourceVersions,
    missingPackageNames,
    loadGitSourceDB,
    loadGitSourceDBFromNames,
    mergeGitSourceHackageDB,
    mergeGitSourceDB,
    mergeGitSourceRawDB,
    sourceForVersion,
  )
where

import Control.Monad (filterM, forM, forM_)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import qualified Data.Set as Set
import qualified Data.Text as T
import Distribution.ArchHs.Hackage (HackageDB, RawHackageDB)
import Distribution.ArchHs.Internal.Prelude
import Distribution.ArchHs.Name (toArchLinuxName)
import Distribution.ArchHs.PP (printInfo, printWarn, pretty, viaPretty, (<+>))
import Distribution.ArchHs.Types (ArchLinuxName (unArchLinuxName))
import Distribution.ArchHs.Utils (getPkgName, getPkgVersion)
import Distribution.CabalSpecVersion (cabalSpecLatest, cabalSpecToVersionDigits)
import qualified Distribution.Hackage.DB as Hackage
import qualified Distribution.Hackage.DB.Unparsed as Unparsed
import Distribution.PackageDescription.Parsec (parseGenericPackageDescriptionMaybe, scanSpecVersion)
import Distribution.PackageDescription.PrettyPrint (showGenericPackageDescription)
import Distribution.Types.PackageId (PackageIdentifier (..))
import System.Exit (ExitCode (ExitSuccess))
import System.Directory (doesDirectoryExist, findExecutable, listDirectory)
import System.FilePath (takeDirectory, takeExtension, takeFileName)
import System.Process (readProcessWithExitCode)

defaultSrcDest :: FilePath
defaultSrcDest = "/var/cache/pacman/src"

-- | Cabal files discovered from Git and Mercurial repositories.
--
-- The key is the Cabal package name and version.
data GitSourceDB = GitSourceDB
  { gitHackageDB :: HackageDB,
    gitRawDB :: RawHackageDB,
    gitVersionRepos :: GitSourceVersions,
    gitLocations :: SourceLocations
  }

-- | Repository provenance for versions absent from Hackage.
type GitSourceVersions = Map.Map PackageName (Map.Map Version PackageVersionSource)

data PackageVersionSource
  = FromHackage
  | FromGitSource FilePath
  | FromMercurialSource FilePath
  deriving stock (Eq, Ord, Show)

-- Keep the exact tag or node and package directory for reading source pragmas.
data SourceLocation = SourceLocation PackageVersionSource String FilePath

type SourceLocations = Map.Map (PackageName, Version) SourceLocation

-- Checks parse the raw database, where even deprecated Hackage releases win.
sourceLocations :: GitSourceDB -> RawHackageDB -> SourceLocations
sourceLocations source raw = Map.filterWithKey absent (gitLocations source)
  where
    absent (name, version) _ = maybe True (Map.notMember version . Unparsed.versions) $ Map.lookup name raw

emptyGitSourceDB :: GitSourceDB
emptyGitSourceDB = GitSourceDB Map.empty Map.empty Map.empty Map.empty

-- | Retain only versions that were absent from the original Hackage database.
-- Hackage entries win during merging, so those versions must remain attributed
-- to Hackage even when a repository contains matching tags.
gitSourceVersions :: GitSourceDB -> HackageDB -> GitSourceVersions
gitSourceVersions source hackage =
  Map.mapMaybeWithKey fallbackVersions (gitVersionRepos source)
  where
    fallbackVersions name repos =
      let hackageVersions = maybe Set.empty Map.keysSet $ Map.lookup name hackage
          fallback = Map.filterWithKey (\version _ -> Set.notMember version hackageVersions) repos
       in if Map.null fallback then Nothing else Just fallback

sourceForVersion :: GitSourceVersions -> PackageName -> Version -> PackageVersionSource
sourceForVersion sources name version =
  case Map.lookup name sources >>= Map.lookup version of
    Just source -> source
    Nothing -> FromHackage

-- | Select requested package names whose exact version is absent from a
-- Hackage database. An omitted version only requires the package name to be
-- absent.
missingPackageNames :: (PackageName -> Maybe (Map.Map Version a)) -> [(PackageName, Maybe Version)] -> [PackageName]
missingPackageNames lookupVersions = mapMaybe missing
  where
    missing (name, Nothing) =
      case lookupVersions name of
        Nothing -> Just name
        Just _ -> Nothing
    missing (name, Just version) =
      case lookupVersions name of
        Nothing -> Just name
        Just versions
          | Map.notMember version versions -> Just name
          | otherwise -> Nothing

data GitSourceEntry = GitSourceEntry
  { entryRepository :: PackageVersionSource,
    entryLocation :: SourceLocation,
    entryPackage :: PackageName,
    entryVersion :: Version,
    entryCabal :: GenericPackageDescription,
    entryCabalBytes :: BS.ByteString
  }

-- | Scan each repository's tags and index all Cabal files found there.
--
-- This never checks out, fetches, or clones a repository.
loadGitSourceDB :: [FilePath] -> IO GitSourceDB
loadGitSourceDB sourceDirs = do
  entries <- concat <$> traverse loadSource sourceDirs
  -- Repositories such as elm-compiler have multiple Cabal files declaring the
  -- same release. Use the first file for both metadata views and source paths.
  let releases =
        Map.fromListWith (Map.unionWith (\_ old -> old))
          [ (entryPackage entry, Map.singleton (entryVersion entry) entry)
            | entry <- entries
          ]
      hackage = fmap (fmap (\entry -> Hackage.VersionData (entryCabal entry) Map.empty)) releases
      raw = fmap (Unparsed.PackageData BS.empty . fmap (\entry -> Unparsed.VersionData (entryCabalBytes entry) BS.empty)) releases
      versionRepos = fmap (fmap entryRepository) releases
      locations = Map.fromList
        [ ((name, version), entryLocation entry)
          | (name, versions) <- Map.toList releases, (version, entry) <- Map.toList versions
        ]
  pure $ GitSourceDB hackage raw versionRepos locations

-- | Discover repositories in an SRCDEST directory whose names exactly match
-- either the requested Hackage package or its Arch package base. A matched
-- repository is scanned for all Cabal packages it contains.
loadGitSourceDBFromNames :: FilePath -> [PackageName] -> IO GitSourceDB
loadGitSourceDBFromNames _ [] = pure emptyGitSourceDB
loadGitSourceDBFromNames root names = do
  exists <- doesDirectoryExist root
  if not exists
    then do
      printWarn $ "SRCDEST directory not found:" <+> pretty root
      pure emptyGitSourceDB
    else do
      entries <- listDirectory root
      let requested =
            Set.fromList
              [ alias
                | name <- names,
                  alias <- [unPackageName name, unArchLinuxName $ toArchLinuxName name]
              ]
          matches entry = entry `Set.member` requested
          candidates = [root </> entry | entry <- entries, matches entry]
      sourceDirs <- filterM doesDirectoryExist candidates
      loadGitSourceDB sourceDirs

loadSource :: FilePath -> IO [GitSourceEntry]
loadSource sourceDir = do
  bare <- doesDirectoryExist (sourceDir </> "objects")
  worktree <- doesDirectoryExist (sourceDir </> ".git")
  mercurial <- doesDirectoryExist (sourceDir </> ".hg")
  case (bare || worktree, mercurial) of
    (_, True) -> do
      executable <- findExecutable "hg"
      case executable of
        Nothing -> printWarn ("hg is required to read" <+> pretty sourceDir) >> pure []
        Just _ -> loadEntries "Mercurial" FromMercurialSource hgTags hgFiles
    (True, _) -> loadEntries "Git" FromGitSource gitTags gitFiles
    _ -> pure []
  where
    loadEntries label source listTags readFiles = do
      printInfo $ "Loading" <+> label <+> "source from" <+> pretty sourceDir
      tags <- mapMaybe tagVersion <$> listTags
      if null tags
        then printWarn ("No" <+> label <+> "tags found in" <+> pretty sourceDir) >> pure []
        else do
          results <- fmap concat $ forM tags $ \(ref, version) ->
            map (parseEntry source ref version) <$> readFiles ref
          warnRetries results
          pure $ mapMaybe fst results

    supported = mkVersion $ cabalSpecToVersionDigits cabalSpecLatest

    -- A repository can have many releases declaring the same newer spec.
    warnRetries results = do
      let retries = Map.fromListWith Set.union
            [ ((entryPackage <$> entry, declared), Set.singleton version)
              | (entry, Just (version, declared)) <- results
            ]
      forM_ (Map.toList retries) $ \((name, declared), versions) -> do
        let releases = pretty $ intercalate ", " $ prettyShow <$> Set.toList versions
        case name of
          Just packageName ->
            printWarn $ "Using cabal-version" <+> viaPretty supported <+> "for" <+> viaPretty packageName <+> releases
              <+> "(declared" <+> viaPretty declared <+> "is unsupported)"
          Nothing ->
            printWarn $ "Skipping metadata from" <+> pretty (takeFileName sourceDir) <+> releases
              <+> "after parsing failed with cabal-version" <+> viaPretty declared <+> "and" <+> viaPretty supported

    parseEntry source ref version (path, content) =
      let bytes = encodeUtf8 content
          location = SourceLocation (source sourceDir) ref (takeDirectory path)
          entry = taggedEntry (source $ takeFileName sourceDir) location version
       in case parseGenericPackageDescriptionMaybe bytes of
            -- Cabal scans the first line for the spec before parsing any fields.
            Nothing | Just declared <- scanSpecVersion bytes, declared > supported ->
              let adjusted = encodeUtf8 $ "cabal-version: " <> T.pack (prettyShow supported) <> T.dropWhile (/= '\n') content
               in (entry adjusted <$> parseGenericPackageDescriptionMaybe adjusted, Just (version, declared))
            parsed -> (entry bytes <$> parsed, Nothing)

    taggedEntry source location version bytes cabalFile =
      let desc = packageDescription cabalFile
          name = getPkgName desc
          -- Raw database consumers reparse the Cabal file independently.
          tagged = cabalFile {packageDescription = desc {package = PackageIdentifier name version}}
          raw = if version == getPkgVersion desc then bytes else encodeUtf8 $ T.pack $ showGenericPackageDescription tagged
       in GitSourceEntry source location name version tagged raw

    git args = runVcs "git" ("-C" : sourceDir : args)
    gitTags = do
      tags <- lines <$> git ["for-each-ref", "--sort=refname", "--format=%(refname:strip=2)", "refs/tags"]
      pure [("refs/tags/" <> tag, tag) | tag <- tags]
    gitFiles ref = do
      tree <- lines <$> git ["ls-tree", "-r", "--name-only", ref]
      forM (filter ((== ".cabal") . takeExtension) tree) $ \path ->
        (,) path . T.pack <$> git ["show", ref <> ":" <> path]

    hg args = runVcs "hg" ("--cwd" : sourceDir : args)
    hgTags = do
      tags <- lines <$> hg ["tags", "-T", "{node} {tag}\\n"]
      pure [(node, tag) | [node, tag] <- map words tags]
    hgFiles node = do
      output <- hg ["cat", "-r", node, "-T", "{path}\\0{data}\\0", "glob:**.cabal"]
      let files (path : content : rest) = (T.unpack path, content) : files rest
          files _ = []
      pure $ files $ T.splitOn "\0" $ T.pack output

    runVcs command args = do
      (exitCode, output, _) <- readProcessWithExitCode command args ""
      pure $ if exitCode == ExitSuccess then output else ""

tagVersion :: (String, String) -> Maybe (String, Version)
tagVersion (ref, tag) = do
  let release = T.pack $ fromMaybe tag $ stripPrefix "v" tag
      number = fromMaybe release $ T.stripSuffix "-release" release
  version <- simpleParsec (T.unpack number)
  if T.pack (prettyShow version) == number then Just (ref, version) else Nothing

mergeGitSourceDB :: GitSourceDB -> HackageDB -> RawHackageDB -> (HackageDB, RawHackageDB)
mergeGitSourceDB source hackage raw =
  (mergeGitSourceHackageDB source hackage, mergeGitSourceRawDB source raw)

mergeGitSourceHackageDB :: GitSourceDB -> HackageDB -> HackageDB
mergeGitSourceHackageDB source hackage =
  Map.unionWith (Map.unionWith (\old _ -> old)) hackage (gitHackageDB source)

mergeGitSourceRawDB :: GitSourceDB -> RawHackageDB -> RawHackageDB
mergeGitSourceRawDB source raw =
  Map.unionWith mergeRawPackage raw (gitRawDB source)

mergeRawPackage :: Unparsed.PackageData -> Unparsed.PackageData -> Unparsed.PackageData
mergeRawPackage old new =
  old
    { Unparsed.versions = Map.union (Unparsed.versions old) (Unparsed.versions new)
    }
