{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module Distribution.ArchHs.GitSource
  ( GitSourceDB (..),
    GitSourceVersions,
    PackageVersionSource (..),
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

import Control.Monad (filterM, forM)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import qualified Data.Set as Set
import qualified Data.Text as T
import Distribution.ArchHs.Hackage (HackageDB, RawHackageDB)
import Distribution.ArchHs.Internal.Prelude
import Distribution.ArchHs.Name (toArchLinuxName)
import Distribution.ArchHs.PP (printInfo, printWarn, pretty, (<+>))
import Distribution.ArchHs.Types (ArchLinuxName (unArchLinuxName))
import Distribution.ArchHs.Utils (getPkgName, getPkgVersion)
import qualified Distribution.Hackage.DB as Hackage
import qualified Distribution.Hackage.DB.Unparsed as Unparsed
import Distribution.PackageDescription.Parsec (parseGenericPackageDescriptionMaybe)
import Distribution.PackageDescription.PrettyPrint (showGenericPackageDescription)
import Distribution.Types.PackageId (PackageIdentifier (..))
import System.Exit (ExitCode (ExitSuccess))
import System.Directory (doesDirectoryExist, findExecutable, listDirectory)
import System.FilePath (takeExtension, takeFileName)
import System.Process (readProcessWithExitCode)

defaultSrcDest :: FilePath
defaultSrcDest = "/var/cache/pacman/src"

-- | Cabal files discovered from Git and Mercurial repositories.
--
-- The key is the Cabal package name and version.
data GitSourceDB = GitSourceDB
  { gitHackageDB :: HackageDB,
    gitRawDB :: RawHackageDB,
    gitVersionRepos :: GitSourceVersions
  }

-- | Repository provenance for versions absent from Hackage.
type GitSourceVersions = Map.Map PackageName (Map.Map Version PackageVersionSource)

data PackageVersionSource
  = FromHackage
  | FromGitSource FilePath
  | FromMercurialSource FilePath
  deriving stock (Eq, Ord, Show)

emptyGitSourceDB :: GitSourceDB
emptyGitSourceDB = GitSourceDB Map.empty Map.empty Map.empty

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
  let hackage =
        Map.fromListWith (Map.unionWith (\_ old -> old))
          [ (entryPackage entry, Map.singleton (entryVersion entry) (Hackage.VersionData (entryCabal entry) Map.empty))
            | entry <- entries
          ]
      raw =
        Map.fromListWith mergeRawPackage
          [ ( entryPackage entry,
              Unparsed.PackageData BS.empty $
                Map.singleton (entryVersion entry) (Unparsed.VersionData (entryCabalBytes entry) BS.empty)
            )
            | entry <- entries
          ]
      versionRepos =
        Map.fromListWith (Map.unionWith (\_ old -> old))
          [ (entryPackage entry, Map.singleton (entryVersion entry) (entryRepository entry))
            | entry <- entries
          ]
  pure $ GitSourceDB hackage raw versionRepos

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
        else fmap concat $ forM tags $ \(ref, version) ->
          mapMaybe (parseEntry (source $ takeFileName sourceDir) version) <$> readFiles ref

    parseEntry source version content = do
      let bytes = encodeUtf8 content
      cabalFile <- parseGenericPackageDescriptionMaybe bytes
      let desc = packageDescription cabalFile
          name = getPkgName desc
          -- Raw database consumers reparse the Cabal file independently.
          tagged = cabalFile {packageDescription = desc {package = PackageIdentifier name version}}
          raw = if version == getPkgVersion desc then bytes else encodeUtf8 $ T.pack $ showGenericPackageDescription tagged
      pure $ GitSourceEntry source name version tagged raw

    git args = runVcs "git" ("-C" : sourceDir : args)
    gitTags = do
      tags <- lines <$> git ["for-each-ref", "--sort=refname", "--format=%(refname:strip=2)", "refs/tags"]
      pure [("refs/tags/" <> tag, tag) | tag <- tags]
    gitFiles ref = do
      tree <- lines <$> git ["ls-tree", "-r", "--name-only", ref]
      forM (filter ((== ".cabal") . takeExtension) tree) $ \path ->
        T.pack <$> git ["show", ref <> ":" <> path]

    hg args = runVcs "hg" ("--cwd" : sourceDir : args)
    hgTags = do
      tags <- lines <$> hg ["tags", "-T", "{node} {tag}\\n"]
      pure [(node, tag) | [node, tag] <- map words tags]
    hgFiles node = do
      output <- hg ["cat", "-r", node, "-T", "{data}\\0", "glob:**.cabal"]
      pure $ filter (not . T.null) $ T.splitOn "\0" $ T.pack output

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
