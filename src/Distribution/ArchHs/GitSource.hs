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
import Data.Maybe (mapMaybe)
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
import System.Exit (ExitCode (ExitSuccess))
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath (takeExtension, takeFileName)
import System.Process (readProcessWithExitCode)

defaultSrcDest :: FilePath
defaultSrcDest = "/var/cache/pacman/src"

-- | Cabal files discovered from Git repositories.
--
-- The key is the Cabal package name and version.
data GitSourceDB = GitSourceDB
  { gitHackageDB :: HackageDB,
    gitRawDB :: RawHackageDB,
    gitVersionRepos :: Map.Map PackageName (Map.Map Version FilePath)
  }

-- | Versions that were added by the Git fallback rather than Hackage.
type GitSourceVersions = Map.Map PackageName (Map.Map Version FilePath)

data PackageVersionSource
  = FromHackage
  | FromGitSource FilePath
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
    Just repository -> FromGitSource repository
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
  { entryRepository :: FilePath,
    entryPackage :: PackageName,
    entryVersion :: Version,
    entryCabal :: GenericPackageDescription,
    entryCabalBytes :: BS.ByteString
  }

-- | Scan each repository's tags and index all Cabal files found there.
--
-- This only reads Git objects. It never checks out, fetches, clones, or writes
-- to the source directories.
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
      sourceDirs <- filterM isGitDirectory candidates
      loadGitSourceDB sourceDirs

isGitDirectory :: FilePath -> IO Bool
isGitDirectory sourceDir = do
  bare <- doesDirectoryExist (sourceDir </> "objects")
  worktree <- doesDirectoryExist (sourceDir </> ".git")
  pure (bare || worktree)

loadSource :: FilePath -> IO [GitSourceEntry]
loadSource sourceDir = do
  exists <- doesDirectoryExist sourceDir
  if not exists
    then do
      printWarn $ "Git source not found:" <+> pretty sourceDir
      pure []
    else do
      printInfo $ "Loading Git source from" <+> pretty sourceDir
      entries <- loadEntries sourceDir
      pure entries

loadEntries :: FilePath -> IO [GitSourceEntry]
loadEntries sourceDir = do
  tags <- gitLines sourceDir ["for-each-ref", "--sort=refname", "--format=%(refname:short)", "refs/tags"]
  if null tags
    then do
      printWarn $ "No Git tags found in" <+> pretty sourceDir
      pure []
    else fmap concat $ forM tags $ \ref -> do
      tree <- gitLines sourceDir ["ls-tree", "-r", "--name-only", ref]
      fmap concat $
        forM (filter ((== ".cabal") . takeExtension) tree) $ \path -> do
          content <- gitText sourceDir ["show", ref <> ":" <> path]
          pure $
            case parseGenericPackageDescriptionMaybe (encodeUtf8 $ T.pack content) of
              Just cabalFile ->
                [ GitSourceEntry
                    (takeFileName sourceDir)
                    (getPkgName $ packageDescription cabalFile)
                    (getPkgVersion $ packageDescription cabalFile)
                    cabalFile
                    (encodeUtf8 $ T.pack content)
                ]
              Nothing -> []

gitLines :: FilePath -> [String] -> IO [String]
gitLines sourceDir args = maybe [] lines <$> git sourceDir args

gitText :: FilePath -> [String] -> IO String
gitText sourceDir args = maybe "" id <$> git sourceDir args

git :: FilePath -> [String] -> IO (Maybe String)
git sourceDir args = do
  (exitCode, output, _) <- readProcessWithExitCode "git" ("-C" : sourceDir : args) ""
  pure $
    case exitCode of
      ExitSuccess -> Just output
      _ -> Nothing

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
