{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE ViewPatterns #-}

module Main (main) where

import Args
import Check
import Control.Monad (unless)
import qualified Data.Map.Strict as Map
import Distribution.ArchHs.Core (subsumeGHCVersion)
import Distribution.ArchHs.Exception
import Distribution.ArchHs.GitSource (GitSourceVersions, SourceLocations, gitSourceVersions, mergeGitSourceDB, missingPackageNames, sourceLocations)
import Distribution.ArchHs.Hackage
import Distribution.ArchHs.Internal.Prelude
import Distribution.ArchHs.Name (isGHCLibs, isHaskellPackage, toHackageName)
import Distribution.ArchHs.Options
import Distribution.ArchHs.PP
import Distribution.ArchHs.Types
import Network.HTTP.Client
import Network.HTTP.Client.TLS (newTlsManager)
import Submit
import System.Directory (doesFileExist)
import System.Environment (lookupEnv)

main :: IO ()
main = runArgsParser >>= runMode

runCheck ::
  GitSourceVersions ->
  SourceLocations ->
  ExtraDB ->
  HackageDB ->
  RawHackageDB ->
  CheckOptions ->
  IO (Either MyException ())
runCheck gitVersions locations extra hackage rawHackage options@CheckOptions {..} =
  ( runFinal
      . embedToFinal @IO
      . errorToIOFinal
      . evalState (Map.empty :: Map.Map PackageName [VersionRange])
      . ignoreTrace
      . runReader (Map.empty :: FlagAssignments)
      . runReader rawHackage
      . runReader hackage
      . runReader extra
  )
    ( if optDepCheck
        then subsumeGHCVersion $ check gitVersions locations options
        else runReader nullVersion $ check gitVersions locations options
    )

runSubmit ::
  ExtraDB ->
  HackageDB ->
  Manager ->
  Maybe String ->
  FilePath ->
  Bool ->
  IO (Either MyException ())
runSubmit extra hackage manager token output upload =
  ( runFinal
      . embedToFinal @IO
      . errorToIOFinal
      . runReader manager
      . runReader hackage
      . runReader extra
  )
    (submit token output upload)

runMode :: Mode -> IO ()
runMode = \case
  Submit CommonOptions {..} SubmitOptions {..} -> do
    extra <- loadExtraDBFromOptions optExtraDB
    hackage0 <- loadHackageDBFromOptions optHackage
    let requested =
          [ (toHackageName name, Just version)
            | (name, desc) <- Map.toList extra,
              isHaskellPackage name,
              not (isGHCLibs (toHackageName name)),
              Just version <- [simpleParsec (_version desc)]
          ]
        sourceNames = missingPackageNames (\name -> Map.lookup name hackage0) requested
    source <- loadGitSourceDBFromOptions optHackage sourceNames
    let (hackage, _) = mergeGitSourceDB source hackage0 Map.empty

    token <- lookupEnv "HACKAGE_API_TOKEN"

    when (null token) $
      printWarn "You didn't set HACKAGE_API_TOKEN, dry run only."

    let hasOutput = not $ null optOutput
    when hasOutput $ do
      printInfo $ "Output will be dumped to" <+> pretty optOutput
      exist <- doesFileExist optOutput
      when exist $
        printWarn $
          "File" <+> pretty optOutput <+> "already existed" <+> "overwrite it"

    printInfo "Start running..."
    unless (optUpload || hasOutput) $
      printWarn "Run diff and check only"

    manager <- newTlsManager
    runSubmit extra hackage manager token optOutput optUpload & printAppResult
  Check CommonOptions {..} options@CheckOptions {..} -> do
    extra <- loadExtraDBFromOptions optExtraDB
    (hackage0, rawHackage0) <-
      if optDepCheck
        then loadHackageDBsFromOptions optHackage
        else do
          hackage <- loadHackageDBFromOptions optHackage
          pure (hackage, Map.empty)
    let requested =
          [ (toHackageName name, Just version)
            | (name, desc) <- Map.toList extra,
              isHaskellPackage name,
              not (isGHCLibs (toHackageName name)),
              Just version <- [simpleParsec (_version desc)]
          ]
        sourceNames = missingPackageNames (\name -> Map.lookup name hackage0) requested
    source <- loadGitSourceDBFromOptions optHackage sourceNames
    let (hackage, rawHackage) = mergeGitSourceDB source hackage0 rawHackage0
        gitVersions = gitSourceVersions source hackage0
    runCheck gitVersions (sourceLocations source rawHackage0) extra hackage rawHackage options & printAppResult
  List ExtraDBOptions {..} ListOptions {..} -> do
    extra <- loadExtraDBFromOptions
    putStrLn $
      unlines
        [ unArchLinuxName name <> (if optWithVersion then ": " <> version else "")
          | (name, _version -> version) <- Map.toList extra,
            isHaskellPackage name
        ]
