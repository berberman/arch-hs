{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Main (main) where

import Control.Monad (unless)
import qualified Data.Map.Strict as Map
import Distribution.ArchHs.Core
import Distribution.ArchHs.Exception
import Distribution.ArchHs.GitSource (mergeGitSourceRawDB, missingPackageNames)
import Distribution.ArchHs.Hackage
import Distribution.ArchHs.Internal.Prelude
import Distribution.ArchHs.Name (isGHCLibs, isHaskellPackage, toHackageName)
import Distribution.ArchHs.Options
import Distribution.ArchHs.PP
import Distribution.ArchHs.RDepCheck (reverseDependencyPackages)
import Distribution.ArchHs.Types
import qualified Distribution.Hackage.DB.Unparsed as RawHackage
import GHC.IO.Encoding (setLocaleEncoding)
import GHC.IO.Encoding.UTF8 (utf8)
import RDepCheck
import RDepCheck.Args

main :: IO ()
main = printHandledIOException $
  do
    setLocaleEncoding utf8
    Options {..} <- runArgsParser
    let isFlagEmpty = Map.null optFlags

    unless isFlagEmpty $ do
      printInfo "You assigned flags:"
      putDoc $ prettyFlagAssignments optFlags <> line

    extra <- loadExtraDBFromOptions optExtraDB
    let packages =
          [ (toHackageName $ _name desc, version)
            | (target, _) <- optTargets,
              (desc, _) <- reverseDependencyPackages extra target,
              Just version <- [simpleParsec $ _version desc]
          ]
            <> [(target, version) | (target, Just version) <- optTargets, length optTargets > 1]
    (hackage0, revision00) <- loadRawHackageRevisionsFromOptions optHackage packages
    let requested =
          optTargets
            <> [ (toHackageName name, Just version)
                 | (name, desc) <- Map.toList extra,
                   isHaskellPackage name,
                   not (isGHCLibs (toHackageName name)),
                   Just version <- [simpleParsec (_version desc)]
               ]
        lookupVersions name = RawHackage.versions <$> Map.lookup name hackage0
        sourceNames = missingPackageNames lookupVersions requested
    source <- loadGitSourceDBFromOptions optHackage sourceNames
    let hackage = mergeGitSourceRawDB source hackage0
        revision0 = mergeGitSourceRawDB source revision00

    printInfo "Start running..."
    runCheck hackage extra optFlags (subsumeGHCVersion $ checkTargets revision0 optTargets) & printRdepcheckResult

runCheck ::
  RawHackageDB ->
  ExtraDB ->
  FlagAssignments ->
  Sem '[RawHackageEnv, ExtraEnv, FlagAssignmentsEnv, Trace, DependencyRecord, WithMyErr, Embed IO, Final IO] a ->
  IO (Either MyException a)
runCheck extra flags manager =
  runFinal
    . embedToFinal
    . errorToIOFinal
    . evalState Map.empty
    . ignoreTrace
    . runReader manager
    . runReader flags
    . runReader extra
