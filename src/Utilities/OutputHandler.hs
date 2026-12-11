{-# LANGUAGE ScopedTypeVariables #-}
module Utilities.OutputHandler (write_output, setupCOutput) where

import ArgumentsMain (Output (..), HasExtension (..), OutputFormat (..), InputType (..), Target (..))
import Compiler.ForSyDeIR (IRSystem)
import Compiler.ForSyDeIRToProceduralIR (generateInputHeader)
import Compiler.Scheduler.Common (Schedule (..))
import Control.Monad (unless, when)
import Distribution.Simple.Utils (copyDirectoryRecursive)
import Distribution.Verbosity (silent)
import System.Directory
  ( copyFile,
    createDirectoryIfMissing,
    doesDirectoryExist,
    doesFileExist,
    doesPathExist,
    getCurrentDirectory,
    makeAbsolute,
    removePathForcibly,
  )
import System.FilePath
  ( dropExtension,
    normalise,
    takeBaseName,
    takeDirectory,
    takeExtension,
    takeFileName,
    (</>),
  )

write_output :: Output -> OutputFormat -> [Char] -> FilePath -> IO ()
write_output StdOut _ s _ =
  putStr s
write_output (OutputFile (filename, hasExt)) format s inputPath = do
  let filename1 = case filename of
        Nothing -> takeBaseName inputPath
        Just f -> f
  let filename2 = case hasExt of
        NoFileExtension -> generateDefaultFileName filename1 format
        WithFileExtension -> filename1
  path <- generateOutputPath filename2 format
  writeFile path s

generateOutputPath :: FilePath -> OutputFormat -> IO FilePath
generateOutputPath f OutputC = pure f
generateOutputPath f outputFormat = do
  let outputDir = "output" </> case outputFormat of
        OutputCore -> "core"
        OutputForSyDeIR -> "forsyde-ir"
        OutputForSyDeIRJSON -> "json"
        OutputProceduralIR -> "procedural-ir"
        OutputSchedule -> "schedule"
        OutputForSyDeIO -> "forsyde-io"
  createDirectoryIfMissing True outputDir
  pure (outputDir </> f)

-- Function for generating default file names
generateDefaultFileName :: FilePath -> OutputFormat -> FilePath
generateDefaultFileName f OutputC = f ++ ".c"
generateDefaultFileName f OutputCore = f ++ ".hcr"
generateDefaultFileName f OutputForSyDeIR = f ++ ".fir"
generateDefaultFileName f OutputForSyDeIRJSON = f ++ ".json"
generateDefaultFileName f OutputProceduralIR = f ++ ".pir"
generateDefaultFileName f OutputSchedule = f ++ ".sched"
generateDefaultFileName f OutputForSyDeIO = f ++ ".fiodl"

setupCOutput :: FilePath -> Output -> InputType -> Target -> IRSystem -> Schedule -> IO FilePath
setupCOutput inputPath outputVal effectiveInputType target forsydeIR schedule = do
  let (targetDir, cFilePath) = resolveCOutput inputPath outputVal
  createDirectoryIfMissing True targetDir
  when (effectiveInputType == Predefined) $ do
    let inputHeaderPath = targetDir </> "input.h"
    headerExists <- doesFileExist inputHeaderPath
    unless headerExists $
      writeFile inputHeaderPath (generateInputHeader forsydeIR schedule)
  setupIncludeDir targetDir
  when (target == PC) $
    setupMakefile targetDir
  pure cFilePath

-- | Resolves the target output directory and C source file path based on the input model
-- and the requested output path.
-- - If -o specifies a directory (or has no .c extension), puts main.c inside that directory.
-- - If -o specifies a file with a parent directory (e.g. -o dir/test.c), keeps that file and uses dir.
-- - If -o specifies a simple filename (e.g. -o test.c), creates a folder named after the file stem (e.g. test/test.c).
-- - If default -o main is used, creates a folder named after the model stem (e.g. SDF_example_002/main.c).
resolveCOutput :: FilePath -> Output -> (FilePath, FilePath)
resolveCOutput inputPath outputVal = case outputVal of
  StdOut -> ("", "")
  OutputFile (Just rawPath, hasExt) ->
    resolveCOutput2 rawPath hasExt
  OutputFile (Nothing, hasExt) ->
    let rawPath = "main"
     in resolveCOutput2 rawPath hasExt
  where
    resolveCOutput2 rawPath hasExt =
      let ext = takeExtension rawPath
          dir = takeDirectory rawPath
          stem = takeBaseName inputPath
       in if ext == ".c"
            then
              if dir == "" || dir == "."
                then
                  let outDir = "output" </> dropExtension (takeFileName rawPath)
                   in (outDir, outDir </> takeFileName rawPath)
                else
                  let outDir = "output" </> dir
                   in (outDir, outDir </> takeFileName rawPath)
            else
              let targetDir = case (rawPath, hasExt) of
                    ("main", NoFileExtension) -> "output" </> stem
                    _ -> "output" </> rawPath
               in (targetDir, targetDir </> "main.c")

-- | Copies the repository's `include` directory into the target directory.
setupIncludeDir :: FilePath -> IO ()
setupIncludeDir targetDir = do
  mIncDir <- findTemplatePath "include"
  case mIncDir of
    Nothing -> pure ()
    Just incDir -> do
      absTargetDir <- makeAbsolute targetDir
      absIncDir <- makeAbsolute incDir
      let targetInclude = absTargetDir </> "include"
      -- Don't copy if targetDir already IS or CONTAINS the real include directory 
      unless (normalise targetInclude == normalise absIncDir || normalise absTargetDir == normalise absIncDir) $ do
        exists <- doesDirectoryExist targetInclude
        when exists $
          removePathForcibly targetInclude
        copyDirectoryRecursive silent absIncDir targetInclude

setupMakefile :: FilePath -> IO ()
setupMakefile targetDir = do
  makefilePath <- findTemplatePath "Makefile"
  case makefilePath of
    Nothing -> pure ()
    Just templatePath -> do
      absTargetDir <- makeAbsolute targetDir
      absTemplatePath <- makeAbsolute templatePath
      let targetMakefile = absTargetDir </> "Makefile"
      copyFile absTemplatePath targetMakefile

-- | Searches the current directory and its parents for a template resource.
findTemplatePath :: FilePath -> IO (Maybe FilePath)
findTemplatePath relativePath = do
  cwd <- getCurrentDirectory
  search cwd
  where
    search dir = do
      let candidate = dir </> "templates" </> relativePath
      exists <- doesPathExist candidate
      if exists
        then pure (Just candidate)
        else do
          let parent = takeDirectory dir
          if parent == dir
            then pure Nothing
            else search parent
