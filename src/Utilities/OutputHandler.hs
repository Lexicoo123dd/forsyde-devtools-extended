{-# LANGUAGE ScopedTypeVariables #-}
module Utilities.OutputHandler (write_output, setupCOutput) where

import ArgumentsMain (Output (..), HasExtension (..), OutputFormat (..), InputType (..))
import Compiler.ForSyDeIR (IRSystem)
import Compiler.ForSyDeIRToProceduralIR (generateInputHeader)
import Compiler.Scheduler.Common (Schedule (..))
import Control.Monad (unless, when)
import Distribution.Simple.Utils (copyDirectoryRecursive)
import Distribution.Verbosity (silent)
import System.Directory
  ( createDirectoryIfMissing,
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

write_output :: Output -> OutputFormat -> [Char] -> IO ()
write_output StdOut _ s =
  putStr s
write_output (OutputFile (output_file, WithFileExtension)) _ s =
  writeFile output_file s
write_output (OutputFile (output_file, NoFileExtension)) extension s =
  writeFile (generateDefaultFileName output_file extension) s

-- Function for generating default file names
generateDefaultFileName :: FilePath -> OutputFormat -> FilePath
generateDefaultFileName f OutputC = f ++ ".c"
generateDefaultFileName f OutputCore = f ++ ".hcr"
generateDefaultFileName f OutputForSyDeIR = f ++ ".fir"
generateDefaultFileName f OutputForSyDeIRJSON = f ++ ".json"
generateDefaultFileName f OutputProceduralIR = f ++ ".pir"
generateDefaultFileName f OutputSchedule = f ++ ".sched"

setupCOutput :: FilePath -> Output -> InputType -> IRSystem -> Schedule -> IO FilePath
setupCOutput inputPath outputVal effectiveInputType forsydeIR schedule = do
  let (targetDir, cFilePath) = resolveCOutput inputPath outputVal
  createDirectoryIfMissing True targetDir
  when (effectiveInputType == Predefined) $ do
    let inputHeaderPath = targetDir </> "input.h"
    headerExists <- doesFileExist inputHeaderPath
    unless headerExists $
      writeFile inputHeaderPath (generateInputHeader forsydeIR schedule)
  setupIncludeDir targetDir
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
  OutputFile (rawPath, hasExt) ->
    let ext = takeExtension rawPath
        dir = takeDirectory rawPath
        stem = takeBaseName inputPath
     in if ext == ".c"
          then
            if dir == "" || dir == "."
              then let outDir = "output" </> dropExtension (takeFileName rawPath) in (outDir, outDir </> takeFileName rawPath)
              else (dir, "output" </> rawPath)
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
