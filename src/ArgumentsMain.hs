-- | Defines the command-line arguments and parsing logic for ForSyDe DevTools.
module ArgumentsMain where

import Data.Char (toLower)
import Options.Applicative
import System.FilePath (takeExtension)

-- | Represents an input source.
data Input
  = InputFile FilePath

-- | Represents an output destination, either a file or stdout.
data Output
  = OutputFile (Maybe FilePath, HasExtension)
  | StdOut

-- | Specifies whether an output file has a file extension.
data HasExtension
  = WithFileExtension
  | NoFileExtension

-- | Specifies the supported input formats.
data InputFormat
  = InputForSyDe
  | InputCore
  | InputForSyDeIR
  | InputForSyDeIRJSON
  | InputProceduralIR

-- | Specifies the supported output formats.
data OutputFormat
  = OutputC
  | OutputCore
  | OutputForSyDeIR
  | OutputForSyDeIRJSON
  | OutputProceduralIR
  | OutputSchedule
  | OutputForSyDeIO

-- | Specifies the target platform for generated code.
data Target
  = PC
  | PICO2
  deriving (Eq)

-- | Specifies the source of input tokens for SDF models.
data InputType
  = StdIn
  | Predefined
  deriving (Eq)

-- | Specifies how many times the input data should be processed.
data Runs
  = Limited Int
  | Perpetual

-- | Specifies the scheduling strategy to use.
data StrategyType
  = StrategyGreedy
  | StrategyHuLevel

-- | Represents the complete set of command-line arguments.
data Arguments = Arguments
  { -- Files
    input :: Input,
    output :: Output,
    -- Formats
    outputFormat :: OutputFormat,
    -- Target
    target :: Target,
    -- Input Format (whether to get SDF Input from scanf or predetermined file)
    iType :: InputType,
    runs :: Runs,
    -- Path to the package DB containing ForSyDe Shallow
    forSyDePath :: Maybe FilePath,
    -- Scheduling strategy
    scheduleStrategy :: StrategyType,
    numCores :: Int,
    benchmark :: Bool
  }

-- Handle file input, always need to define a file
inputFile :: Parser Input
inputFile =
  InputFile
    <$> strArgument
      ( metavar "INPUT"
          <> help "Input filename"
      )

outputFileTop :: Parser Output
outputFileTop =
  outputFile
    <|> outputFileStdOut

-- Function to create a filepath with file extension
fileName :: ReadM (Maybe FilePath, HasExtension)
fileName = str >>= returnFile
  where
    returnFile s =
      let hasExtension = if null (takeExtension s) then NoFileExtension else WithFileExtension
       in pure (Just s, hasExtension)

-- Output to stdout optionally, otherwise to file by default
outputFile :: Parser Output
outputFile =
  option
    (OutputFile <$> fileName)
    ( short 'o'
        <> long "output"
        <> metavar "OUTPUT"
        <> value (OutputFile (Nothing, NoFileExtension))
        <> help "Output filename/project name"
    )

outputFileStdOut :: Parser Output
outputFileStdOut =
  flag'
    StdOut
    ( long "stdout"
        <> help "Print output to stdout"
    )

-- Top-level. All of these 4 flags are optional, but one of them
-- need to be active. How does that work? inputFormatCore has a
-- default value for InputForSyde if no flag is provided
inputFormatTop :: Parser InputFormat
inputFormatTop =
  inputFormatCore
    <|> inputFormatForSyDeIR
    <|> inputFormatProceduralIR

inputFormatCore :: Parser InputFormat
inputFormatCore =
  flag
    InputForSyDe
    InputCore
    ( long "input-core"
        <> help "Input file in ForSyDe"
    )

inputFormatForSyDeIR :: Parser InputFormat
inputFormatForSyDeIR =
  flag'
    InputForSyDeIR
    ( long "input-forsyde-ir"
        <> help "Input file in ForSyDe-IR"
    )

inputFormatProceduralIR :: Parser InputFormat
inputFormatProceduralIR =
  flag'
    InputProceduralIR
    ( long "input-procedural-ir"
        <> help "Input file in Procedural-IR"
    )

-- Top-level. All of these flags are optional, but one of them
-- need to be active.
outputFormatTop :: Parser OutputFormat
outputFormatTop =
  outputFormatC
    <|> outputFormatCore
    <|> outputFormatForSyDeIR
    <|> outputFormatForSyDeIRJSON
    <|> outputFormatProceduralIR
    <|> outputFormatSchedule
    <|> outputFormatForSyDeIO

outputFormatC :: Parser OutputFormat
outputFormatC =
  flag
    OutputC
    OutputC
    ( long "output-c"
        <> help "Output file in C (default)"
    )

outputFormatCore :: Parser OutputFormat
outputFormatCore =
  flag'
    OutputCore
    ( long "output-core"
        <> help "Output file in Core"
    )

outputFormatForSyDeIR :: Parser OutputFormat
outputFormatForSyDeIR =
  flag'
    OutputForSyDeIR
    ( long "output-forsyde-ir"
        <> help "Output file in ForSyDe-IR"
    )

outputFormatForSyDeIRJSON :: Parser OutputFormat
outputFormatForSyDeIRJSON =
  flag'
    OutputForSyDeIRJSON
    ( long "output-forsyde-ir-json"
        <> help "Output file in ForSyDe-IR-JSON"
    )

outputFormatProceduralIR :: Parser OutputFormat
outputFormatProceduralIR =
  flag'
    OutputProceduralIR
    ( long "output-procedural-ir"
        <> help "Output file in Procedural-IR"
    )

outputFormatSchedule :: Parser OutputFormat
outputFormatSchedule =
  flag'
    OutputSchedule
    ( long "output-schedule"
        <> help "Output the SDF schedule to file instead of code"
    )

outputFormatForSyDeIO :: Parser OutputFormat
outputFormatForSyDeIO =
  flag'
    OutputForSyDeIO
    ( long "output-forsyde-io"
        <> help "Output file in ForSyDeIO .fiodl"
    )

targetName :: ReadM Target
targetName = str >>= returnTarget
  where
    returnTarget s = case s of
      "PC" -> pure (PC)
      "PICO2" -> pure (PICO2)
      t -> error ("Unsupported target: " ++ t)

-- Parse target platform. Uses pattern matching to handle raw strings which
-- means it is used  like "--target={target}" as opposed to having --target-PC,
-- target-PICO2, etc
targetTop :: Parser Target
targetTop =
  option
    (targetName)
    ( short 't'
        <> long "target"
        <> metavar "TARGET"
        <> value PC
        <> help "Target platform for C code. (PC default, PC and PICO2 supported)"
    )

-- Parse InputType. Implementation is similar to `target` option
ioName :: ReadM InputType
ioName = str >>= returnIO
  where
    returnIO s = case s of
      "stdin" -> pure (StdIn)
      "predefined" -> pure (Predefined)
      t -> error ("Unsupported input source: " ++ t)

-- Parse target platform. Uses pattern matching to handle raw strings which
-- means it is used  like "--target={target}" as opposed to having --target-PC,
-- target-PICO2, etc
ioTop :: Parser InputType
ioTop =
  option
    (ioName)
    ( long "input-type"
        <> metavar "INPUTTYPE"
        <> value StdIn
        <> help "Source of input tokens for the SDF models in the C code. (stdin default, stdin and predefined supported)"
    )

runsParse :: ReadM Runs
runsParse = str >>= returnRuns
  where
    returnRuns s = case s of
      "inf" -> pure (Perpetual)
      x -> pure (Limited (read x))

runsTop :: Parser Runs
runsTop =
  option
    (runsParse)
    ( long "runs"
        <> metavar "RUNS"
        <> value (Limited 1)
        <> help "How many times to loop input data, when input mode is set to 'predefined'. 1 By default, pass an integer for a limited number or 'inf' to run the program perpetually"
    )

-- Path to the package DB containing ForSyDe Shallow
forSyDePathOption :: Parser (Maybe FilePath)
forSyDePathOption =
  option
    (str >>= \s -> pure $ Just s)
    ( long "forsyde-pkgpath"
        <> value Nothing
        <> help "The path to the ForSyDe Shallow package (unspecified by default)"
    )

-- Flag for scheduling strategy: defaults to greedy.
scheduleStrategyOption :: Parser StrategyType
scheduleStrategyOption =
  option
    (str >>= parseStrategy)
    ( long "schedule-strategy"
        <> long "strategy"
        <> metavar "STRATEGY"
        <> value StrategyGreedy
        <> help "Scheduling strategy to use: greedy (default), hu-level"
    )
  where
    parseStrategy s = case map toLower s of
      "greedy" -> pure StrategyGreedy
      "hu-level" -> pure StrategyHuLevel
      other -> readerError ("Unknown scheduling strategy '" ++ other ++ "'. Supported strategies: greedy, hu-level")

-- Optional flag for number of cores: default is 2 cores.
numCoresOption :: Parser Int
numCoresOption =
  option
    auto
    ( short 'c'
        <> long "cores"
        <> metavar "NUM_CORES"
        <> value 2
        <> showDefault
        <> help "Number of cores to use for multi-core scheduling"
    )

-- Optional flag to include BENCH_START() and BENCH_END() timing hooks in generated C.
benchmarkOption :: Parser Bool
benchmarkOption =
  switch
    ( long "benchmark"
        <> help "Include BENCH_START() and BENCH_END() timing hooks in generated C code (disabled by default)"
    )

-- Top level argument parsing function, takes 4 flags.
arguments :: Parser Arguments
arguments =
  Arguments
    <$> inputFile
    <*> outputFileTop
    <*> outputFormatTop
    <*> targetTop
    <*> ioTop
    <*> runsTop
    <*> forSyDePathOption
    <*> scheduleStrategyOption
    <*> numCoresOption
    <*> benchmarkOption
