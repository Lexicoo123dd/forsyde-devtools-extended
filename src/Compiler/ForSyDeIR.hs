{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Defines the ForSyDe intermediate representation (IR), used to
-- represent systems as process constructors, signals and functions.
-- Also provides functionality for converting the IR into readable
-- text and JSON representations.
module Compiler.ForSyDeIR
  ( ActorType (..),
    IRConstructor (..),
    IRSignal (..),
    IRFunction (..),
    IRSystem (..),
    prettyIRSystem,
    prettyIRJSON,
    IRId (..),
    IRSpan,
    irIdToSpan,
    DataLiteral (..),
    DataType (..),
    coreLiteralToIR,
  )
where

import Compiler.CoreIR (prettyCoreExpr)
import Compiler.Types
import Data.Aeson
import Data.Aeson.Encode.Pretty
import Data.Function
import Data.List (intercalate)
import qualified Data.Sequence as Seq
import qualified Data.Text as Text
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Builder as TLB
import GHC (DynFlags)
import GHC.Builtin.Uniques (knownUniqueName)
import GHC.Core
import qualified GHC.Data.FastString as FS
import GHC.Plugins (LitNumType (LitNumInt), Literal (LitFloat, LitNumber), Var (varName), nameSrcSpan, nameStableString, occName, occNameString, varName, varUnique)
import GHC.Types.SrcLoc
import Text.Printf (printf)

-- ForSyDe IR data types

-- | Identifies actors and signals within the ForSyDe IR.
data IRId
  = IRVar Var
  | IRString String
  | Empty
  deriving (Ord)

-- | Converts a supported GHC Core literal into a ForSyDe IR data literal.
coreLiteralToIR :: Literal -> Maybe DataLiteral
coreLiteralToIR lit =
  case lit of
    LitNumber LitNumInt n ->
      Just (LInt (fromIntegral n))
    LitFloat f ->
      Just (LFloat (fromRational f))
    _ ->
      Nothing

instance Show IRId where
  show :: IRId -> String
  show (IRVar i) = varToString i
  show (IRString s) = s
  show Empty = ""

instance Eq IRId where
  (==) (IRVar a) (IRVar b) = varUnique a == varUnique b
  (==) (IRString a) (IRString b) = a == b
  -- NOTE: This implies Empty is not equal to empty
  (==) Empty _ = False
  (==) _ Empty = False
  (==) (IRString a) b = a == show b
  (==) a (IRString b) = show a == b

varToString :: Var -> String
varToString var =
  let stringName = occNameString $ occName $ varName var
      maybeUniqueName = knownUniqueName $ varUnique var
   in case maybeUniqueName of
        Just uniqueName -> stringName ++ nameStableString uniqueName
        Nothing -> stringName

prettyIRId :: IRId -> String
prettyIRId = show . show

type IRSpan = (String, Int, Int, Int, Int)

-- | Extracts the source location associated with an IR identifier, if available.
irIdToSpan :: IRId -> Maybe IRSpan
irIdToSpan v =
  irVarToVar v
    >>= varToRealSrcSpan
    >>= \l ->
      Just
        ( FS.unpackFS $ srcSpanFile l,
          srcSpanStartLine l,
          srcSpanStartCol l,
          srcSpanEndLine l,
          srcSpanEndCol l
        )
  where
    irVarToVar = \case
      IRVar i -> Just i
      _ -> Nothing
    varToRealSrcSpan i =
      case nameSrcSpan $ varName i of
        RealSrcSpan loc _ -> Just loc
        _ -> Nothing

prettyIRSpan :: IRSpan -> String
prettyIRSpan (file, startline, startcol, stopline, stopcol)
  | startline == stopline && startcol == stopcol =
      printf "IRSpan(\"%s\", %d:%d)" file startline startcol
  | startline == stopline =
      printf "IRSpan(\"%s\", %d:(%d-%d))" file startline startcol stopcol
  | startcol == stopcol =
      printf "IRSpan(\"%s\", (%d-%d):%d)" file startline stopline stopcol
  | otherwise =
      printf "IRSpan(\"%s\", (%d-%d):(%d-%d))" file startline stopline startcol stopcol

-- | Supported actor types, describing the number of inputs and outputs.
data ActorType
  = Actor11
  | Actor12
  | Actor13
  | Actor14
  | Actor21
  | Actor22
  | Actor23
  | Actor24
  | Actor31
  | Actor32
  | Actor33
  | Actor34
  | Actor41
  | Actor42
  | Actor43
  | Actor44
  deriving (Show)

-- | Process constructors representing either actors or delays.
data IRConstructor
  = -- IRDelay(delayId, tokens, (inputSignal, outputSignal))
    IRDelay IRId [DataLiteral] (IRId, IRId)
  | -- IRActor(actorId, actorType, functionId (inputSignals, outputSignals))
    IRActor IRId ActorType IRId ([IRId], [IRId])

-- | Represents a signal connecting two processes, including its
-- data type and production and consumption rates.
data IRSignal -- IRSignal(signalId (sourceId, sourceRate) (targetId, targetRate))
  = IRSignal IRId DataType (IRId, Int) (IRId, Int)
  deriving (Show)

-- | Represents a function associated with an actor, including its
-- implementation and input and output types.
data IRFunction -- IRFunction(functionId, maybe function)
  = IRFunction IRId (Maybe CoreExpr) ([DataType], [DataType])

-- | Represents a complete ForSyDe system, including its global
-- inputs and outputs, process constructors, signals and functions.
data IRSystem -- IRSystem((globalInputs, globalOutputs), constructors, signals, functions)
  = IRSystem ([IRId], [IRId]) [IRConstructor] [IRSignal] [IRFunction]

-- ForSyDe IR pretty printing functions

indent :: Int -> String -> String
indent numberSpaces = unlines . map (replicate numberSpaces ' ' ++) . lines

prettyIRSignal :: IRSignal -> String
prettyIRSignal (IRSignal signalId signalType (inputId, inputRate) (outputId, outputRate)) =
  printf
    "IRSignal(\"%s\", %s (\"%s\", %d), (\"%s\", %d), %s)"
    (show signalId)
    (show signalType)
    (show inputId)
    inputRate
    (show outputId)
    outputRate
    (maybe "" prettyIRSpan $ irIdToSpan signalId)

prettyIRConstructor :: IRConstructor -> String
prettyIRConstructor (IRDelay delayId tokens (input, output)) =
  printf
    "IRDelay(\"%s\", {%s}, %s, %s, %s)"
    (show delayId)
    (intercalate ", " (map show tokens))
    (prettyIRId input)
    (prettyIRId output)
    (maybe "" prettyIRSpan $ irIdToSpan delayId)
prettyIRConstructor (IRActor actorId actorType functionId (inputs, outputs)) =
  printf
    "IRActor(\"%s\", %s, \"%s\", {%s}, {%s}, %s)"
    (show actorId)
    (show actorType)
    (show functionId)
    (intercalate ", " (map prettyIRId inputs))
    (intercalate ", " (map prettyIRId outputs))
    (maybe "" prettyIRSpan $ irIdToSpan actorId)

prettyIRFunction :: DynFlags -> IRFunction -> String
prettyIRFunction dflags (IRFunction functionId function functionType) =
  printf
    "IRFunction(\"%s\", %s, %s, %s)"
    (show functionId)
    (maybe "" (prettyFunction dflags) function)
    (show functionType)
    (maybe "" prettyIRSpan $ irIdToSpan functionId)

prettyFunction :: DynFlags -> CoreExpr -> String
prettyFunction dflags function = printf "\n%s" (indent 2 (prettyCoreExpr dflags function))

-- | Converts a complete IR system into a readable string representation.
prettyIRSystem :: DynFlags -> IRSystem -> String
prettyIRSystem dflags (IRSystem (inputs, outputs) constructors signals functions) =
  printf
    "IRSystem(\n  {%s}, {%s},\n  {\n%s  },\n  {\n%s  },\n  {\n%s  }\n)\n"
    (intercalate ", " (map prettyIRId inputs))
    (intercalate ", " (map prettyIRId outputs))
    (indent 4 (intercalate ",\n" (map prettyIRConstructor constructors)))
    (indent 4 (intercalate ",\n" (map prettyIRSignal signals)))
    (indent 4 (intercalate ",\n" (map (prettyIRFunction dflags) functions)))

instance Show IRSystem where
  show (IRSystem (inputs, outputs) constructors signals _) =
    printf
      "IRSystem(\n  {%s}, {%s},\n  {\n%s  },\n  {\n%s  },\n  {}\n)\n"
      (intercalate ", " (map prettyIRId inputs))
      (intercalate ", " (map prettyIRId outputs))
      (indent 4 (intercalate ",\n" (map prettyIRConstructor constructors)))
      (indent 4 (intercalate ",\n" (map prettyIRSignal signals)))

-- ForSyDe IR to JSON functions

instance ToJSON ActorType where
  toJSON a = String $ Text.pack $ show a

instance ToJSON IRConstructor where
  toJSON (IRDelay name tokens (_, _)) =
    object
      [ "type" .= Text.pack "Delay",
        "name" .= Text.pack (show name),
        "tokens" .= Seq.fromList tokens
      ]
  toJSON (IRActor name ty func (_, _)) =
    object
      [ "type" .= Text.pack (show ty),
        "name" .= Text.pack (show name),
        "function" .= Text.pack (show func)
      ]

instance ToJSON IRSignal where
  toJSON (IRSignal name signalType (source, sourceRate) (target, targetRate)) =
    object
      [ "name" .= Text.pack (show name),
        "type" .= Text.pack (show signalType),
        "source"
          .= object
            [ "name" .= Text.pack (show source),
              "rate" .= sourceRate
            ],
        "target"
          .= object
            [ "name" .= Text.pack (show target),
              "rate" .= targetRate
            ]
      ]

instance ToJSON IRFunction where
  toJSON (IRFunction name _ (inputTypes, outputType)) =
    object
      [ "name" .= Text.pack (show name),
        "inputTypes" .= Text.pack (show inputTypes),
        "outputType" .= Text.pack (show outputType)
      ]

instance ToJSON IRSystem where
  toJSON (IRSystem (inputs, outputs) processes signals functions) =
    object
      [ "system"
          .= object
            [ "inputs" .= Seq.fromList (map Text.show inputs),
              "outputs" .= Seq.fromList (map Text.show outputs),
              "processes" .= Seq.fromList processes,
              "signals" .= Seq.fromList signals,
              "functions" .= Seq.fromList functions
            ]
      ]

-- | Converts a value with a ToJSON instance into a formatted JSON string.
prettyIRJSON :: (ToJSON a) => a -> String
prettyIRJSON v =
  TLB.singleton '\n'
    & mappend (encodePrettyToTextBuilder v)
    & TLB.toLazyText
    & TL.unpack
