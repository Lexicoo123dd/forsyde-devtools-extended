module Compiler.ForSyDeIRToProceduralIR.Common
  ( TranslationContext (..),
    BufferKind (..),
    determineBufferKind,
    translateActorType,
    translateIRFunctionToGlobals,
    translateIRConstructor,
    translateStructs,
    getSignalType,
  )
where

import ArgumentsMain (InputType (..), Runs, StrategyType (..))
import Compiler.CoreIRToProceduralIR (translateIRFunction)
import Compiler.ForSyDeIR
import Compiler.ProceduralIR
import Compiler.Scheduler.Common (Schedule (..))
import Compiler.Types (cFormatSpecifier, cTypeName, literalFormatSpecifier, translateLiteral)
import Data.List (nubBy) 
import GHC (DynFlags)

-- | The `TranslationContext` is a data type which is used to pass around
-- context required to complete the translation of ForSyDeIR to
-- ProceduralIR.
data TranslationContext = TranslationContext
  { flags :: DynFlags, -- Stores `DynFlags` for safely obtaining strings
    inputType :: InputType, -- Type of input handling for the program (stin or predefined)
    runs :: Runs, -- In case of predefined input, how many times to run the SDF model
    strategyType :: StrategyType,
    benchmarkEnabled :: Bool, -- Whether to emit BENCH_START and BENCH_END hooks or not
    lookupSignals :: [(IRId, IRSignal)],
    actors :: [(IRId, [Statement])], -- Associated list of actor ids and statements
    actorNames :: [(String, String, [Type])], -- Associated actor IDs and generated C function names
    signals :: [(IRId, Statement)], -- Associated list of signal ids and statement
    ioTokens :: [Statement], -- List of statements for input/output tokens
    initBuffers :: [Statement], -- List of statements for initialising signal buffers
    freeBuffers :: [Statement], -- List of statements for freeing signal buffers
    schedulerBufferList :: [(IRId, Int)], -- The buffer list that comes from the schedule
    systemInputs :: [IRId], -- List of system inputs
    systemOutputs :: [IRId], -- List of system outputs
    delayBuffers :: [(IRId, IRId)], -- Associated list of signal ids and buffer name for delay signals
    initDelay :: [Statement], -- List of statements for initialising delay tokens
    initFunctions :: [Global],
    functions :: [Global]
  }

-- | Buffer representation kind
data BufferKind = BufferNonBlocking | BufferBlocking
  deriving (Show, Eq)

-- | Determines whether a signal buffer should be blocking or non-blocking.
-- In single-core execution (<= 1 core), buffers are non-blocking.
-- In multi-core execution, buffers use thread-safe blocking SPSC queues.
determineBufferKind :: Schedule -> BufferKind
determineBufferKind schedule
  | length schedMatrix <= 1 = BufferNonBlocking
  | otherwise = BufferBlocking
  where
    schedMatrix = schedPerCore schedule

translateActorType :: ActorType -> String
translateActorType actorType = case actorType of
  Actor11 -> "actor11SDF"
  Actor12 -> "actor12SDF"
  Actor13 -> "actor13SDF"
  Actor14 -> "actor14SDF"
  Actor21 -> "actor21SDF"
  Actor22 -> "actor22SDF"
  Actor23 -> "actor23SDF"
  Actor24 -> "actor24SDF"
  Actor31 -> "actor31SDF"
  Actor32 -> "actor32SDF"
  Actor33 -> "actor33SDF"
  Actor34 -> "actor34SDF"
  Actor41 -> "actor41SDF"
  Actor42 -> "actor42SDF"
  Actor43 -> "actor43SDF"
  Actor44 -> "actor44SDF"

getSourceRate :: TranslationContext -> IRId -> Int
getSourceRate context signalId =
  let signal = lookup signalId (lookupSignals context)
   in case signal of
        Just (IRSignal _ _ (_, rate) _) -> rate
        Nothing -> error ("getSourceRate - signal not found: " ++ show signalId)

getTargetRate :: TranslationContext -> IRId -> Int
getTargetRate context signalId =
  let signal = lookup signalId (lookupSignals context)
   in case signal of
        Just (IRSignal _ _ _ (_, rate)) -> rate
        Nothing -> error ("getTargetRate - signal not found: " ++ show signalId)

getSignalType :: TranslationContext -> IRId -> DataType
getSignalType context signalId =
  case lookup signalId (lookupSignals context) of
    Just (IRSignal _ signalType _ _) -> signalType
    Nothing -> error ("getSignalType - signal not found: " ++ show signalId)

translateIRFunctionToGlobals :: [IRConstructor] -> TranslationContext -> IRFunction -> TranslationContext
translateIRFunctionToGlobals constructors currentContext function =
  let context1 = case (translateIRFunction function (flags currentContext) constructors) of
        Just (functionDeclaration, Just functionDefinition) -> currentContext {initFunctions = functionDeclaration : (initFunctions currentContext), functions = functionDefinition : (functions currentContext)}
        Just (functionDeclaration, Nothing) -> currentContext {initFunctions = functionDeclaration : (initFunctions currentContext)}
        Nothing -> currentContext
   in context1

-- | Translates an `IRConstructor` into a set of statements which are used to
-- update the `TranslationContext`.
translateIRConstructor :: TranslationContext -> IRConstructor -> TranslationContext
translateIRConstructor initialContext constructor = case constructor of
  IRDelay _ tokens (inputSignal, outputSignal) ->
    -- `IRDelay` results in a list of statements adding initial delay tokens
    -- into a signal buffer.
    let maybeBufferId = lookup outputSignal (delayBuffers initialContext)
     in case maybeBufferId of
          Just bufferId ->
            let foldDelayTokens :: [Statement] -> DataLiteral -> [Statement]
                buffer_type = getSignalType initialContext bufferId
                buffer_name = (cTypeName buffer_type) ++ "buf_"
                foldDelayTokens acc token =
                  let stmt =
                        if elem bufferId (systemOutputs initialContext)
                          then SExpr (ECall "printf" [EString (literalFormatSpecifier token ++ "\n"), ELit token])
                          else
                            SExpr
                              ( ECall
                                  (buffer_name ++ "write")
                                  [ EVar $ show bufferId,
                                    EVar (translateLiteral token)
                                  ]
                              )
                   in (stmt : acc)
                delayStmts = (foldl' foldDelayTokens [] tokens)
             in initialContext {initDelay = delayStmts ++ initDelay initialContext}
          Nothing -> error ("translateIRConstructor - delay buffer not found for signals: " ++ show inputSignal ++ ", " ++ show outputSignal)
  IRActor actorId actorType functionId (inputSignals, outputSignals) ->
    -- `IRActor` results in a statement calling an SDF actor function within
    -- source rates, target rates, and a function as arguments.
    let inputRates = map (getTargetRate initialContext) inputSignals
        outputRates = map (getSourceRate initialContext) outputSignals
        inputSignalsType = map (TData . getSignalType initialContext) inputSignals
        outputSignalsType = map (TData . getSignalType initialContext) outputSignals
        actorFunctionPrefix = generateCode inputSignals ++ "_" ++ generateCode outputSignals
        actorName = generateCode inputSignals ++ "_" ++ generateCode outputSignals ++ "_" ++ translateActorType actorType
        translatedInputSignals = map (translateSignalId initialContext) inputSignals
        translatedOutputSignals = map (translateSignalId initialContext) outputSignals
        actorCallStmt =
          SExpr
            ( ECall
                actorName
                ( (map (\rate -> ELit (LInt (fromIntegral rate))) inputRates)
                    ++ (map (\rate -> ELit (LInt (fromIntegral rate))) outputRates)
                    ++ (map (\bufferId -> EVar $ show bufferId) translatedInputSignals)
                    ++ (map (\bufferId -> EVar $ show bufferId) translatedOutputSignals)
                    ++ [EVar $ show functionId]
                )
            )
        inputStmts = foldl' foldActorSignals [] translatedInputSignals
        outputStmts = foldl' foldActorSignals [] translatedOutputSignals
        stmts = reverse inputStmts ++ [actorCallStmt] ++ reverse outputStmts
        actorRates =
          show (length inputSignals) ++ show (length outputSignals)
        context1 =
          initialContext
            { actors = (actorId, stmts) : actors initialContext,
              actorNames = (actorRates, actorFunctionPrefix, inputSignalsType ++ outputSignalsType) : actorNames initialContext
            }
     in context1
  where
    -- Helper function used to update a signal id into its respecitve signal
    -- buffer id. There is only a difference in the translation for signals
    -- which are source and targets of delays.
    translateSignalId :: TranslationContext -> IRId -> IRId
    translateSignalId context signalId =
      case lookup signalId (delayBuffers context) of
        Just bufferId -> bufferId
        Nothing -> signalId

    generateCode :: [IRId] -> String
    generateCode =
      concatMap (typeCode . getSignalType initialContext)

    typeCode :: DataType -> String
    typeCode TInt = "i"
    typeCode TFloat = "f"
    typeCode TBool = "b"
    typeCode TChar = "c"
    typeCode (TStruct name _) = "s" ++ name
    typeCode _ = error ("Should not come here?")

    foldActorSignals :: [Statement] -> IRId -> [Statement]
    foldActorSignals acc signalId =
      if (elem signalId (systemInputs initialContext))
        then case (inputType initialContext) of
          -- If input type is stdin, then do scanf->break->write
          StdIn ->
            let bufferSize = getTargetRate initialContext signalId
                -- If actor has inputs which are system inputs the following
                -- adds statements which relate to obtaining inputs from
                -- standard in.
                scanForStmt =
                  SFor
                    (SVarDef (TData TInt) "i" (ECall (buffer_name ++ "_contained") [EVar $ show signalId]))
                    (EBinOp Less (EVar "i") (ELit (LInt (bufferSize))))
                    (SExpr (EUnOp Increment (EVar "i")))
                    ( SScope
                        [ SVarAssign "status" (ECall "scanf" [EString spec, EReference expr])
                        | (expr, spec) <-
                          flattenFieldAccesses
                            (EArrayAccess (EVar ("input_" ++ show signalId)) (EVar "i"))
                            buffer_type
                        ]
                    )
                breakIfStmt = SIf (EBinOp Less (EVar "status") (ELit (LInt 1))) (SScope [SBreak]) Nothing
                writeForStmt =
                  SFor
                    (SVarDef (TData TInt) "i" (ECall (buffer_name ++ "_contained") [EVar $ show signalId]))
                    (EBinOp Less (EVar "i") (ELit (LInt (bufferSize))))
                    (SExpr (EUnOp Increment (EVar "i")))
                    (SScope [SExpr (ECall (buffer_name ++ "_write") [EVar $ show signalId, EArrayAccess (EVar ("input_" ++ show signalId)) (EVar "i")])])
             in (writeForStmt : breakIfStmt : scanForStmt : acc)
          -- If input type is predefined, then do write
          Predefined ->
            let bufferSize = getTargetRate initialContext signalId
                writeForStmt =
                  SFor
                    (SVarDef (TData TInt) "i" (ECall (buffer_name ++ "_contained") [EVar $ show signalId]))
                    (EBinOp Less (EVar "i") (ELit (LInt (bufferSize))))
                    (SExpr (EUnOp Increment (EVar "i")))
                    ( SScope
                        ( [ SExpr
                              ( ECall
                                  (buffer_name ++ "_write")
                                  [ EVar $ show signalId,
                                    EArrayAccess
                                      (EVar ("input_" ++ show signalId))
                                      ( EBinOp
                                          Plus
                                          ( EBinOp
                                              Multiply
                                              (EVar ("iteration_current"))
                                              (EVar ("RATE_IN_" ++ show signalId))
                                          )
                                          (EVar ("i_" ++ show signalId))
                                      )
                                  ]
                              )
                          ]
                            ++ [SVarAssign ("i_" ++ show signalId) (EBinOp Plus (EVar ("i_" ++ show signalId)) (ELit (LInt 1)))]
                        )
                    )
             in (writeForStmt : acc)
        else
          if (elem signalId (systemOutputs initialContext))
            then
              let bufferSize = getSourceRate initialContext signalId
                  strategy = strategyType initialContext
                  -- If actor has outputs which are system outputs the
                  -- following adds statements which relate to printing
                  -- outputs to standard out.
                  outputLeafFields = 
                    flattenFieldAccesses
                      (EVar ("output_" ++ show signalId))
                      buffer_type
                  printStmts = case strategy of
                    StrategyGreedy -> 
                      [SExpr (ECall "printf" [EString (spec ++ " "), expr])
                      | (expr, spec) <- outputLeafFields
                      ]
                    -- Gather multicore output to one string first to avoid overlapping output
                    StrategyHuLevel -> 
                      [SExpr (EBinOp PlusAssign (EVar "print_offset") (ECall "snprintf" [
                          EBinOp Plus (EVar "print_buffer") (EVar "print_offset"), 
                          EBinOp Minus (ECall "sizeof" [(EVar "print_buffer")]) (EVar "print_offset"), 
                          EString (spec ++ " "), expr])) | (expr, spec) <- outputLeafFields
                      ]
                  scopeStmt = 
                    SScope $ 
                      SExpr (ECall (buffer_name ++ "_read") [EVar $ show signalId, EReference (EVar ("output_" ++ show signalId))]) : printStmts
                  forStmt =
                    SFor
                      (SVarDef (TData TInt) "i" (ELit (LInt 0)))
                      (EBinOp Less (EVar "i") (ELit (LInt (bufferSize))))
                      (SExpr (EUnOp Increment (EVar "i")))
                      scopeStmt
                  newLineStmt = case strategy of
                    StrategyGreedy -> [SExpr (ECall "printf" [EString "\n"])]
                    StrategyHuLevel ->
                      [ SVarAssign "print_offset" (ELit (LInt 0)),
                        SArrayAssign "print_buffer" (ELit (LInt 0)) Nothing (EChar '\0'),
                        SExpr (ECall "printf" [EString "%s\n", EVar "print_buffer"])
                      ]
               in (newLineStmt ++ forStmt : acc)
            else
              acc
      where
        buffer_type = getSignalType initialContext signalId
        buffer_name = (cTypeName buffer_type) ++ "buf"

-- | Collects all unique `TStruct` types from signals and functions in an
-- `IRSystem` (ordered so nested field structs precede outer structs) and
-- converts them to Procedural IR `GStruct` globals.
translateStructs :: IRSystem -> [Global]  -- BLATANTLY AI, SHOULD DOUBLE CHECK
translateStructs (IRSystem _ _ irSignals irFunctions) =
  let signalTypes = [sigType | IRSignal _ sigType _ _ <- irSignals]
      funcTypes =
        [ ty
        | IRFunction _ _ (inTypes, outTypes) <- irFunctions,
          ty <- inTypes ++ outTypes
        ]

      -- Post-order traversal ensures nested structs are emitted before outer structs
      collectStructs :: DataType -> [(String, [(String, DataType)])]
      collectStructs (TStruct name fields) =
        concatMap (collectStructs . snd) fields ++ [(name, fields)]
      collectStructs _ = []

      uniqueStructs =
        nubBy
          (\(nameA, _) (nameB, _) -> nameA == nameB)
          (concatMap collectStructs (signalTypes ++ funcTypes))

      -- Note tuple order swap: TStruct has (fieldName, DataType), GStruct has (Type, fieldName)
      toGStruct :: (String, [(String, DataType)]) -> Global
      toGStruct (name, fields) =
        GStruct name [(TData fieldType, fieldName) | (fieldName, fieldType) <- fields]
   in map toGStruct uniqueStructs

-- | Flattens a DataType access expression into primitive leaf (memberExpr, formatSpec) pairs.
-- For primitives: [(baseExpr, "%d")]
-- For structs:    [(baseExpr.field1, "%d"), (baseExpr.nested.field2, "%f"), ...]
flattenFieldAccesses :: Expression -> DataType -> [(Expression, String)]
flattenFieldAccesses baseExpr dataType = 
  case dataType of
    (TStruct _ fields) -> concatMap (\(fieldName, fieldType) -> flattenFieldAccesses (EMemberAccess baseExpr fieldName) fieldType) fields
    primType -> [(baseExpr, cFormatSpecifier primType)]