module Compiler.ForSyDeIRToProceduralIR.MultiCore (translateMultiCoreProgram) where

import ArgumentsMain (Target (..))
import Compiler.ForSyDeIR
import Compiler.ForSyDeIRToProceduralIR.Common
import Compiler.ProceduralIR
import Compiler.Scheduler.Common (ActorInstance, Schedule (..))
import Compiler.Types (cTypeName, prettyDataType)
import Data.List (nub)

translateMultiCoreProgram :: Schedule -> TranslationContext -> Target -> [IRConstructor] -> [IRFunction] -> [IRId] -> [IRId] -> IRSystem -> Program
translateMultiCoreProgram schedule initialContext target constructors functionList inputList outputList irSystem =
  let schedMatrix = schedPerCore schedule
      bufferList = schedBufferSizes schedule
      numCores = length schedMatrix
      structGlobals = translateStructs irSystem
      -- Multi-core uses Predefined input mode with input.h
      context1 = foldl' translateIRConstructor initialContext constructors
      context2 = foldl' (translateIRFunctionToGlobals constructors) context1 functionList
      -- 1. Global buffer declarations: buffer_t *s_X;
      globalBufferDecls =
        map (\(bId, _) -> GVarDeclare (TPointer (TIdent ((cTypeName $ getSignalType context2 bId) ++ "buf_buffer"))) (show bId)) bufferList
      -- 2. Worker functions for each core
      workerFunctions =
        [ makeWorkerFunction context1 (schedMatrix !! c) c target inputList outputList
        | c <- [0 .. numCores - 1]
        ]
      -- 3. Multi-core main()
      uniqueTypes =
        nub
          [ normalizeType signalType
          | (_, IRSignal _ signalType _ _) <- lookupSignals context2,
            signalType /= TUnknown
          ]
        where
          normalizeType TBool = TInt
          normalizeType t = t

      bufferDefintions =
        map (\t -> GMacroCall "DEFINE_BUFFER" [TIdent (cTypeName t ++ "buf"), TData t]) uniqueTypes
      actorFunctions =
        nub $ map (\(rates, name, types) -> GMacroCall ("DEFINE_ACTOR_" ++ rates) ([TIdent name] ++ types)) (actorNames context2)

      mainFunc = makeMultiCoreMain context1 schedule bufferList target numCores
   in Prog (structGlobals ++ bufferDefintions ++ actorFunctions ++ globalBufferDecls ++ reverse (initFunctions context2) ++ workerFunctions ++ [mainFunc] ++ reverse (functions context2))

makeWorkerFunction :: TranslationContext -> [ActorInstance] -> Int -> Target -> [IRId] -> [IRId] -> Global
makeWorkerFunction context coreFirings coreIdx target inputList outputList =
  let coreActorIds = map fst coreFirings
      sigLookup = lookupSignals context
      coreInputs =
        nub
          [ sigId
          | sigId <- inputList,
            case lookup sigId sigLookup of
              Just (IRSignal _ _ _ (dstId, _)) -> elem dstId coreActorIds
              Nothing -> False
          ]
      coreOutputs =
        nub
          [ sigId
          | sigId <- outputList,
            case lookup sigId sigLookup of
              Just (IRSignal _ _ (srcId, _) _) -> elem srcId coreActorIds
              Nothing -> False
          ]
      inputVarDefs = map (\s -> SVarDef (TData TInt) ("i_" ++ show s) (ELit (LInt 0))) coreInputs
      outputVarDecls = map (\s -> SVarDecl (TData (getSignalType context s)) ("output_" ++ show s)) coreOutputs
      combine s Nothing = Just s
      combine s (Just acc) = Just (EBinOp Plus s acc)
      printBufferLen = foldr (\s acc -> combine (signalBufferLen s) acc) Nothing coreOutputs
      printBufferDecls = case printBufferLen of
          Nothing -> []
          Just len -> [
              SArrayDef (TData TChar) "print_buffer" [EBinOp Plus (EParen len) (ELit (LInt 2))] (EString ""),
              SVarDef (TData TInt) "print_offset" (ELit (LInt 0))
            ]
      resetInputStmts = map (\s -> SVarAssign ("i_" ++ show s) (ELit (LInt 0))) coreInputs
      firingStmts =
        concatMap
          ( \(actId, _) ->
              case lookup actId (actors context) of
                Just stmts -> stmts
                Nothing -> error ("makeWorkerFunction: actor not found: " ++ show actId)
          )
          coreFirings
      loopBody = SScope (resetInputStmts ++ firingStmts)
      iterLoop =
        SFor
          (SVarDef (TData TInt) "iteration_current" (ELit (LInt 0)))
          (EBinOp Less (EVar "iteration_current") (EVar "NUM_ITERATIONS"))
          (SExpr (EUnOp Increment (EVar "iteration_current")))
          loopBody
      returnStmt = case target of
        PC -> SReturn (Just (EVar "NULL"))
        PICO2 -> SReturn Nothing
      workerBody = SScope (inputVarDefs ++ outputVarDecls ++ printBufferDecls ++ [iterLoop, returnStmt])
      funcName = "run_core_" ++ show coreIdx
   in case target of
        PC -> GFuncDef Nothing (TPointer TVoid) funcName [(TPointer TVoid, "arg")] ([], []) workerBody
        PICO2 -> GFuncDef Nothing TVoid funcName [] ([], []) workerBody
  where
    signalBufferLen :: IRId -> Expression
    signalBufferLen sigId =
      case lookup sigId (lookupSignals context) of
        Just (IRSignal _ dataType _ _) ->
          EBinOp Multiply (EVar ("RATE_OUT_" ++ show sigId)) (ELit (LInt $ dataTypeLength dataType))
        Nothing -> error ("makeWorkerFunction: signal not found: " ++ show sigId)
    dataTypeLength :: DataType -> Int
    dataTypeLength TInt = 12 -- 32-bit signed integer
    dataTypeLength TFloat = 48 -- 39 digits, 1 decimal point, 6 decimal digits, 1 negative sign
    dataTypeLength TBool = 2
    dataTypeLength (TStruct _ fields) = sum (map (dataTypeLength . fst) fields)
    dataTypeLength dataType = error ("makeWorkerFunction: invalid signal dataType: " ++ prettyDataType dataType)


makeMultiCoreMain :: TranslationContext -> Schedule -> [(IRId, Int)] -> Target -> Int -> Global
makeMultiCoreMain context schedule bufferList target numCores =
  let initStmt = SExpr (ECall "init" [])
      allocBufferStmt (bId, bSize) =
        let kind = determineBufferKind schedule
            allocFn = case kind of
              BufferNonBlocking -> "nonblocking"
              BufferBlocking -> "blocking"
            buffer_type = getSignalType context bId
            buffer_name = (cTypeName buffer_type) ++ "buf_"
         in SAssign (EVar (show bId)) (ECall (buffer_name ++ allocFn ++ "_new") [ELit (LInt bSize)])
      allocStmts = map allocBufferStmt bufferList
      delayStmts = reverse $ initDelay context

      benchStartStmts = if benchmarkEnabled context then [SExpr (ECall "BENCH_START" [])] else []
      benchEndStmts = if benchmarkEnabled context then [SExpr (ECall "BENCH_END" [])] else []

      threadStmts = case target of
        PC ->
          let otherCores = [1 .. numCores - 1]
              threadDecl c = SVarDecl (TIdent "pthread_t") ("thread_" ++ show c)
              createThread c =
                SExpr
                  ( ECall
                      "pthread_create"
                      [ EReference (EVar ("thread_" ++ show c)),
                        EVar "NULL",
                        EVar ("run_core_" ++ show c),
                        EVar "NULL"
                      ]
                  )
              runCore0 = SExpr (ECall "run_core_0" [EVar "NULL"])
              joinThread c = SExpr (ECall "pthread_join" [EVar ("thread_" ++ show c), EVar "NULL"])
           in map threadDecl otherCores
                ++ benchStartStmts
                ++ map createThread otherCores
                ++ [runCore0]
                ++ map joinThread otherCores
                ++ benchEndStmts
        PICO2 ->
          let launchCore1 = SExpr (ECall "multicore_launch_core1" [EVar "run_core_1"])
              runCore0 = SExpr (ECall "run_core_0" [])
           in benchStartStmts ++ [launchCore1, runCore0] ++ benchEndStmts

      freeStmts = map (\(bId, _) -> SExpr (ECall ((cTypeName $ getSignalType context bId) ++ "buf_free") [EVar (show bId)])) bufferList
      retStmt = SReturn (Just (ELit (LInt 0)))

      mainBody = SScope ([initStmt] ++ allocStmts ++ delayStmts ++ threadStmts ++ freeStmts ++ [retStmt])
   in GFuncDef Nothing (TData TInt) "main" [] ([], []) mainBody
