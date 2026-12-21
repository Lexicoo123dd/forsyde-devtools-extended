module Compiler.ForSyDeIRToProceduralIR.SingleCore (translateSingleCoreProgram) where

import ArgumentsMain (InputType (..), Runs (..))
import Compiler.ForSyDeIR
import Compiler.ForSyDeIRToProceduralIR.Common
import Compiler.ProceduralIR
import Compiler.Scheduler.Common (Schedule (..), recordToFlatSchedule)
import Compiler.Types (cTypeName)
import Data.List (nub)

translateSingleCoreProgram :: Schedule -> TranslationContext -> IRSystem -> Program
translateSingleCoreProgram schedule initialContext (irSystem@(IRSystem (_inputList, _outputList) constructors _signalList functionList)) = do
  let scheduleList = recordToFlatSchedule schedule
      bufferList = schedBufferSizes schedule
      structGlobals = translateStructs irSystem
      context1 = foldl' translateIRConstructor initialContext constructors
      context2 = foldl' (translateBuffer schedule) context1 bufferList
      context3 = foldl' (translateIRFunctionToGlobals constructors) context2 functionList
      main = translateContextToMain context3 scheduleList

      uniqueTypes =
        nub
          [ normalizeType signalType
          | (_, IRSignal _ signalType _ _) <- lookupSignals context3,
            signalType /= TUnknown
          ]
        where
          normalizeType TBool = TInt
          normalizeType t = t

      bufferDefintions =
        map (\t -> GMacroCall "DEFINE_BUFFER" [TIdent (cTypeName t ++ "buf"), TData t]) uniqueTypes
      actorFunctions =
        nub $ map (\(rates, name, types) -> GMacroCall ("DEFINE_ACTOR_" ++ rates) ([TIdent name] ++ types)) (actorNames context3)
   in Prog (structGlobals ++ bufferDefintions ++ actorFunctions ++ reverse (initFunctions context3) ++ [main] ++ reverse (functions context3))

-- | Translates a component of the buffer size list provided by the SDF
-- scheduler into an io token statment, initialisation statement, and freeing
-- statement which are used to update the `TranslationContext`. Note that io
-- token statements are only created for buffers which relate to with system
-- inputs and outputs.
-- NOTE: HERE IS THE HARDOCDED INPUT/OUTPUT BUFFERS
translateBuffer :: Schedule -> TranslationContext -> (IRId, Int) -> TranslationContext
translateBuffer schedule initialContext (bufferId, bufferSize) =
  let kind = determineBufferKind schedule
      allocFunc = case kind of
        BufferNonBlocking -> "nonblocking"
        BufferBlocking -> "blocking"
      buffer_type = getSignalType initialContext bufferId
      buffer_name = (cTypeName buffer_type) ++ "buf_"

      initStmt = SVarDef (TPointer (TIdent (buffer_name ++ "buffer"))) (show bufferId) (ECall (buffer_name ++ allocFunc ++ "_new") [ELit (LInt bufferSize)])
      freeStmt = SExpr (ECall (buffer_name ++ "free") [EVar $ show bufferId])
   in if (elem bufferId (systemInputs initialContext))
        then case (inputType initialContext) of
          -- If stdin is used, then need to define input handling arrays
          StdIn ->
            let ioTokenStmt = SArrayDecl (TData buffer_type) ("input_" ++ show bufferId) [ELit (LInt bufferSize)]
             in initialContext {ioTokens = ioTokenStmt : ioTokens initialContext, initBuffers = initStmt : initBuffers initialContext, freeBuffers = freeStmt : freeBuffers initialContext}
          -- If input is predefined, then do not create "input_" arrays.
          -- But you still need to create the "s_" buffers for those signals
          Predefined ->
            initialContext {initBuffers = initStmt : initBuffers initialContext, freeBuffers = freeStmt : freeBuffers initialContext}
        else
          if (elem bufferId (systemOutputs initialContext))
            then
              let ioTokenStmt = SVarDecl (TData buffer_type) ("output_" ++ show bufferId)
               in initialContext {ioTokens = ioTokenStmt : ioTokens initialContext, initBuffers = initStmt : initBuffers initialContext, freeBuffers = freeStmt : freeBuffers initialContext}
            else
              initialContext {initBuffers = initStmt : initBuffers initialContext, freeBuffers = freeStmt : freeBuffers initialContext}

-- | Translates the `TranslationContext` and Schedule into a main function.
translateContextToMain :: TranslationContext -> [IRId] -> Global
translateContextToMain context scheduleList =
  let scheduledStmts = scheduleActors context scheduleList
      scheduledInputStmts = case ((inputType context), (runs context)) of
        (StdIn, _) -> []
        (Predefined, Perpetual) ->
          [SVarAssign "iteration_current" (EBinOp Plus (EVar "iteration_current") (ELit (LInt 1)))]
            ++ (foldl' resetIterationVariablesFromInputs [] (systemInputs context))
            ++ [ SIf (EBinOp Equal (EVar "iteration_current") (EVar "NUM_ITERATIONS")) (SScope [SVarAssign "iteration_current" (ELit (LInt 0))]) Nothing
               ]
        (Predefined, Limited _) ->
          [SVarAssign "iteration_current" (EBinOp Plus (EVar "iteration_current") (ELit (LInt 1)))]
            ++ (foldl' resetIterationVariablesFromInputs [] (systemInputs context))
            ++ [ SIf
                   (EBinOp Equal (EVar "iteration_current") (EVar "NUM_ITERATIONS"))
                   ( SScope
                       [ SVarAssign "iteration_current" (ELit (LInt 0)),
                         SVarAssign
                           "run_current"
                           (EBinOp Plus (EVar "run_current") (ELit (LInt 1)))
                       ]
                   )
                   Nothing
               ]
        where
          resetIterationVariablesFromInputs acc x = SVarAssign ("i_" ++ show x) (ELit (LInt (0))) : acc
      scheduledRunsStmts = case ((inputType context), (runs context)) of
        (StdIn, _) -> []
        (Predefined, Perpetual) -> []
        (Predefined, (Limited _)) -> [SIf (EBinOp Equal (EVar "run_current") (EVar "run_max")) (SScope [SBreak]) Nothing]
      whileStmt = SWhile (ELit (LInt 1)) (SScope (scheduledStmts ++ scheduledInputStmts ++ scheduledRunsStmts))
      mainInitInputStmts = case (inputType context) of
        StdIn -> [SExpr (ECall "init" []), SVarDef (TData TInt) "status" (ELit (LInt 1))]
        Predefined -> [SExpr (ECall "init" []), SVarDef (TData TInt) "iteration_current" (ELit (LInt (0)))]
      mainInitRunsStmts = case ((inputType context), (runs context)) of
        (StdIn, _) -> []
        (Predefined, Perpetual) -> []
        (Predefined, Limited x) -> [SVarDef (TData TInt) "run_current" (ELit (LInt (0))), SVarDef (TData TInt) "run_max" (ELit (LInt (x)))]
      mainInitIterStmts = case (inputType context) of
        StdIn -> []
        Predefined -> foldl' defineIterationVariablesFromInputs [] (systemInputs context)
        where
          defineIterationVariablesFromInputs acc x = SVarDef (TData TInt) ("i_" ++ show x) (ELit (LInt (0))) : acc
      mainInitStmts =
        mainInitInputStmts
          ++ mainInitIterStmts
          ++ mainInitRunsStmts
          ++ reverse (initBuffers context)
          ++ reverse (ioTokens context)
          ++ reverse (initDelay context)
      benchStartStmts = if benchmarkEnabled context then [SExpr (ECall "BENCH_START" [])] else []
      benchEndStmts = if benchmarkEnabled context then [SExpr (ECall "BENCH_END" [])] else []
      mainFreeStmts = reverse (freeBuffers context) ++ [SReturn (Just (ELit (LInt 0)))]
      mainBody = SScope (mainInitStmts ++ benchStartStmts ++ [whileStmt] ++ benchEndStmts ++ mainFreeStmts)
   in GFuncDef Nothing (TData TInt) "main" [] ([], []) mainBody

-- | Returns a list of statements corresponding to actor function calls based
-- on a provided Schedule. Note that actor function call statements include
-- the associated minimum runtime enviorment statements for interacting with
-- standard in and out.
scheduleActors :: TranslationContext -> [IRId] -> [Statement]
scheduleActors context scheduleList = foldl' foldSchedule [] scheduleList
  where
    foldSchedule :: [Statement] -> IRId -> [Statement]
    foldSchedule acc actorId =
      let actorStmts = case lookup actorId (actors context) of
            Just stmts -> stmts
            Nothing -> error ("schedule - actor not found: " ++ show actorId)
       in (acc ++ actorStmts)
