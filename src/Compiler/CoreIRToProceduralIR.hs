{-# LANGUAGE DataKinds #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Compiler.CoreIRToProceduralIR
  ( FunctionContent (..),
    translateIRFunction,
    translateIRFunctionPartial,
  )
where

import Compiler.CoreIR (prettyCoreAlt)
import Compiler.CoreType (translateCoreTypeToIR)
import Compiler.ForSyDeIR
import Compiler.ProceduralIR
import Data.List (elemIndex, nub)
import Data.Maybe (listToMaybe, mapMaybe)
import GHC hiding (Type, targetId)
import GHC.Core
import GHC.Plugins hiding (Type, count)
import Utilities.Utilities (Stack, emptyStack, pop, push, stackToList)

-- | The `TranslationContext` is a data type which is used to pass around
-- context required to complete the translation of Core IR to Procedural IR.
data TranslationContext = TranslationContext
  { flags :: DynFlags, -- Stores `DynFlags` for safely obtaining strings
    inputIds :: [(String, DataType)], -- List of input signal names
    outputIds :: [(String, DataType)], -- List of output signal names
    functionInputs :: [IRId], -- List of function inputs ids
    functionVariables :: [(IRId, Expression)], -- Associated list of functionIds and expression
    scope :: Statement -- Scope of function definition
  }

-- | The `FunctionContent` data type is used to represent the individual
-- components that make up the contents of a function expression using Core IR.
data FunctionContent
  = FVar Var
  | FLit DataLiteral
  | FCons
  | FTuple
  | FEmptyList
  | FPlus
  | FMinus
  | FMultiply
  | FDiv
  | FCast DataType
  | FRound DataType DataType
  | FFieldAccess String
  | FRecordCon String [String]
  | FNegate
  | FEqual
  | FNotEqual
  | FLess
  | FLessEqual
  | FGreater
  | FGreaterEqual
  | FLogicalAnd
  | FLogicalOr
  | FLogicalNot
  deriving (Eq)

initialTranslationContext :: DynFlags -> TranslationContext
initialTranslationContext dflags =
  TranslationContext
    { flags = dflags,
      inputIds = [],
      outputIds = [],
      functionInputs = [],
      functionVariables = [],
      scope = SScope []
    }

-- | Translates an `IRFunction` into a Procedural IR function declaration and
-- optional definition.
translateIRFunction :: IRFunction -> DynFlags -> [IRConstructor] -> Maybe (Global, Maybe Global)
translateIRFunction function dflags constructors =
  let context = initialTranslationContext dflags
   in case function of
        IRFunction functionId Nothing typeDef ->
          case (findActorFromFunctionId functionId constructors) of
            [] -> Nothing
            actor : _ ->
              let (parameterList, _context1) = getParameterList context actor typeDef
                  (functionDeclarationGlobal) = getFunctionDeclaration parameterList functionId typeDef
               in Just (functionDeclarationGlobal, Nothing)
        IRFunction functionId (Just functionExpr) typeDef ->
          case (findActorFromFunctionId functionId constructors) of
            [] -> Nothing
            actor : _ ->
              let (parameterList, context1) = getParameterList context actor typeDef
                  functionDeclarationGlobal = getFunctionDeclaration parameterList functionId typeDef
                  (context2, _) = translateFunctionExpr context1 0 0 functionExpr
                  functionDefinitionGlobal = getFunctionDefinition context2 parameterList functionId typeDef
               in Just (functionDeclarationGlobal, Just functionDefinitionGlobal)

-- | Like translateIRFunction, but only for getting the functionContentList.
-- Only used by ForSyDeIO.hs.
translateIRFunctionPartial :: DynFlags -> IRConstructor -> CoreExpr -> [FunctionContent]
translateIRFunctionPartial dflags actor functionExpr =
  let context = initialTranslationContext dflags
      (_parameterList, context1) = getParameterList context actor ([], [])
      (_context2, functionList) = translateFunctionExpr context1 0 0 functionExpr
   in functionList

-- Helper function which returns the `IRActor`s associated with a provided
-- function id
findActorFromFunctionId :: IRId -> [IRConstructor] -> [IRConstructor]
findActorFromFunctionId targetFunctionId constructors =
  let checkIRConstructor :: IRConstructor -> Maybe IRConstructor
      checkIRConstructor actor@(IRActor _ _ functionId _)
        | functionId == targetFunctionId = Just actor
        | otherwise = Nothing
      checkIRConstructor _ = Nothing
   in mapMaybe checkIRConstructor constructors

-- Helper function which builds the parameter list for a `ProceduralIR` function
-- based on the input and output signals of provided actor. Updates the
-- `TranslationContext` with the input and output ids.
getParameterList :: TranslationContext -> IRConstructor -> ([DataType], [DataType]) -> ([(Type, String)], TranslationContext)
getParameterList context (IRActor _ _ _ (_inputSignals, _outputSignals)) (inputTypes, outputTypes) =
  let inputParameters = map (\(index, dType) -> (TPointer (TData dType), "input_" ++ show index)) (zip [1 :: Int ..] inputTypes)
      outputParameters = map (\(index, dType) -> (TPointer (TData dType), "output_" ++ show index)) (zip [1 :: Int ..] outputTypes)
      parametersList = inputParameters ++ outputParameters
      inputIdList = zip (map snd inputParameters) inputTypes
      outputIdList = zip (map snd outputParameters) outputTypes
      context1 = context {inputIds = inputIdList, outputIds = outputIdList}
   in (parametersList, context1)
-- (parametersList, context1)
getParameterList context (IRDelay _ _ _) _types = ([], context)

getFunctionDeclaration :: [(Type, String)] -> IRId -> ([DataType], [DataType]) -> Global
getFunctionDeclaration parameterList functionId typeDef =
  let functionDeclareGlobal = GFuncDeclare (Just Static) TVoid (show functionId) parameterList typeDef
   in functionDeclareGlobal

getFunctionDefinition :: TranslationContext -> [(Type, String)] -> IRId -> ([DataType], [DataType]) -> Global
getFunctionDefinition context parametersList functionId typeDef =
  let stmtScope = scope context
      functionDefinitionGlobal = GFuncDef (Just Static) TVoid (show functionId) parametersList typeDef stmtScope
   in functionDefinitionGlobal

-- | Translates the `CoreExpr` associated with an `IRFunction` into a Procedural
-- IR scope. The input id argument represents the current input being pattern
-- matched. The input index argument represents index of the input the pattern
-- matched binder represents.
translateFunctionExpr :: TranslationContext -> Int -> Int -> CoreExpr -> (TranslationContext, [FunctionContent])
translateFunctionExpr context inputId inputIndex expr = case expr of
  -- Explicitly ignore lambdas refering to type-level binders
  Lam b e | (isTyCoVar b || (isPredTy . varType) b) -> translateFunctionExpr context inputId inputIndex e
  -- Function with 4 inputs
  Lam b1 (Lam b2 (Lam b3 (Lam b4 e))) ->
    let context1 = context {functionInputs = [(IRVar b1), (IRVar b2), (IRVar b3), (IRVar b4)]}
     in translateFunctionExpr context1 inputId inputIndex e
  -- Function with 3 inputs
  Lam b1 (Lam b2 (Lam b3 e)) ->
    let context1 = context {functionInputs = [(IRVar b1), (IRVar b2), (IRVar b3)]}
     in translateFunctionExpr context1 inputId inputIndex e
  -- Function with 2 inputs
  Lam b1 (Lam b2 e) ->
    let context1 = context {functionInputs = [(IRVar b1), (IRVar b2)]}
     in translateFunctionExpr context1 inputId inputIndex e
  -- Function with 1 input
  Lam b e ->
    let context1 = context {functionInputs = [(IRVar b)]}
     in translateFunctionExpr context1 inputId inputIndex e
  Let (NonRec b rhs) e ->
    let context1 = case tryTranslateCoreExprToExpr context rhs of
          Just expr1 -> context {functionVariables = (IRVar b, expr1) : functionVariables context}
          Nothing -> context
     in translateFunctionExpr context1 inputId inputIndex e
  Let _ e -> translateFunctionExpr context inputId inputIndex e
  -- The Core IR `Case` data type is used in function expressions to pattern
  -- match on a functions inputs. Checks if the current binder being pattern
  -- matched is a function input and get its index.
  Case (Var i) _ _ty alts -> case elemIndex (IRVar i) (functionInputs context) of
    -- The index of an input in the function inputs list is used to id the input
    -- in Procedural IR.
    Just newInputId ->
      -- Pattern matching on a new function input pass new input id and reset
      -- index to zero
      let (context1, functionContentList) = translateAltList context alts (Just (Var i)) newInputId 0 []
       in (context1, functionContentList)
    Nothing ->
      -- Still pattern maching on previous function input continue passing
      -- current input id and increment input index
      let (context1, functionContentList) = translateAltList context alts (Just (Var i)) inputId (inputIndex + 1) []
       in (context1, functionContentList)
  Case scrExpr _ _ty alts ->
    translateAltList context alts (Just scrExpr) inputId inputIndex []
  -- Reached the main content of the function
  _ ->
    let functionContentList = translateOutputExprToFunctionContentList context expr []
        scopeStmt = translateFunctionContent context functionContentList
        context1 = context {scope = scopeStmt}
     in (context1, functionContentList)

-- | Attempts to translate a single non-list CoreExpr (such as a case scrutinee)
-- into a Procedural IR Expression.
tryTranslateCoreExprToExpr :: TranslationContext -> CoreExpr -> Maybe Expression
tryTranslateCoreExprToExpr context expr =
  let contentList = translateOutputExprToFunctionContentList context expr []
      isScalarContent = not (null contentList) && all (not . isCollectionOp) contentList
      isCollectionOp = \case
        FEmptyList -> True
        FCons -> True
        FTuple -> True
        _ -> False
   in if not isScalarContent
        then Nothing
        else
          let initialStack = push [] emptyStack
              finalStack = foldl' (functionContentToStack context) initialStack contentList
           in case pop finalStack of
                Just ([resultExpr], rest) | null (stackToList rest) -> Just resultExpr
                _ -> Nothing

translateCoreExprToExpr :: TranslationContext -> CoreExpr -> Expression
translateCoreExprToExpr context expr =
  case tryTranslateCoreExprToExpr context expr of
    Just resultExpr -> resultExpr
    Nothing -> error ("translateCoreExprToExpr - unsupported scrutinee: " ++ showPpr (flags context) expr)

-- | Helper function which identifies a binder as a function input and updates
-- the translation context with its associated Procedural IR expression
translateAltList :: TranslationContext -> [Alt CoreBndr] -> Maybe CoreExpr -> Int -> Int -> [FunctionContent] -> (TranslationContext, [FunctionContent])
translateAltList context alts cond inputId inputIndex functionContentList = case alts of
  [] -> (context, functionContentList)
  -- For all alternatives in alts, check if alt is a branching alternative...
  _
    | any isBranchAlt alts ->
        translateBranch context alts cond inputId inputIndex functionContentList
  -- ...otherwise fall through and deconstruct alt list
  (Alt (DataAlt dc) ids e) : altsTail -> case showPpr (flags context) dc of
    -- An empty list pattern match indicates the end of function input
    "[]" ->
      let (context1, functionContentList1) = translateFunctionExpr context inputId inputIndex e
       in translateAltList context1 altsTail cond inputId inputIndex functionContentList1
    -- A cons pattern match indicates a new function input, the following
    -- builds the associated variable expression for the input and updates the
    -- translation context
    ":" ->
      let variableId = IRVar (ids !! 0)
          variableExpression = (EArrayAccess (EVar ("input_" ++ show (inputId + 1))) (ELit (LInt inputIndex)))
          context1 = context {functionVariables = (variableId, variableExpression) : functionVariables context}
          (context2, functionContentList1) = translateFunctionExpr context1 inputId inputIndex e
       in translateAltList context2 altsTail cond inputId inputIndex functionContentList1
    -- Special case for integer
    -- Aliases the unboxed binder to the same expression as Int conditional
    "I#" ->
      let context1 = case (ids, cond) of
            (unboxedVar : _, Just scrExpr) ->
              case tryTranslateCoreExprToExpr context scrExpr of
                Just expr -> context {functionVariables = (IRVar unboxedVar, expr) : functionVariables context}
                Nothing -> context
            _ -> context
          (context2, functionContentList1) = translateFunctionExpr context1 inputId inputIndex e
       in translateAltList context2 altsTail cond inputId inputIndex functionContentList1
    _ -> error ("translateAltList - unsupported data alt: " ++ showPpr (flags context) dc)
  -- Skip DEFAULT pattern match, ignoring base case since not translating errors
  (Alt DEFAULT _ _) : altsTail -> translateAltList context altsTail cond inputId inputIndex functionContentList
  alt : _ -> error ("translateAltList - unsupported alt: " ++ prettyCoreAlt (flags context) alt)
  where
    -- Helper to check for alt representing branch
    isBranchAlt (Alt (LitAlt _) _ _) = True
    isBranchAlt (Alt (DataAlt dc) _ _) = showPpr (flags context) dc `elem` ["True", "False"]
    isBranchAlt _ = False

-- | Translates branching on an unboxed literal into an SIf statement
translateBranch :: TranslationContext -> [Alt CoreBndr] -> Maybe CoreExpr -> Int -> Int -> [FunctionContent] -> (TranslationContext, [FunctionContent])
translateBranch context alts cond inputId inputIndex functionContentList =
  let targetExpr = case cond of
        Just scrExpr -> translateCoreExprToExpr context scrExpr
        Nothing -> error "translateBranch - missing scrutinee expression for condition"

      ensureScope :: Statement -> Statement
      ensureScope s@(SScope _) = s
      ensureScope s = SScope [s]

      -- Check if Boolean branches
      maybeTrueExpr = listToMaybe [e | Alt (DataAlt dc) _ e <- alts, showPpr (flags context) dc == "True"]
      maybeFalseExpr = listToMaybe [e | Alt (DataAlt dc) _ e <- alts, showPpr (flags context) dc == "False"]

      -- Check if DEFAULT branch exists
      maybeDefaultExpr = case [e | Alt DEFAULT _ e <- alts] of
        (e : _) -> Just e
        [] -> Nothing

      -- Construct Boolean branches if provided
      maybeBooleanBranches =
        case (maybeTrueExpr, maybeFalseExpr, maybeDefaultExpr) of
          (Just trueExpr, Just falseExpr, _) -> Just (targetExpr, trueExpr, falseExpr)
          (Just trueExpr, Nothing, Just defaultExpr) -> Just (targetExpr, trueExpr, defaultExpr)
          (Nothing, Just falseExpr, Just defaultExpr) ->
            let negatedCond = EUnOp LogicalNot (EParen targetExpr)
             in Just (negatedCond, falseExpr, defaultExpr)
          _ -> Nothing

      -- Construct SIf with the else branch
      (topIfStmt, functionContentListTop) = case maybeBooleanBranches of
        Just (targetExpr1, thenExpr, elseExpr) ->
          let (contextThen, functionContentListThen) = translateFunctionExpr (context {scope = SScope []}) inputId inputIndex thenExpr
              (contextElse, functionContentListElse) = translateFunctionExpr (context {scope = SScope []}) inputId inputIndex elseExpr
              thenScope = ensureScope (scope contextThen)
              elseScope = Just (ensureScope (scope contextElse))
              mergedFunctionContent = mergeFunctionContent functionContentListThen functionContentListElse
           in (SIf targetExpr1 thenScope elseScope, mergedFunctionContent)
        _ ->
          -- Extract comparison condition and body from an alternative
          let extractBranch = \case
                -- Numeric/primitive literal branches (Int, Float, etc.)
                Alt (LitAlt lit) _ thenExpr ->
                  let valExpr = case coreLiteralToIR lit of
                        Just dl -> ELit dl
                        Nothing -> case lit of
                          LitNumber _ n -> ELit (LInt (fromIntegral n))
                          _ -> error $ "translateBranch - unsupported literal: " ++ showPpr (flags context) lit
                   in Just (EBinOp Equal targetExpr valExpr, thenExpr)
                _ -> Nothing

              -- Translate DEFAULT branch (if present) to serve as the innermost else scope
              (baseElseScope, functionContentListElse) = case maybeDefaultExpr of
                Just defExpr ->
                  let (contextDef, functionContentList2) = translateFunctionExpr (context {scope = SScope []}) inputId inputIndex defExpr
                   in (Just (ensureScope (scope contextDef)), functionContentList2)
                Nothing -> (Nothing, functionContentList)

              branchList = mapMaybe extractBranch alts

              -- Build an SIf node for each literal branch, nesting the remaining branches in the else scope
              buildIf (condExpr, thenExpr) (currentElse, currentFunctionList) =
                let (contextThen, functionContentListThen) = translateFunctionExpr (context {scope = SScope []}) inputId inputIndex thenExpr
                    thenScope = ensureScope (scope contextThen)
                    elseScope = currentElse
                    mergedFunctionList = mergeFunctionContent functionContentListThen currentFunctionList
                 in (Just (SIf condExpr thenScope elseScope), mergedFunctionList)
           in case foldr buildIf (baseElseScope, functionContentListElse) branchList of
                (Just ifStmt, functionList) -> (ifStmt, functionList)
                (Nothing, _) -> error "translatebranch - no valid branches found to translate"

      -- Attach/append if statement to existing statements
      existingStmts = case scope context of
        SScope stmts -> stmts
        other -> [other]
   in (context {scope = SScope (existingStmts ++ [topIfStmt])}, functionContentListTop)

-- | Translates the main `CoreExpr` of an `IRFunction` into a list of
-- `FunctionContent`. The returned `FunctionContent` list is in reverse polish
-- notation.
translateOutputExprToFunctionContentList :: TranslationContext -> CoreExpr -> [FunctionContent] -> [FunctionContent]
translateOutputExprToFunctionContentList context expr acc =
  case expr of
    App e a ->
      case collectArgs expr of
        (Var varId, args)
          | showPpr (flags context) varId == "fromIntegral",
            length args == 2 ->
              case args of
                [Type _sourceType, Type targetType] ->
                  case translateCoreTypeToIR targetType of
                    Just targetIRType -> FCast targetIRType : acc
                    Nothing -> acc
                _ -> acc
          | showPpr (flags context) varId == "truncate" ->
              case args of
                [Type _sourceType, _, Type targetType, _, _] ->
                  case translateCoreTypeToIR targetType of
                    Just targetIRType -> FCast targetIRType : acc
                    Nothing -> acc
                _ -> acc
          | showPpr (flags context) varId == "round" ->
              case args of
                [Type sourceType, _, Type targetType, _] ->
                  case ( translateCoreTypeToIR sourceType,
                         translateCoreTypeToIR targetType
                       ) of
                    (Just sourceIRType, Just targetIRType) ->
                      FRound sourceIRType targetIRType : acc
                    _ -> acc
                _ -> acc
        _ ->
          let acc1 = translateOutputExprToFunctionContentList context e acc
           in translateOutputExprToFunctionContentList context a acc1
    (Var varId) -> case (showPpr (flags context)) varId of
      ":" -> FCons : acc
      "(,)" -> FTuple : acc
      "(,,)" -> FTuple : acc
      "(,,,)" -> FTuple : acc
      "[]" -> FEmptyList : acc
      "True" -> FLit (LBool True) : acc
      "False" -> FLit (LBool False) : acc
      "+" -> FPlus : acc
      "+#" -> FPlus : acc
      "-" -> FMinus : acc
      "-#" -> FMinus : acc
      "*" -> FMultiply : acc
      "*#" -> FMultiply : acc
      "div" -> FDiv : acc
      "/" -> FDiv : acc
      "==" -> FEqual : acc
      "/=" -> FNotEqual : acc
      "<" -> FLess : acc
      "<=" -> FLessEqual : acc
      ">" -> FGreater : acc
      ">=" -> FGreaterEqual : acc
      "quotInt#" -> FDiv : acc
      "negate" -> FNegate : acc
      "&&" -> FLogicalAnd : acc
      "||" -> FLogicalOr : acc
      "not" -> FLogicalNot : acc
      "!" -> FLogicalNot : acc
      "negateInt#" -> FNegate : acc
      _
        | isId varId && isRecordSelector varId ->
          FFieldAccess (getOccString varId) : acc
        | isId varId, Just dc <- isDataConId_maybe varId, not (null (dataConFieldLabels dc)) ->
          let structName = getOccString (dataConTyCon dc)
              fieldNames = map (getOccString . flSelector) (dataConFieldLabels dc)
            in FRecordCon structName fieldNames : acc
        | otherwise -> 
          case lookup (IRVar varId) (functionVariables context) of
            Just _ -> FVar varId : acc
            Nothing -> acc
    Lit i -> case coreLiteralToIR i of
      Just irLit -> FLit irLit : acc
      Nothing -> acc
    _ -> acc

-- | Translates a `FunctionContent` list into a Procedural IR scope.
translateFunctionContent :: TranslationContext -> [FunctionContent] -> Statement
translateFunctionContent context contentList =
  let finalExprsStack = foldl' (functionContentToStack context) emptyStack contentList
      stmtList = foldl' stackToScope [] (zip (outputIds context) (stackToList finalExprsStack))
   in SScope stmtList
  where
    -- Helper function which translates an associated output signal id and a
    -- list of expressions into a list of statements. Each statement in the list
    -- represents an array assign of the output at an incrementing index equal
    -- to an expression.
    stackToScope :: [Statement] -> ((String, _type), [Expression]) -> [Statement]
    stackToScope acc ((outputSignal, _outputSignalType), exprList) =
      let outputStmts = map (\(idx, expr) -> SArrayAssign outputSignal (ELit (LInt idx)) Nothing expr) (zip [0 ..] exprList)
       in (acc ++ outputStmts)

-- Merges together two lists of FunctionContent, keeping the larger count of the two.
-- E.g. mergeFunctionContent [FPlus Fplus FDiv] [FPlus FDiv FDiv] -> [FPlus FPlus FDiv FDiv]
-- Used for merging branching content from cases/if-else statements, so that the larger possible count is used.
-- This is O(n^2). Should be possible to optimise, with more lines.
mergeFunctionContent :: [FunctionContent] -> [FunctionContent] -> [FunctionContent]
mergeFunctionContent xs ys =
  concatMap expand (nub (xs ++ ys))
  where
    expand content =
      replicate (max (count content xs) (count content ys)) content
    count content = length . filter (== content)

-- Helper function to handle the case when the `FunctionContent` represents
-- a `BinaryOperator`
binOpContentToStack :: BinaryOperator -> Stack [Expression] -> Stack [Expression]
binOpContentToStack binOp exprsStack =
  let (exprList, exprsStack1) = case (pop exprsStack) of
        Nothing -> error "translateFunctionContent - empty expression stack when popping"
        Just (elist, stack1) -> (elist, stack1)
      (expr1, expr2, exprTail) = case exprList of
        (e1 : e2 : eTail) -> (EParen e1, EParen e2, eTail)
        _ -> error ("translateFunctionContent - insufficient operands for " ++ show binOp)
      newExpr = EBinOp binOp expr1 expr2
      newExprList = newExpr : exprTail
      exprsStack2 = push newExprList exprsStack1
   in exprsStack2

-- Helper function which uses a stack to convert a `FunctionContent` into the
-- Procedural IR `Expression` it represents
functionContentToStack :: TranslationContext -> Stack [Expression] -> FunctionContent -> Stack [Expression]
functionContentToStack context exprsStack content = case content of
  FEmptyList ->
    let newExprList = []
        exprsStack1 = push newExprList exprsStack
     in exprsStack1
  (FLit lit) ->
    let (exprList, exprsStack1) = case (pop exprsStack) of
          Nothing -> error "translateFunctionContent - empty expression stack when popping"
          Just (elist, stack1) -> (elist, stack1)
        expr = ELit lit
        newExprList = expr : exprList
        exprsStack2 = push newExprList exprsStack1
     in exprsStack2
  (FVar varId) ->
    let (exprList, exprsStack1) = case (pop exprsStack) of
          Nothing -> error "translateFunctionContent - empty expression stack when popping"
          Just (elist, stack1) -> (elist, stack1)
        variableExpr = case lookup (IRVar varId) (functionVariables context) of
          Just expr -> expr
          Nothing -> error ("translateFunctionContent - variable not found: " ++ showPpr (flags context) varId)
        newExprList = variableExpr : exprList
        exprsStack2 = push newExprList exprsStack1
     in exprsStack2
  FPlus -> binOpContentToStack Plus exprsStack
  FMinus -> binOpContentToStack Minus exprsStack
  FMultiply -> binOpContentToStack Multiply exprsStack
  FDiv -> binOpContentToStack Divide exprsStack
  FEqual -> binOpContentToStack Equal exprsStack
  FNotEqual -> binOpContentToStack NotEqual exprsStack
  FLess -> binOpContentToStack Less exprsStack
  FLessEqual -> binOpContentToStack LessEqual exprsStack
  FGreater -> binOpContentToStack Greater exprsStack
  FGreaterEqual -> binOpContentToStack GreaterEqual exprsStack
  FNegate ->
    let (exprList, exprsStack1) = case (pop exprsStack) of
          Nothing -> error "translateFunctionContent - empty expression stack when popping"
          Just (elist, stack1) -> (elist, stack1)
        (expr1, exprTail) = case exprList of
          (e1 : eTail) -> (EParen e1, eTail)
          _ -> error "translateFunctionContent - insufficient operands for Negate"
        newExpr = EUnOp Negate expr1
        newExprList = newExpr : exprTail
        exprsStack2 = push newExprList exprsStack1
     in exprsStack2
  (FCast typeDef) ->
    let (exprList, exprsStack1) = case pop exprsStack of
          Nothing -> error "translateFunctionContent - empty expression stack when converting fromIntegral"
          Just (elist, stack1) -> (elist, stack1)
        (expr1, exprTail) = case exprList of
          (e1 : eTail) -> (EParen e1, eTail)
          _ -> error "translateFunctionContent - insufficient operands for fromIntegral"
        newExpr = ECast typeDef expr1
        newExprList = newExpr : exprTail
     in push newExprList exprsStack1
  (FRound sourceType targetType) ->
    let (exprList, exprsStack1) = case pop exprsStack of
          Nothing -> error "translateFunctionContent - empty expression stack when converting fromIntegral"
          Just (elist, stack1) -> (elist, stack1)
        (expr1, exprTail) = case exprList of
          (e1 : eTail) -> (EParen e1, eTail)
          _ -> error "translateFunctionContent - insufficient operands for fromIntegral"
        newExpr = ERound sourceType targetType expr1
        newExprList = newExpr : exprTail
     in push newExprList exprsStack1
  FCons -> exprsStack
  FTuple -> exprsStack
  FLogicalAnd -> binOpContentToStack LogicalAnd exprsStack
  FLogicalOr -> binOpContentToStack LogicalOr exprsStack
  FLogicalNot ->
    let (exprList, exprsStack1) = case (pop exprsStack) of
          Nothing -> error "translateFunctionContent - empty expression stack when popping"
          Just (elist, stack1) -> (elist, stack1)
        (expr1, exprTail) = case exprList of
          (e1 : eTail) -> (EParen e1, eTail)
          _ -> error "translateFunctionContent - insufficient operands for LogicalNot"
        newExpr = EUnOp LogicalNot expr1
        newExprList = newExpr : exprTail
        exprsStack2 = push newExprList exprsStack1
     in exprsStack2
  (FFieldAccess field) -> 
    let (exprList, exprsStack1) = case pop exprsStack of
          Nothing -> error "translateFunctionContent - empty expression stack when popping"
          Just (elist, stack1) -> (elist, stack1)
        (expr1, exprTail) = case exprList of
          (e1 : eTail) -> (e1, eTail)
          _ -> error ("translateFunctionContent - insufficient operands for field access: " ++ field)
        newExpr = EMemberAccess expr1 field
        newExprList = newExpr : exprTail
      in push newExprList exprsStack1
  (FRecordCon name fields) ->
    let (exprList, exprsStack1) = case pop exprsStack of
          Nothing -> error "translateFunctionContent - empty expression stack when popping"
          Just (elist, stack1) -> (elist, stack1)
        numFields = length fields
        (fieldExprs, exprTail) = splitAt numFields exprList
      in if length fieldExprs < numFields
        then error ("translateFunctionContent - insufficient operands for record constructor: " ++ name)
        else let newExpr = EStructLit name (zip fields fieldExprs)
          in push (newExpr : exprTail) exprsStack1