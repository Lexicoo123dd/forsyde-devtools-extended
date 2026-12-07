-- | Procedural intermediate representation for a subset of C.
-- Provides data types for representing supported C types,
-- expressions, operators and other constructs that can later
-- be pretty-printed as C code.
--
-- Primitive data types and literal values are defined centrally in
-- "Compiler.Types". This module only defines the procedural/C-oriented
-- type constructors and IR nodes that build on those shared definitions.
module Compiler.ProceduralIR
  ( UnaryOperator (..),
    BinaryOperator (..),
    Type (..),
    Expression (..),
    Statement (..),
    Global (..),
    Program (..),
    StorageClass (..),
    TypeQualifier (..),
    prettyStorageClass,
    prettyTypeQualifier,
    prettyBinaryOperator,
    prettyUnaryOperator,
    prettyType,
    prettyExpression,
    prettyStatement,
    prettyGlobal,
    prettyProgram,
    prettyIRType,
  )
where

import Compiler.Types (DataLiteral (..), DataType (..), prettyDataType, roundingTarget)
import Data.List (intercalate)
import Text.Printf (printf)

-- | C storage classes supported by the procedural IR
data StorageClass
  = Auto
  | Register
  | Static
  | Extern
  | TypeDefinition
  deriving (Eq)

-- | C type qualifiers supported by the procedural IR
data TypeQualifier
  = Const
  | Restrict
  | Volatile
  deriving (Eq)

-- | Unary operators supported by the procedural IR
data UnaryOperator
  = Negate -- -rhs
  | LogicalNot -- !rhs
  | Increment -- ++rhs
  | Decrement -- --rhs
  deriving (Show, Eq)

-- | Binary and assignment operators supported by the procedural IR
data BinaryOperator
  = Plus -- lhs + rhs
  | Minus -- lhs - rhs
  | Multiply -- lhs * rhs
  | Divide -- lhs / rhs
  | Modulo -- lhs % rhs
  | PlusAssign -- lhs += rhs
  | MinusAssign -- lhs -= rhs
  | MultiplyAssign -- lhs *= rhs
  | DivideAssign -- lhs /= rhs
  | ModuloAssign -- lhs %= rhs
  | Equal -- lhs == rhs
  | NotEqual -- lhs != rhs
  | LogicalAnd -- lhs && rhs
  | LogicalOr -- lhs || rhs
  | Less -- lhs < rhs
  | LessEqual -- lhs <= rhs
  | Greater -- lhs > rhs
  | GreaterEqual -- lhs >= rhs
  deriving (Show, Eq)

-- | Procedural/C-level types. Primitive types are represented by 'TData'
-- and use the canonical 'DataType' definition from "Compiler.Types".
data Type
  = TVoid
  | TData DataType
  | TToken
  | TIdent String
  | TPointer Type -- int *pointer
  | TReference Type -- int &pointer
  | TFunctionPointer Type [Type] -- int (*pointer)(int, int)
  | TQualifiedType [TypeQualifier] Type
  deriving (Eq)

-- | C expressions supported by the procedural IR.
data Expression
  = EVar String
  | ELit DataLiteral
  | EString String
  | EChar Char
  | EBinOp BinaryOperator Expression Expression
  | EUnOp UnaryOperator Expression
  | ECall String [Expression] -- string(), simple function call
  | ECallExpr Expression [Expression] -- abc.foo(), enable more complex function call
  | EArrayAccess Expression Expression
  | EReference Expression -- &expr
  | EDereference Expression -- (*expr)
  | EMemberAccess Expression String -- expr.string
  | EPointerAccess Expression String -- expr->string
  | EParen Expression -- (expr)
  | ECast DataType Expression
  | ERound DataType DataType Expression -- Input type, what to round to, expression to be round
  | EStruct String [(String, Expression)]
  deriving (Show, Eq)

-- Statements
data Statement
  = SExpr Expression
  | SVarDecl Type String -- Token input; int i;
  | SVarDef Type String Expression
  | SAssign Expression Expression -- expr = expr;
  | SVarAssign String Expression
  | SArrayDecl Type String [Expression] -- int output[2];
  | SArrayDef Type String [Expression] Expression -- int output[2] = 3;
  | SArrayAssign String Expression (Maybe String) Expression
  | SScope [Statement]
  | SIf Expression Statement (Maybe Statement)
  | SWhile Expression Statement
  | SFor Statement Expression Statement Statement
  | SBreak
  | SReturn (Maybe Expression)
  | SGoto String
  | SLabel String
  deriving (Eq)

--
-- Globals
data Global
  = GFuncDeclare (Maybe StorageClass) Type String [(Type, String)] ([DataType], [DataType])
  | GFuncDef (Maybe StorageClass) Type String [(Type, String)] ([DataType], [DataType]) Statement
  | GVarDeclare Type String
  | GVarDef Type String Expression
  | GStruct String [(Type, String)]
  | GMacroCall String [Type]
  deriving (Eq)

data Program = Prog [Global]

-- Helper functions for string formatting
parens :: String -> String
parens s = "(" ++ s ++ ")"

braces :: String -> String
braces s = "{" ++ s ++ "}"

quotes :: String -> String
quotes s = "\"" ++ s ++ "\""

indent :: String -> String
indent = unlines . map ("  " ++) . lines

-- Pretty printing functions for ProceduralIR
prettyUnaryOperator :: UnaryOperator -> String
prettyUnaryOperator Negate = "-"
prettyUnaryOperator LogicalNot = "!"
prettyUnaryOperator Increment = "++"
prettyUnaryOperator Decrement = "--"

prettyBinaryOperator :: BinaryOperator -> String
prettyBinaryOperator Plus = "+"
prettyBinaryOperator Minus = "-"
prettyBinaryOperator Multiply = "*"
prettyBinaryOperator Divide = "/"
prettyBinaryOperator Modulo = "%"
prettyBinaryOperator PlusAssign = "+="
prettyBinaryOperator MinusAssign = "-="
prettyBinaryOperator MultiplyAssign = "*="
prettyBinaryOperator DivideAssign = "/="
prettyBinaryOperator ModuloAssign = "%="
prettyBinaryOperator Equal = "=="
prettyBinaryOperator NotEqual = "!="
prettyBinaryOperator LogicalAnd = "&&"
prettyBinaryOperator LogicalOr = "||"
prettyBinaryOperator Less = "<"
prettyBinaryOperator LessEqual = "<="
prettyBinaryOperator Greater = ">"
prettyBinaryOperator GreaterEqual = ">="

prettyType :: Type -> String
prettyType currentType = case currentType of
  TVoid -> "TVoid"
  TData dataType -> "TData(" ++ prettyDataType dataType ++ ")"
  TToken -> "TToken"
  TIdent tyId -> printf "TIdent(%s)" (quotes tyId)
  TPointer ty -> printf "TPointer(%s)" (prettyType ty)
  TReference ty -> printf "TReference(%s)" (prettyType ty)
  TFunctionPointer ty typeParameters ->
    printf
      "TFunctionPointer(%s, {%s})"
      (prettyType ty)
      (intercalate ", " (map prettyType typeParameters))
  TQualifiedType qualifiers ty ->
    printf
      "%s %s"
      (intercalate " " (map prettyTypeQualifier qualifiers))
      (prettyType ty)

prettyExpression :: Expression -> String
prettyExpression (ECast dataType expr) = parens (show dataType) ++ parens (show expr)
prettyExpression (ERound sourceType targetType expr) =
  parens (show targetType)
    ++ roundingTarget sourceType
    ++ parens (show expr)
prettyExpression (EVar x) = "EVar" ++ parens (quotes x)
prettyExpression (ELit lit) = "ELit" ++ parens (show lit)
prettyExpression (EString s) = "EString" ++ parens (show s)
prettyExpression (EChar c) = "EChar" ++ parens (show c)
prettyExpression (EBinOp bop expressionA expressionB) =
  "EBinOp"
    ++ parens
      ( prettyBinaryOperator bop
          ++ ", "
          ++ prettyExpression expressionA
          ++ ", "
          ++ prettyExpression expressionB
      )
prettyExpression (EUnOp uop expression) =
  "EUnOp"
    ++ parens
      ( prettyUnaryOperator uop
          ++ ", "
          ++ prettyExpression expression
      )
prettyExpression (ECall name arguments) =
  "ECall"
    ++ parens
      ( quotes name
          ++ ", "
          ++ braces (intercalate ", " (map prettyExpression arguments))
      )
prettyExpression (ECallExpr calleeExpression arguments) =
  "ECallExpr"
    ++ parens
      ( prettyExpression calleeExpression
          ++ ", "
          ++ braces (intercalate ", " (map prettyExpression arguments))
      )
prettyExpression (EArrayAccess arrayExpression indexExpression) =
  "EArrayAccess"
    ++ parens
      ( prettyExpression arrayExpression
          ++ ", "
          ++ prettyExpression indexExpression
      )
prettyExpression (EReference expression) =
  "EReference" ++ parens (prettyExpression expression)
prettyExpression (EDereference expression) =
  "EDereference" ++ parens (prettyExpression expression)
prettyExpression (EMemberAccess expression field) =
  "EMemberAccess"
    ++ parens
      ( prettyExpression expression
          ++ ", "
          ++ quotes field
      )
prettyExpression (EPointerAccess expression field) =
  "EPointerAccess"
    ++ parens
      ( prettyExpression expression
          ++ ", "
          ++ quotes field
      )
prettyExpression (EParen expression) =
  "EParen" ++ parens (prettyExpression expression)
prettyExpression (EStruct name fields) =
  "EStruct" ++ parens (quotes name ++ ", " ++ braces (intercalate ", " (map (\(field, expr) -> parens (quotes field ++ ", " ++ prettyExpression expr)) fields)))

prettyStatement :: Statement -> String
prettyStatement (SExpr expression) =
  "SExpr" ++ parens (prettyExpression expression)
prettyStatement (SVarDecl varType name) =
  "SVarDecl"
    ++ parens
      ( prettyType varType
          ++ ", "
          ++ quotes name
      )
prettyStatement (SVarDef varType name expression) =
  "SVarDef"
    ++ parens
      ( prettyType varType
          ++ ", "
          ++ quotes name
          ++ ", "
          ++ prettyExpression expression
      )
prettyStatement (SAssign lhsExpression rhsExpression) =
  "SAssign"
    ++ parens
      ( prettyExpression lhsExpression
          ++ ", "
          ++ prettyExpression rhsExpression
      )
prettyStatement (SVarAssign name expression) =
  "SVarAssign"
    ++ parens
      ( quotes name
          ++ ", "
          ++ prettyExpression expression
      )
prettyStatement (SArrayDecl arrayType name expressions) =
  "SArrayDecl"
    ++ parens
      ( prettyType arrayType
          ++ ", "
          ++ quotes name
          ++ ", "
          ++ braces (intercalate ", " (map prettyExpression expressions))
      )
prettyStatement (SArrayDef arrayType name lhsExpressions rhsExpression) =
  "SArrayDef"
    ++ parens
      ( prettyType arrayType
          ++ ", "
          ++ quotes name
          ++ ", "
          ++ braces (intercalate ", " (map prettyExpression lhsExpressions))
          ++ ", "
          ++ prettyExpression rhsExpression
      )
prettyStatement (SArrayAssign name index maybeLabel expression) =
  "SArrayAssign"
    ++ parens
      ( quotes name
          ++ ", "
          ++ prettyExpression index
          ++ ", "
          ++ maybe "" quotes maybeLabel
          ++ ", "
          ++ prettyExpression expression
      )
prettyStatement (SScope statements) =
  if null statements
    then "SScope({})"
    else
      "SScope({"
        ++ "\n"
        ++ indent (intercalate ",\n" (map prettyStatement statements))
        ++ "})"
prettyStatement (SIf expression statement maybeStatement) =
  "SIf"
    ++ parens
      ( prettyExpression expression
          ++ ", "
          ++ prettyStatement statement
          ++ ", "
          ++ maybe "" prettyStatement maybeStatement
      )
prettyStatement (SWhile expression statement) =
  "SWhile"
    ++ parens
      ( prettyExpression expression
          ++ ", "
          ++ prettyStatement statement
      )
prettyStatement (SFor initStatement condExpression updateStatement statement) =
  "SFor"
    ++ parens
      ( prettyStatement initStatement
          ++ ", "
          ++ prettyExpression condExpression
          ++ ", "
          ++ prettyStatement updateStatement
          ++ ", "
          ++ prettyStatement statement
      )
prettyStatement SBreak = "SBreak"
prettyStatement (SReturn maybeExpression) =
  "SReturn" ++ maybe "" (parens . prettyExpression) maybeExpression
prettyStatement (SGoto label) = "SGoto" ++ parens (quotes label)
prettyStatement (SLabel label) = "SLabel" ++ parens (quotes label)

prettyParam :: (Type, String) -> String
prettyParam (paramType, paramName) =
  parens (prettyType paramType ++ ", " ++ quotes paramName)

prettyTypeQualifier :: TypeQualifier -> String
prettyTypeQualifier qualifier = case qualifier of
  Const -> "const"
  Restrict -> "restrict"
  Volatile -> "volatile"

prettyStorageClass :: StorageClass -> String
prettyStorageClass storageClass = case storageClass of
  Auto -> "auto"
  Register -> "register"
  Static -> "static"
  Extern -> "extern"
  TypeDefinition -> "typedef"

-- | Pretty-print a canonical primitive type from "Compiler.Types".
prettyIRType :: DataType -> String
prettyIRType = prettyDataType

prettyGlobal :: Global -> String
prettyGlobal global = case global of
  GFuncDeclare (Just storageClass) returnType fundId parameters (inputTypes, outputTypes) ->
    printf
      "GFuncDeclare(%s, %s, %s, {%s}, (%s -> %s))"
      (prettyStorageClass storageClass)
      (prettyType returnType)
      (quotes fundId)
      (intercalate ", " (map prettyParam parameters))
      (intercalate ", " (map prettyIRType inputTypes))
      (intercalate ", " (map prettyIRType outputTypes))
  GFuncDeclare Nothing returnType funcId parameters (inputTypes, outputTypes) ->
    printf
      "GFuncDeclare(%s, %s, {%s}, (%s -> %s))"
      (prettyType returnType)
      (quotes funcId)
      (intercalate ", " (map prettyParam parameters))
      (intercalate ", " (map prettyIRType inputTypes))
      (intercalate ", " (map prettyIRType outputTypes))
  GFuncDef (Just storageClass) returnType funcId parameters (inputTypes, outputTypes) body ->
    printf
      "GFuncDef(%s, %s, %s, {%s}, ([%s] -> [%s]), %s)"
      (prettyStorageClass storageClass)
      (prettyType returnType)
      (quotes funcId)
      (intercalate ", " (map prettyParam parameters))
      (intercalate ", " (map prettyIRType inputTypes))
      (intercalate ", " (map prettyIRType outputTypes))
      (prettyStatement body)
  GFuncDef Nothing returnType funcId parameters (inputTypes, outputTypes) body ->
    printf
      "GFuncDef(%s, %s, {%s}, ([%s] -> [%s]), %s)"
      (prettyType returnType)
      (quotes funcId)
      (intercalate ", " (map prettyParam parameters))
      (intercalate ", " (map prettyIRType inputTypes))
      (intercalate ", " (map prettyIRType outputTypes))
      (prettyStatement body)
  GVarDeclare varType varId ->
    printf
      "GVarDeclare(%s, %s)"
      (prettyType varType)
      (quotes varId)
  GVarDef varType varId expression ->
    printf
      "GVarDef(%s, %s, %s)"
      (prettyType varType)
      (quotes varId)
      (prettyExpression expression)
  GStruct structId fields ->
    printf
      "GStruct(%s {%s})"
      (quotes structId)
      (intercalate ",\n" (map prettyParam fields))
  GMacroCall name arguments ->
    printf
      "GMacroCall(%s, {%s})"
      (quotes name)
      (intercalate ", " (map prettyType arguments))

prettyProgram :: Program -> String
prettyProgram (Prog globals) =
  intercalate "\n\n" (map prettyGlobal globals) <> "\n"
