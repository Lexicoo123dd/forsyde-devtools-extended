module Compiler.ProceduralIRToC where

import ArgumentsMain (InputType (Predefined, StdIn), Target (PC, PICO2))
import Compiler.ProceduralIR
import Compiler.Types (cTypeName, roundingTarget, translateLiteral)
import Data.List (intercalate, partition)
import Text.Printf (printf)

indent :: String -> String
indent = unlines . map ("    " ++) . lines

stripSemicolon :: String -> String
stripSemicolon str =
  if not (null str) && last str == ';'
    then init str
    else str

translateUnaryOperator :: UnaryOperator -> String
translateUnaryOperator Negate = "-"
translateUnaryOperator LogicalNot = "!"
translateUnaryOperator Increment = "++"
translateUnaryOperator Decrement = "--"

translateBinaryOperator :: BinaryOperator -> String
translateBinaryOperator Plus = "+"
translateBinaryOperator Minus = "-"
translateBinaryOperator Multiply = "*"
translateBinaryOperator Divide = "/"
translateBinaryOperator Modulo = "%"
translateBinaryOperator PlusAssign = "+="
translateBinaryOperator MinusAssign = "-="
translateBinaryOperator MultiplyAssign = "*="
translateBinaryOperator DivideAssign = "/="
translateBinaryOperator ModuloAssign = "%="
translateBinaryOperator Equal = "=="
translateBinaryOperator NotEqual = "!="
translateBinaryOperator LogicalAnd = "&&"
translateBinaryOperator LogicalOr = "||"
translateBinaryOperator Less = "<"
translateBinaryOperator LessEqual = "<="
translateBinaryOperator Greater = ">"
translateBinaryOperator GreaterEqual = ">="

translateType :: Type -> String
translateType currentType = case currentType of
  TVoid -> "void"
  TData d -> cTypeName d
  TToken -> "token"
  TIdent s -> s
  TPointer t -> translateType t ++ " *"
  TReference t -> translateType t ++ "&"
  TQualifiedType qualifers ty -> (intercalate " " (map prettyTypeQualifier qualifers)) ++ (translateType ty)
  TFunctionPointer returnType paramTypes ->
    translateType returnType
      ++ "(*)("
      ++ ( if null paramTypes
             then "void"
             else intercalate ", " (map translateType paramTypes)
         )
      ++ ")"

escapeCChar :: Char -> String
escapeCChar c = case c of
    '\0' -> "\\0"
    '\\' -> "\\\\"
    '\'' -> "\\'"
    '\n' -> "\\n"
    '\r' -> "\\r"
    '\t' -> "\\t"
    '\b' -> "\\b"
    '\f' -> "\\f"
    _    -> [c]

translateExpression :: Expression -> String
translateExpression (EVar x) = x
translateExpression (ELit lit) = translateLiteral lit
translateExpression (EString s) = show s
translateExpression (EChar c) = "'" ++ escapeCChar c ++ "'"
translateExpression (EBinOp bop exprA exprB) =
  translateExpression exprA ++ " " ++ translateBinaryOperator bop ++ " " ++ translateExpression exprB
translateExpression (EUnOp unop@Increment expr) =
  translateExpression expr ++ translateUnaryOperator unop
translateExpression (EUnOp unop@Decrement expr) =
  translateExpression expr ++ translateUnaryOperator unop
translateExpression (EUnOp unop expr) =
  translateUnaryOperator unop ++ translateExpression expr
translateExpression (ECall name arguments) =
  name ++ "(" ++ intercalate ", " (map translateExpression arguments) ++ ")"
translateExpression (ECallExpr calleeExpr arguments) =
  translateExpression calleeExpr ++ "(" ++ intercalate ", " (map translateExpression arguments) ++ ")"
translateExpression (EArrayAccess arrayExpr indexExpr) =
  translateExpression arrayExpr ++ "[" ++ translateExpression indexExpr ++ "]"
translateExpression (EReference expr) =
  "&" ++ translateExpression expr
translateExpression (EDereference expr) =
  "*" ++ translateExpression expr
translateExpression (EMemberAccess expr field) =
  translateExpression expr ++ "." ++ field
translateExpression (EPointerAccess expr field) =
  translateExpression expr ++ "->" ++ field
translateExpression (EParen expr) =
  "(" ++ translateExpression expr ++ ")"
translateExpression (ECast typeDef expr) =
  "(" ++ cTypeName typeDef ++ ")(" ++ translateExpression expr ++ ")"
translateExpression (ERound sourceType targetType expr) =
  "(" ++ cTypeName targetType ++ ")" ++ roundingTarget sourceType ++ "(" ++ translateExpression expr ++ ")"
translateExpression (EStructLit name fields) =
  "(" ++ name ++ "){" ++ intercalate ", " (map (\(fieldName, expr) -> "." ++ fieldName ++ " = " ++ translateExpression expr) fields) ++ "}"

translateStatement :: Statement -> String
translateStatement (SExpr expression) =
  translateExpression expression ++ ";"
translateStatement (SVarDecl varType@(TPointer _pointerType) name) =
  translateType varType ++ name ++ ";"
translateStatement (SVarDecl varType name) =
  translateType varType ++ " " ++ name ++ ";"
translateStatement (SVarDef varType@(TPointer _pointerType) name expression) =
  translateType varType ++ name ++ " = " ++ translateExpression expression ++ ";"
translateStatement (SVarDef varType name expression) =
  translateType varType ++ " " ++ name ++ " = " ++ translateExpression expression ++ ";"
translateStatement (SAssign lhsExpression rhsExpression) =
  translateExpression lhsExpression ++ " = " ++ translateExpression rhsExpression ++ ";"
translateStatement (SVarAssign name expression) =
  name ++ " = " ++ translateExpression expression ++ ";"
translateStatement (SArrayDecl arrayType name expressions) =
  translateType arrayType
    ++ " "
    ++ name
    ++ concatMap (\expr -> "[" ++ translateExpression expr ++ "]") expressions
    ++ ";"
translateStatement (SArrayDef arrayType name lhsExpressions rhsExpression) =
  translateType arrayType
    ++ " "
    ++ name
    ++ concatMap (\expr -> "[" ++ translateExpression expr ++ "]") lhsExpressions
    ++ " = " ++ translateExpression rhsExpression
    ++ ";"
translateStatement (SArrayAssign name index maybeLabel expression) =
  let theLabel = case maybeLabel of
        Nothing -> ""
        Just label -> "." ++ label
   in name ++ "[" ++ translateExpression index ++ "]" ++ theLabel ++ " = " ++ translateExpression expression ++ ";"
translateStatement (SScope statements) =
  "{\n" ++ indent (unlines (map translateStatement statements)) ++ "}"
translateStatement (SIf expression thenStmt maybeElseStmt) =
  let thenPart =
        "if ("
          ++ translateExpression expression
          ++ ") "
          ++ (translateStatement thenStmt)
   in case maybeElseStmt of
        Nothing -> thenPart
        Just elseStmt ->
          thenPart
            ++ " else "
            ++ (translateStatement elseStmt)
translateStatement (SWhile expression statement) =
  "while (" ++ translateExpression expression ++ ") " ++ translateStatement statement
translateStatement (SFor initStmt condExpr updateStmt bodyStmt) =
  "for ("
    ++ stripSemicolon (translateStatement initStmt)
    ++ "; "
    ++ translateExpression condExpr
    ++ "; "
    ++ stripSemicolon (translateStatement updateStmt)
    ++ ") "
    ++ translateStatement bodyStmt
translateStatement SBreak =
  "break;"
translateStatement (SReturn maybeExpression) =
  case maybeExpression of
    Nothing -> "return;"
    Just expr -> "return " ++ translateExpression expr ++ ";"
translateStatement (SGoto label) =
  "goto " ++ label ++ ";"
translateStatement (SLabel label) =
  label ++ ":"

translateParam :: (Type, String) -> String
translateParam (paramType@(TPointer _pointerType), paramName) =
  translateType paramType ++ paramName
translateParam (paramType, paramName) =
  translateType paramType ++ " " ++ paramName

-- TODO: Maybe need to do something here to translate to C
translateGlobal :: Global -> String
translateGlobal global = case global of
  GFuncDeclare (Just storageClass) returnType funcId parameters _ ->
    printf
      "%s %s %s(%s);"
      (prettyStorageClass storageClass)
      (translateType returnType)
      (funcId)
      (intercalate ", " (map translateParam parameters))
  GFuncDeclare Nothing returnType funcId parameters _ ->
    printf
      "%s %s(%s);"
      (translateType returnType)
      (funcId)
      (intercalate ", " (map translateParam parameters))
  GFuncDef (Just storageClass) returnType funcId parameters _ body ->
    printf
      "%s %s %s(%s) %s"
      (prettyStorageClass storageClass)
      (translateType returnType)
      (funcId)
      (intercalate ", " (map translateParam parameters))
      (translateStatement body)
  GFuncDef Nothing returnType funcId parameters _ body ->
    printf
      "%s %s(%s) %s"
      (translateType returnType)
      (funcId)
      (intercalate ", " (map translateParam parameters))
      (translateStatement body)
  GVarDeclare varType varId ->
    printf
      "%s %s;"
      (translateType varType)
      (varId)
  GVarDef varType varId expression ->
    printf
      "%s %s = %s;"
      (translateType varType)
      (varId)
      (translateExpression expression)
  GStruct structId fields ->
    printf
      "typedef struct %s {\n%s} %s;"
      structId
      (indent (unlines (map ((++ ";") . translateParam) fields)))
      structId
  GMacroCall name arguments ->
    printf
      "%s(%s)"
      (name)
      (intercalate "," (map translateType arguments))

translateProgram :: Program -> Target -> InputType -> Bool -> String
translateProgram (Prog globals) target io includes =
  let targetText = case target of
        PC -> "#define PLATFORM PC\n#include <pthread.h>\n"
        PICO2 -> "#define PLATFORM PICO2\n#include \"pico/multicore.h\"\n"
      includeInput = case io of
        StdIn -> ""
        Predefined -> "#include \"input.h\"\n"

      -- Used to identify GStruct
      isStruct (GStruct _ _) = True
      isStruct _ = False
      (structGlobals, otherGlobals) = partition isStruct globals
      -- Break out GStruct from globals list if exists
      structString =
        if null structGlobals
          then ""
          else intercalate "\n\n" (map translateGlobal structGlobals) ++ "\n"
  
      outputProgram =
        if includes
          then
            targetText
              ++ "#include \"include/common.h\"\n#include <stdio.h>\n#include <math.h>\n"
              ++ structString
              ++ includeInput
              ++ "\n"
              ++ intercalate "\n\n" (map translateGlobal otherGlobals)
          else
            intercalate "\n\n" (map translateGlobal globals)
   in (outputProgram ++ "\n")
