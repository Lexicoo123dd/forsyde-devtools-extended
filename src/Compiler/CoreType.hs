module Compiler.CoreType
  ( splitFunctionType,
    translateCoreTypeToIR,
    extractOutputTypes,
    collectExprTypes,
  )
where

import Compiler.Types
import Data.Generics (listify)
import Data.Maybe (mapMaybe)
import GHC.Core.Multiplicity (scaledThing)
import GHC.Core.Type
import GHC.Plugins
import qualified Distribution.TestSuite as AST

-- | A function type can contain multiple function arrows,
-- for example: Float -> Int -> Bool.
--
-- This function extracts all input types and the final output type.
-- It does this recursively: the first iteration extracts the first
-- input type (Float in the example), while resultType contains
-- the remaining function type (Int -> Bool).
--
-- The recursion continues until the remaining type is no longer
-- a function type. At that point, it is considered the final output type.
--
-- This follows the standard representation of curried functions
-- in lambda calculus.
splitFunctionType :: Type -> ([Type], Type)
splitFunctionType ty =
  case splitFunTy_maybe ty of
    Just (_, _, argType, resultType) ->
      let (inputTypes, outputType) = splitFunctionType resultType
       in (argType : inputTypes, outputType)
    Nothing ->
      ([], ty)

-- | Translates a GHC Core type into a corresponding IR data type.
--
-- The function supports primitive types (Int, Float, Bool)
-- and list types.
--
-- Primitive types are mapped directly to their corresponding
-- IR types. For list types, the function recursively translates
-- the element type.
--
-- If the type is unsupported or cannot be decomposed,
-- the function returns Nothing.
translateCoreTypeToIR :: Type -> Maybe DataType
translateCoreTypeToIR ty =
  case splitTyConApp_maybe ty of
    Just (tyCon, [])
      | tyCon == intTyCon -> Just TInt
      | tyCon == floatTyCon -> Just TFloat
      | tyCon == boolTyCon -> Just TBool
    Just (tyCon, [elementType])
      | tyCon == listTyCon ->
          translateCoreTypeToIR elementType
    Just (tyCon, _args)
      | isAlgTyCon tyCon ->
          case tyConDataCons tyCon of
            [dataCon] | not (null (dataConFieldLabels dataCon)) -> do
              let structName = getOccString tyCon
                  fieldNames = map (getOccString . flSelector) (dataConFieldLabels dataCon)
                  fieldTys = map scaledThing (dataConOrigArgTys dataCon)
              irFieldTypes <- mapM translateCoreTypeToIR fieldTys
              let structFields = zip irFieldTypes fieldNames

              Just (TStruct structName structFields)
            _ -> Nothing
    _ -> Nothing

-- | Extracts the output data types from a GHC Core type.
--
-- The function supports regular tuples, lists and primitive types.
--
-- For tuples, it recursively extracts the types of each tuple
-- element and combines them into a single list.
--
-- For lists, it recursively extracts the element type,
-- discarding the list structure.
--
-- Individual types are translated into their corresponding
-- IR data types using translateCoreTypeToIR.
--
-- Unboxed tuples and unsupported types are not supported
-- and result in Nothing.
extractOutputTypes :: Type -> Maybe [DataType]
extractOutputTypes ty =
  case splitTyConApp_maybe ty of
    Just (tyCon, typeArguments)
      | isUnboxedTupleTyCon tyCon ->
          Nothing
      | isTupleTyCon tyCon ->
          fmap concat (mapM extractOutputTypes typeArguments)
    Just (tyCon, [elementType])
      | tyCon == listTyCon ->
          extractOutputTypes elementType
    _ ->
      fmap (: []) (translateCoreTypeToIR ty)

-- | Helper for extracting DataTypes from GHC core AST.
-- Used specifically for the edge case where type does not
-- appear in signal nor in top-level signature.
collectExprTypes :: CoreExpr -> [DataType]
collectExprTypes expr =
  [ ty
  | v <- listify isId expr,
    let (args, res) = splitFunctionType (varType v),
    ty <- mapMaybe translateCoreTypeToIR (res : args)
  ]