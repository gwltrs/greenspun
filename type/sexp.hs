{-# LANGUAGE LambdaCase #-}

module Type.Sexp where

import Utils
import Data.Maybe (fromJust)

data Sexp = List [Sexp] | Atom String deriving (Eq, Ord)

type Type = Sexp

instance Show Sexp where
    show (Atom a) = a
    show (List l) = "(" <> (unwords (show <$> l)) <> ")"

fromAtom :: Sexp -> String
fromAtom (Atom s) = s
fromAtom _ = nonEx "fromAtom"

flatNotEmptyAtoms :: Sexp -> Maybe [String]
flatNotEmptyAtoms (Atom s) = Just [s]
flatNotEmptyAtoms (List []) = Nothing
flatNotEmptyAtoms (List l) = mapM (\case (List _) -> Nothing; (Atom s') -> Just s') l

isFun :: Sexp -> Bool
isFun (List (Atom "->" : _)) = True
isFun _ = False

arity :: Sexp -> Maybe Int
arity (List (Atom "->" : args)) = Just (length args - 1)
arity _ = Nothing

returnType :: Sexp -> Maybe Sexp
returnType (List (Atom "->" : args)) = if null args then Nothing else Just $ last args
returnType _ = Nothing

returnType' :: Sexp -> Sexp
returnType' = fromJust . returnType

funTypeAtIndex :: Int -> Sexp -> Sexp
funTypeAtIndex i (List (Atom "->" : args)) = args !! i
funTypeAtIndex _ _ = nonEx "argAtIndex: not a function"