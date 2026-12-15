module Type.Env where

import Type.Sexp
import qualified Data.Map as M
import Data.Maybe (fromJust, fromMaybe)
import Type.Top
import Data.Bifunctor (first, second)
import Control.Monad (liftM2)
import Data.Containers.ListUtils (nubOrd)

type TopID = Maybe Int

data EnvEntry = VarEntry TopID Sexp | FunsEntry [(TopID, Sexp)] deriving Show

newtype Env = Env (M.Map String EnvEntry)

addToEnv :: String -> EnvEntry -> Env -> Either (String, EnvEntry, EnvEntry) Env
addToEnv name entry env@(Env map) = 
    case M.lookup name map of
        Nothing -> Right $ Env $ M.insert name entry map
        Just found' -> 
            case (entry, found') of
                (VarEntry lID lType, VarEntry rID rType) -> 
                    if fromMaybe False $ liftM2 (==) lID rID
                    then Right env
                    else Left (name, entry, found')
                (VarEntry lID lType, FunsEntry ((rID, rType) : _)) -> Left (name, entryFromType lID lType, entryFromType rID rType)
                (FunsEntry ((lID, lType) : _), VarEntry rID rType) -> Left (name, entryFromType lID lType, entryFromType rID rType)
                (FunsEntry lEntries, FunsEntry rEntries) ->
                    -- TODO: add check for obvious function conflicts
                    Right $ Env $ M.insert name (FunsEntry (nubOrd (lEntries ++ rEntries))) map

addManyToEnv :: [(String, EnvEntry)] -> Env -> Either (String, EnvEntry, EnvEntry) Env
addManyToEnv entries env = foldr folder (Right env) entries
    where
        folder :: (String, EnvEntry) -> Either (String, EnvEntry, EnvEntry) Env -> Either (String, EnvEntry, EnvEntry) Env
        folder _ (Left err) = Left err
        folder (name, entry) (Right env) = addToEnv name entry env

topToEntries :: Top () Int -> [(String, EnvEntry)]
topToEntries (FunTop fd@(FunDef funName _ _ _) funID) = [(funName, FunsEntry [(Just funID, getFunDefType fd)])]
topToEntries (VarTop (VarDef varNames varType _) varID) = 
    let 
        mapVarName :: String -> (String, EnvEntry)
        mapVarName vn = 
            if isFun varType
            then (vn, FunsEntry [(Just varID, varType)])
            else (vn, VarEntry (Just varID) varType)
    in
        map mapVarName varNames
topToEntries (IncludeTop _) = []

funDefEntriesForTheBody :: TopID -> FunDef () -> [(String, EnvEntry)]
funDefEntriesForTheBody topID funDef@(FunDef funName params returnType _) = 
    let
        funsEntry :: (String, EnvEntry)
        funsEntry = (funName, FunsEntry [(topID, getFunDefType funDef)])
        varEntries :: [(String, EnvEntry)]
        -- varEntries = (\(pName, pType) -> (pName, VarEntry topID pType)) <$> params
        varEntries = second (VarEntry topID) <$> params
    in
        funsEntry : varEntries

-- env' = addToEnv funName (FunsEntry [(topID, getFunDefType funDef)]) env 

entryFromType :: TopID -> Sexp -> EnvEntry
entryFromType topID f@(List (Atom "->" : _)) = FunsEntry [(topID, f)]
entryFromType topID s = VarEntry topID s

envFromTops :: [Top () Int] -> Either (String, EnvEntry, EnvEntry) Env
envFromTops tops = 
    let
        entries :: [(String, EnvEntry)]
        entries = topToEntries =<< tops 
        -- mapFirst :: (String, EnvEntry, EnvEntry) -> (String, Sexp, Sexp)
        -- mapFirst (s, e1, e2) = (s, firstEntryType e1, firstEntryType e2)
    in
        addManyToEnv entries standardLibraryEnv

-- emptyEnv :: Env
-- emptyEnv = Env M.empty

allEntryTypes :: EnvEntry -> [Sexp]
allEntryTypes (VarEntry _ var) = [var]
allEntryTypes (FunsEntry funs) = snd <$> funs

firstEntryType :: EnvEntry -> Sexp
firstEntryType = head . allEntryTypes

slRow :: [String] -> (TopID, Sexp)
slRow funTypes = (Nothing, List (Atom "->" : (Atom <$> funTypes)))

standardLibraryEnv :: Env
standardLibraryEnv = 
    let 
        map :: M.Map String EnvEntry
        map = M.fromList [
            
            ("+", FunsEntry [
                slRow ["i32", "i32", "i32"]
            ]),
            ("-", FunsEntry [
                slRow ["i32", "i32"],
                slRow ["i32", "i32", "i32"]
            ]),
            ("*", FunsEntry [
                slRow ["i32", "i32", "i32"]
            ]),
            ("/", FunsEntry [
                slRow ["i32", "i32", "i32"]
            ]),
            ("%", FunsEntry [
                slRow ["i32", "i32", "i32"]
            ]),
            ("++", FunsEntry [
                slRow ["i32", "void"]
            ]), 
            ("--", FunsEntry [
                slRow ["i32", "void"]
            ]), 

            ("==", FunsEntry [
                slRow ["bool", "bool", "bool"],
                slRow ["char", "char", "bool"],
                slRow ["i32", "i32", "bool"]
            ]),
            ("!=", FunsEntry [
                slRow ["bool", "bool", "bool"],
                slRow ["char", "char", "bool"],
                slRow ["i32", "i32", "bool"]
            ]), 
            (">", FunsEntry [
                slRow ["bool", "bool", "bool"],
                slRow ["char", "char", "bool"],
                slRow ["i32", "i32", "bool"]
            ]), 
            ("<", FunsEntry [
                slRow ["bool", "bool", "bool"],
                slRow ["char", "char", "bool"],
                slRow ["i32", "i32", "bool"]
            ]), 
            (">=", FunsEntry [
                slRow ["bool", "bool", "bool"],
                slRow ["char", "char", "bool"],
                slRow ["i32", "i32", "bool"]
            ]), 
            ("<=", FunsEntry [
                slRow ["bool", "bool", "bool"],
                slRow ["char", "char", "bool"],
                slRow ["i32", "i32", "bool"]
            ]), 

            ("!", FunsEntry [
                slRow ["bool", "bool"]
            ]), 
            ("&&", FunsEntry [
                slRow ["bool", "bool", "bool"]
            ]), 
            ("||", FunsEntry [
                slRow ["bool", "bool", "bool"]
            ]), 

            ("~", FunsEntry [
                slRow ["i32", "i32"]
            ]), 
            ("&", FunsEntry [
                slRow ["i32", "i32", "i32"]
            ]), 
            ("|", FunsEntry [
                slRow ["i32", "i32", "i32"]
            ]), 
            ("^", FunsEntry [
                slRow ["i32", "i32", "i32"]
            ]), 
            ("<<", FunsEntry [
                slRow ["i32", "i32", "i32"]
            ]), 
            (">>", FunsEntry [
                slRow ["i32", "i32", "i32"]
            ]), 

            ("?:", FunsEntry [
                slRow ["bool", "A", "A"]
            ]), 

            ("default", FunsEntry [
                slRow ["bool"],
                slRow ["i32"]
            ]),

            ("printf", FunsEntry [
                (Nothing, List [Atom "->" , List [Atom "*", Atom "char"], Atom "void"]),
                slRow ["i32", "void"]
            ])
            ]
    in
        Env map