module Transpile where

import Type.Top
import Type.Sexp
import Utils
import Data.List (intercalate, nub)
import Data.Maybe (fromMaybe)
import Data.Bifunctor (second)
import Data.Char (ord)
import Data.Function (fix)

transpile :: [Top PossibleTypes Int] -> String
transpile tops = unlines $ transpileTop <$> organizeIncludes tops

transpileTop :: Top PossibleTypes Int -> String
transpileTop (FunTop funDef _) = transpileFunDef funDef
transpileTop (VarTop varDef _) = (uncurry transpileVarDef) (stripPointersFromMultiVar varDef) ++ ";"
transpileTop (IncludeTop strs) = unlines $ ("#include " ++) <$> strs

transpileVarDef :: Int -> VarDef PossibleTypes -> String
transpileVarDef numPtrs (VarDef names type_ values) = 
    let 
        names' :: [String]
        names' = (replicate numPtrs '*' ++) . mangleVarName <$> names
        type' :: String
        type' = transpileType type_ 
        values' :: [Maybe String]
        values' = transpileExpr <<$>> values
        pairs :: [(String, Maybe String)]
        pairs = zip names' values'
        mapPair (n, Just v) = n ++ " = " ++ v
        mapPair (n, Nothing) = n
    in
        type' ++ " " ++ (intercalate ", " $ mapPair <$> pairs)

transpileFunDef :: FunDef PossibleTypes -> String
transpileFunDef funDef@(FunDef name params returnType body) = 
    let 
        transpileParam (pName, pType) = transpileType pType ++ " " ++ mangleVarName pName
        paramsStr = intercalate ", " $ map transpileParam params
        sigStr = transpileType returnType ++ " " ++ mangleFunName (getFunDefType funDef) name ++ "(" ++ paramsStr ++ ") "
        bodyStr = unlines $ map (tabOver . transpileBody) body
    in 
        sigStr ++ "{\n" ++ bodyStr ++ "}"

transpileBody :: Body PossibleTypes -> String
transpileBody (FunBody _) = undefined
transpileBody (RetBody _) = undefined
transpileBody (VarBody varDef) = (uncurry transpileVarDef) (stripPointersFromMultiVar varDef) ++ ";"
transpileBody (IfBody _) = undefined
transpileBody (ForBody _) = undefined
transpileBody (CallBody _) = undefined

stripPointersFromMultiVar :: VarDef PossibleTypes -> (Int, VarDef PossibleTypes)
stripPointersFromMultiVar varDef@(VarDef names type_ values) = 
    if length names == 1
    then (0, varDef)
    else
        let
            countPtrs :: (Int, Sexp) -> (Int, Sexp)
            countPtrs (n, List [Atom "*", t]) = countPtrs (n + 1, t)
            countPtrs (n, t) = (n, t)
            numPtrs :: Int
            typeWOPtrs :: Sexp
            (numPtrs, typeWOPtrs) = countPtrs (0, type_)
        in
            (numPtrs, VarDef names typeWOPtrs values)

transpileType :: Sexp -> String
transpileType (Atom "i32") = "int"
transpileType (Atom "f32") = "float"
transpileType (Atom t) = t
transpileType (List [Atom "*", inner]) = transpileType inner ++ "*"
transpileType (List [Atom "->", inner]) = undefined

-- mangleType :: Sexp -> String
-- mangleType = undefined

----------- Claude (untested)
-----------
-----------
mangleType :: Sexp -> String
mangleType (Atom name) = mangleNode name []
mangleType (List (Atom name : args)) = mangleNode name args
-- Head isn't an atom (or the list is empty): use the reserved empty name "0",
-- then the arity and every element, so it still parses unambiguously.
mangleType (List xs) = "0" ++ show (length xs) ++ "_" ++ concatMap mangleType xs

-- <len(name')> name' <arity> "_" <mangled args...>
mangleNode :: String -> [Sexp] -> String
mangleNode name args =
    let name' = mangleVarName name
    in  show (length name') ++ name' ++ show (length args) ++ "_" ++ concatMap mangleType args
-----------
-----------
----------- Claude (untested)

transpileExpr :: Expr PossibleTypes -> String
transpileExpr (CallExpr _ atoms) = undefined
transpileExpr (LitExpr lit) = transpileLit lit
transpileExpr (VarExpr type_ name) = undefined

transpileLit :: Lit PossibleTypes -> String
transpileLit (BoolLit _ b) = if b then "true" else "false"
transpileLit (IntLit _ i) = show i
transpileLit (StringLit _ s) = "\"" ++ s ++ "\""

mangleVarName :: String -> String
mangleVarName = ("gs___" ++ ) . mangleID

mangleFunName :: Sexp -> String -> String
mangleFunName _ "main" = "main"
mangleFunName funType name = "gs___" ++ mangleID name ++ "___" ++ mangleType funType

mangleID :: String -> String
mangleID = (>>= mangleChar)

mangleChar :: Char -> String
mangleChar c =
    if c == '_' then 
        "__"
    else if ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z') || ('0' <= c && c <= '9') || c == '_' then
        [c]
    else
        "_" ++ (show $ ord c)

-- data Lit a
--     = BoolLit a Bool
--     | IntLit a Int
--     | StringLit a String
--     deriving (Show, Eq, Functor)

-- data Expr a
--     = CallExpr a [Expr a]
--     | LitExpr (Lit a)
--     | VarExpr a String
--     deriving (Show, Eq, Functor)

organizeIncludes :: [Top a b] -> [Top a b]
organizeIncludes tops = 
    let 
        includeStrings :: Top a b -> [String]
        includeStrings (IncludeTop strs) = strs
        includeStrings _ = []
        isInclude :: Top a b -> Bool
        isInclude (IncludeTop _) = True
        isInclude _ = False
        allIncludes :: [String]
        allIncludes = nub $ includeStrings =<< tops
    in
        IncludeTop allIncludes : filter (not . isInclude) tops

tabOver :: String -> String
tabOver = intercalate "\n" . map ('\t' :) . lines

{-

transpileTop :: Top -> String
transpileTop (FunTop name args returnType body) = transpileFun (name, args, returnType, body)
transpileTop (VarTop names type_ values) = transpileVar (names, type_, values) ++ ";"
transpileTop (IncludeTop includes) = unlines $ ("#include " ++) <$> includes

transpileLit :: Lit -> String
transpileLit (IntLit i) = show i
transpileLit (BoolLit True) = "true"
transpileLit (BoolLit False) = "false"
transpileLit (StringLit s) = "\"" ++ s ++ "\""

transpileCall :: [Expr] -> String
transpileCall (fun : args) = transpileExpr fun ++ "(" ++ (intercalate ", " $ transpileExpr <$> args) ++ ")"
transpileCall _ = nonEx "transpileCall"

transpileStat :: Stat -> String
transpileStat (VarStat names type_ values) = transpileVar (names, type_, values)
transpileStat (CallStat exprs) = transpileCall exprs

transpileExpr :: Expr -> String
transpileExpr (CallExpr sexps) = transpileCall sexps
transpileExpr (LitExpr l) = transpileLit l
transpileExpr (VarExpr v) = mangleString v

transpileVar :: ([String], Sexp, [Maybe Expr]) -> String
transpileVar ([name], type_, [Nothing]) = transpileType type_ ++ " " ++ mangleString name
transpileVar ([name], type_, [Just value]) = transpileType type_ ++ " " ++ mangleString name ++ " = " ++ transpileExpr value
transpileVar (names, type_, values) =
    let
        (strippedType, ptrs) = stripPointers $ transpileType type_
        zipped :: [(String, Maybe Expr)]
        zipped = zip names values
        mapRow :: (String, Maybe Expr) -> String
        mapRow (name, Nothing) = replicate ptrs '*' ++ mangleString name
        mapRow (name, Just expr) = replicate ptrs '*' ++ mangleString name ++ " = " ++ transpileExpr expr
    in
        strippedType ++ " " ++ (intercalate ", " (mapRow <$> zipped))

transpileFun :: (String, [(String, Sexp)], Sexp, [Body]) -> String
transpileFun (name, args, returnType, body) = transpileType returnType
    ++ " " 
    ++ mangleString name 
    ++ " ("
    ++ (intercalate ", " $ transpileArg <$> args)
    ++ ") { " 
    ++ transpileBodies body
    ++ " }"
        where
            transpileArg :: (String, Sexp) -> String
            transpileArg (argName, argType) = transpileType argType ++ " " ++ mangleString argName

transpileBodies :: [Body] -> String
transpileBodies bs = foldMap (++ "; ") $ transpileBody <$> bs

transpileFor :: ((Maybe Stat), (Maybe Expr), (Maybe Stat), [Body]) -> String
transpileFor (init, cond, update, body) = 
    let
        init' = fromMaybe "" (transpileStat <$> init)
        cond' = fromMaybe "" (transpileExpr <$> cond)
        update' = fromMaybe "" (transpileStat <$> update)
    in
        "for ("
            ++ init'
            ++ ";" 
            ++ cond' 
            ++ ";"
            ++ update'
            ++ ") { " 
            ++ transpileBodies body
            ++ "}" 

transpileIf :: ([(Expr, [Body])], (Maybe [Body])) -> String
transpileIf ((if_ : elseIfs), else_) =
    let 
        transpileIf :: (Expr, [Body]) -> String
        transpileIf (expr, body) = "if (" ++ transpileExpr expr ++ ") { " ++ transpileBodies body ++ " } "
        transpileElseIf :: (Expr, [Body]) -> String
        transpileElseIf (expr, body) = "else if (" ++ transpileExpr expr ++ ") { " ++ transpileBodies body ++ " } "
        transpileElse :: [Body] -> String
        transpileElse b = "else { " ++ transpileBodies b ++ " }"
    in
        transpileIf if_
            ++ (concat $ transpileElseIf <$> elseIfs) 
            ++ (fromMaybe "" $ transpileElse <$> else_)
transpileIf _ = nonEx "transpileIf"

transpileBody :: Body -> String
transpileBody (FunBody name args returnType body) = transpileFun (name, args, returnType, body)
transpileBody (RetBody Nothing) = "return"
transpileBody (RetBody (Just expr)) = "return " ++ transpileExpr expr
transpileBody (VarBody names type_ values) = transpileVar (names, type_, values)
transpileBody (IfBody conds else_) = transpileIf (conds, else_)
transpileBody (ForBody init cond update body) = transpileFor (init, cond, update, body)
transpileBody (CallBody exprs) = transpileCall exprs

transpileAll :: [Top] -> String
transpileAll tops = {- "#include <stdio.h>\n" ++ -} unlines $ transpileTop <$> tops

tabs :: Int -> String
tabs i = replicate i '\t'

stripPointers :: String -> (String, Int)
stripPointers = second length . break (== '*')

mangleFun :: String -> String
mangleFun s = "gsfun_" ++ mangleString s

mangleVar :: String -> String
mangleVar s = "gsvar_" ++ mangleString s





-}