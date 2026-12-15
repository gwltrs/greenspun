module Transpile where

import Type.Top
import Type.Sexp
import Utils
import Data.List (intercalate, nub)
import Data.Maybe (fromMaybe)
import Data.Bifunctor (second)
import Data.Char (ord)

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

transpileTypedTop :: Top PossibleTypes Int -> String
transpileTypedTop (FunTop funDef _) = undefined
transpileTypedTop (VarTop varDef _) = undefined
transpileTypedTop (IncludeTop strs) = undefined

-- transpileType :: Sexp -> String
-- transpileType (Atom "void") = "void"
-- transpileType (Atom "bool") = "bool"
-- transpileType (Atom "char") = "char"
-- transpileType (Atom "i32") = "int"
-- transpileType (Atom "f32") = "float"
-- transpileType (Atom t) = t
-- transpileType (List [Atom "*", inner]) = transpileType inner ++ "*"
-- transpileType (List [Atom "->", inner]) = 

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

mangleString :: String -> String
mangleString = (>>= mangleChar)

mangleChar :: Char -> String
mangleChar c =
    if c == '_' then 
        "__"
    else if ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z') || ('0' <= c && c <= '9') || c == '_' then
        [c]
    else
        "_" ++ (show $ ord c)

-}