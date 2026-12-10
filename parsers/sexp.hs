{-# LANGUAGE LambdaCase #-}

module Parsers.Sexp where

import Type.CompileResult
import Type.Top
import Type.Sexp
import Type.Env
import Data.Set hiding (drop, empty, null, filter, foldr)
import Utils
import Data.Functor
import Control.Applicative
import Distribution.Simple.Utils (safeLast, safeInit)
import Data.Maybe
import Data.Function ((&))
import Control.Monad (mfilter, join, foldM)
import Type.CompileResult
import Type.Top

-- envEntryFromTop :: Top () () -> [(String, EnvEntry)]
-- envEntryFromTop (FunTop (FunDef name params returnType body)) = 
--     let type_ = List ([Atom "Fun"] ++ (snd <$> params) ++ [returnType])
--     in [(name, envEntryFromSexp type_)]
-- envEntryFromTop (VarTop (VarDef names type_ _)) = (\n -> (n, envEntryFromSexp type_)) <$> names
-- envEntryFromTop (IncludeTop _) = []

-- envFromTops :: [Top () ()] -> Either (String, EnvEntry, EnvEntry) Env
-- envFromTops tops =
--     let 
--         entries :: [(String, EnvEntry)]
--         entries = envEntryFromTop =<< tops
--     in
--         foldM (\env (name, entry) -> addToEnv name entry env) emptyEnv entries

-- globalEnv :: [Sexp] -> Env
-- globalEnv ss = undefined
    -- funDecsList <- concat <$> mapM parseFunDec ss
    -- varDecsList <- concat <$> mapM parseVarDec ss
    -- let funDecsSet = fromList funDecsList
    -- let varDecsSet = fromList varDecsList
    -- let nameSet = fromList ((funName <$> toList funDecsSet) <> (varName <$> toList varDecsSet))
    -- if 
    --     length funDecsList == size funDecsSet &&
    --     length varDecsList == size varDecsSet &&
    --     length nameSet == length funDecsList + length varDecsList
    -- then
    --     Just $ Env { varDecs = varDecsSet, funDecs = funDecsSet }
    -- else
    --     Nothing

parseTop :: Sexp -> CompileResult (Top () ())
parseTop s = ((`FunTop` ()) <$> parseFun s)
    <|> ((`VarTop` ()) <$> parseVar s)
    <|> ((`IncludeTop` ()) <$> parseInclude s)

parseLit :: Sexp -> CompileResult (Lit ())
parseLit (Atom "true") = pure $ BoolLit () True
parseLit (Atom "false") = pure $ BoolLit () False
parseLit (Atom ('"' : rest)) = pure $ StringLit () $ init rest
parseLit (Atom numText) =
    case isNumLit numText of
        Just True -> pure $ IntLit () (read numText :: Int)
        Just False -> empty
        Nothing -> failCompile InvalidIntegerLiteralError
parseLit (List _) = CompileResult $ Right Nothing

isNumLit :: String -> Maybe Bool
isNumLit "-" = Just False
isNumLit ('-' : (h : t)) = isNumLit' h t
isNumLit (h : t) = isNumLit' h t

isNumLit' :: Char -> String -> Maybe Bool
isNumLit' h t = 
    if isNum h
    then (if all isNum t then Just True else Nothing)
    else Just False

parseCall :: Sexp -> CompileResult [Expr ()]
parseCall (Atom _) = empty
parseCall (List []) = empty
parseCall (List exprs) = traverse parseExpr exprs

parseIdentifier :: Sexp -> CompileResult String
parseIdentifier (Atom a) = pure a
parseIdentifier _ = empty

parseExpr :: Sexp -> CompileResult (Expr ())
parseExpr s =
    (CallExpr () <$> parseCall s)
        <|> (LitExpr <$> parseLit s)
        <|> (VarExpr () <$> parseIdentifier s)

parseInclude :: Sexp -> CompileResult [String]
parseInclude (List (Atom "include" : includes)) =
    let
        mapInclude :: Sexp -> Maybe String
        mapInclude (List _) = Nothing
        mapInclude (Atom s) = Just s & mfilter (\s -> length s >= 3)
    in
        if null includes then failCompile IncludesEmptyError else
        case traverse mapInclude includes of
            Nothing -> failCompile IncludeInvalidError
            Just includes' -> pure includes'
parseInclude _ = empty

parseFun :: Sexp -> CompileResult (FunDef ())
parseFun (Atom _) = empty
parseFun (List ((Atom "fun") : (Atom name) : (List args) : rest))
    | odd $ length args = failCompile ParamSexpsArentEvenError
    | any (\case (List _) -> True; (Atom _) -> False) $ fsts args = failCompile ParamNameCantBeAListError
    | hasArrow && (length rest == 1) = failCompile DanglingArrowInFunError
    | otherwise = FunDef name argPairs returnType <$> statements
        where
            argPairs :: [(String, Sexp)]
            argPairs = (\l -> (fromAtom $ head l, l !! 1)) <$> chunk 2 args
            hasArrow :: Bool
            hasArrow = (rest !? 0) == Just (Atom "->")
            returnType :: Sexp
            returnType = if hasArrow then rest !! 1 else Atom "void"
            statementSexps :: [Sexp]
            statementSexps = if hasArrow then drop 2 rest else rest
            statements :: CompileResult [Body ()]
            statements = mapM parseBody statementSexps
parseFun (List (Atom "fun" : _)) = failCompile FoundFunButNoNameAtomAndParamsListError
parseFun _ = empty

parseRet :: Sexp -> CompileResult (Maybe (Expr ()))
parseRet (List [Atom "return", expr]) = Just <$> parseExpr expr
parseRet (List [Atom "return"]) = pure Nothing
parseRet _ = empty

parseVar :: Sexp -> CompileResult (VarDef ()) -- ([String], Sexp, [Maybe (Expr ())])
parseVar (Atom _) = empty
parseVar (List (Atom "var" : rest)) =
    let
        finalizeExprs :: Int -> [Maybe (Expr ())] -> CompileResult [Maybe (Expr ())]
        finalizeExprs namesLen valueExprs_ =
            let valLen = length valueExprs_ in
            if valLen == 0 then
                pure $ replicate namesLen (Just $ CallExpr () [VarExpr () "default"])
            else if valLen == namesLen then
                pure valueExprs_
            else if valLen == 1 then
                pure $ replicate namesLen (head valueExprs_)
            else
                failCompile InvalidNumberOfVarValuesError
    in do
        (names :: [String]) <- elseCompileError InvalidVarNamesError (flatNotEmptyAtoms $ head rest)
        (valueExprs :: [Maybe (Expr a)]) <- traverse (allowNil parseExpr) (drop 2 rest)
        (valueExprs2 :: [Maybe (Expr a)]) <- finalizeExprs (length names) valueExprs
        pure $ VarDef names (rest !! 1) valueExprs2
parseVar _ = empty

parseIf :: Sexp -> CompileResult (IfDef ()) -- ([(Expr (), [Body ()])], Maybe [Body ()])
parseIf (Atom _) = empty
parseIf (List [Atom "if"]) = failCompile EmptyIfStatementError
parseIf (List sexps@(Atom "if" : _)) =
    let
        keywords = Atom <$> ["if", "else-if", "else"]
        ifSplits = splitAndKeepDelim (`elem` keywords) sexps
    in do
        ifChunks <- traverse parseIfChunk (traceLabel "ifSplits" ifSplits)
        if not (validateIfChunks ifChunks) then
            failCompile IfStatementIncorrectKeywordSequenceError
        else
            let (conds, elses) = break isElseChunk ifChunks
            in pure $ IfDef (fromCondChunk <$> conds) (fromElseChunk <$> safeLast elses)
parseIf _ = empty

data IfChunk
    = If (Expr (), [Body ()])
    | ElseIf (Expr (), [Body ()])
    | Else [Body ()]
    deriving (Show, Eq)

isIfChunk :: IfChunk -> Bool
isIfChunk (If _) = True
isIfChunk _ = False

isElseIfChunk :: IfChunk -> Bool
isElseIfChunk (ElseIf _) = True
isElseIfChunk _ = False

isElseChunk :: IfChunk -> Bool
isElseChunk (Else _) = True
isElseChunk _ = False

fromCondChunk :: IfChunk -> (Expr (), [Body ()])
fromCondChunk (If t) = t
fromCondChunk (ElseIf t) = t
fromCondChunk _ = nonEx "fromCondChunk"

fromElseChunk :: IfChunk -> [Body ()]
fromElseChunk (Else b) = b
fromElseChunk _ = nonEx "fromElseChunk"

validateIfChunks :: [IfChunk] -> Bool
validateIfChunks ((If _) : cs) = initIsGood && lastIsGood
    where
        initIsGood = all isElseIfChunk (safeInit cs)
        lastIsGood = (not . isIfChunk <$> safeLast cs) /= Just False
validateIfChunks _ = False

parseIfChunk :: [Sexp] -> CompileResult IfChunk
parseIfChunk (Atom "if" : (s : ss)) = If <$> liftA2 (,) (parseExpr s) (traverse parseBody ss)
parseIfChunk (Atom "else-if" : (s : ss)) = ElseIf <$> liftA2 (,) (parseExpr s) (traverse parseBody ss)
parseIfChunk (Atom "else" : rest) = Else <$> traverse parseBody rest
parseIfChunk _ = nonEx "parseIfChunk"

allowNil :: (Sexp -> CompileResult a) -> (Sexp -> CompileResult (Maybe a))
allowNil parser sexp = if sexp == List [] then pure Nothing else Just <$> parser sexp
-- pure Nothing
-- allowNothing f s = Just <$> f s

parseFor :: Sexp -> CompileResult (Maybe (Stat ()), Maybe (Expr ()), Maybe (Stat ()), [Body ()])
parseFor (Atom _) = empty
parseFor (List (Atom "for" : rest)) =
    if length rest < 3 then failCompile ForLoopTooFewSexpsError else
    let
        init = (allowNil parseStat) (rest !! 0)
        cond = (allowNil parseExpr) (rest !! 1)
        update = (allowNil parseStat) (rest !! 2)
        body = traverse parseBody (drop 3 rest)
    in
        (,,,) <$> init <*> cond <*> update <*> body
parseFor _ = empty

parseBody :: Sexp -> CompileResult (Body ())
parseBody s =
    (FunBody <$> parseFun s)
    <|> (RetBody <$> parseRet s)
    <|> (VarBody <$> parseVar s)
    <|> (IfBody <$> parseIf s)
    <|> (uncurry4 ForBody <$> parseFor s)
    <|> (CallBody <$> parseCall s)

parseStat :: Sexp -> CompileResult (Stat ())
parseStat s =
    (VarStat <$> parseVar s)
    <|> (CallStat <$> parseCall s)