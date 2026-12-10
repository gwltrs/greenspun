module TypeCheck where
    
import Type.Top
import Type.Sexp
import Type.Env
import Parsers.Sexp
import Data.Map (lookup)
import Data.Maybe (fromMaybe, fromJust, mapMaybe)
import Data.List (intersect, union, nub, singleton)
import Prelude hiding (lookup)
import Data.Foldable hiding (length)
import Utils ((<<$>>), mapListWithIndex, rightToMaybe, upTo, sequenceMaybes)
import Type.Top
import Data.Functor ((<&>))
import Data.Function ((&))
import Control.Monad (when)
import Type.Top (applyFunctionTypeToCall, voidType, mapLitType)
import ListT
import MaybeT
import Type.Env (addManyToEnv)
import Utils (traceLabel)
-- import Type.GlobalEnv

data TypeCheckError 
    = ExpectedXsButGotYsError PossibleTypes PossibleTypes
    | NoValueWithNameError String
    | CallMadeWithNonFunctionTypeError Sexp
    | NoFunctionWithThatArityError String
    | NoFunctionWithThatArityAndReturnTypeError String
    | NoFunctionWithThoseArgTypesError String
    | AmbiguousFunctionOverloadError String 
    | DuplicateVariableNameError String
    | VarNameAndFunNameConflictError String
        deriving Show

typeCheckLit :: Lit () -> Lit Sexp
typeCheckLit (BoolLit () b) = BoolLit (Atom "bool") b
typeCheckLit (IntLit () i) = IntLit (Atom "i32") i
typeCheckLit (StringLit () s) = StringLit (List [Atom "*", Atom "char"]) s

typeCheckVarExpr :: Env -> PossibleTypes -> String -> Either TypeCheckError (PossibleTypes, String)
typeCheckVarExpr (Env map) expectedTypes varName = 
    -- fixVarExprNotBeingProperlyTypedWhenTheTypeIsAFunction
    case allEntryTypes <$> lookup varName map of
        Nothing -> Left $ NoValueWithNameError varName
        Just allEntries' -> (, varName) <$> intersectPossibleTypes expectedTypes (TheseTypes allEntries')

typeCheckCall :: Env -> PossibleTypes -> [Expr ()] -> Either TypeCheckError (PossibleTypes, [Expr PossibleTypes])
typeCheckCall (Env map) _ ((LitExpr l) : args) = Left $ CallMadeWithNonFunctionTypeError $ getLitType $ typeCheckLit l
typeCheckCall (Env map) _ (callExpr@(CallExpr undefined funName) : args) = error "typeCheckCall: haven't implemented call typechecking when the function is produced by a function call"
typeCheckCall env@(Env map) expectedReturnType varExpr@((VarExpr () funName) : args) = 
    case lookup funName map of
        Nothing -> Left $ NoValueWithNameError funName
        Just (VarEntry _ sexp) -> Left $ CallMadeWithNonFunctionTypeError sexp
        Just (FunsEntry sexps) -> 
            let
                funsWithMatchingArity :: [Sexp]
                funsWithMatchingArity = filter (\s -> arity s == Just (length args)) (snd <$> sexps)
                filterBasedOnReturnType :: PossibleTypes -> Sexp -> Bool
                filterBasedOnReturnType AllTypes _ = True
                filterBasedOnReturnType NonVoidTypes s = returnType' s /= Atom "void"
                filterBasedOnReturnType (TheseTypes types) s = elem (returnType' s) types
                funsWithMatchingReturnType :: [Sexp]
                funsWithMatchingReturnType = filter (filterBasedOnReturnType expectedReturnType) funsWithMatchingArity
            in case funsWithMatchingReturnType of
                [] -> Left $ NoFunctionWithThatArityAndReturnTypeError funName
                -- [exactMatch] -> Right $ Typed (TheseTypes [fromJust $ returnType exactMatch], ve)
                -- Right (TheseTypes [fromJust $ returnType exactMatch], ve)
                [exactMatch :: Sexp] -> typeCheckCallWithFunctionType env exactMatch varExpr
                    -- Right $ (TheseTypes . singleton) <<$>> applyFunctionTypeToCall exactMatch ve
                (possibleMatches :: [Sexp]) -> 
                    let 
                        typedArgs :: [Either TypeCheckError (Expr PossibleTypes)]
                        typedArgs = args & mapListWithIndex (\i arg -> 
                            let 
                                expectedTypes :: PossibleTypes
                                expectedTypes = TheseTypes $ nub $ funTypeAtIndex i <$> possibleMatches
                            in 
                                typeCheckExpr env expectedTypes arg)
                    in
                        case sequence typedArgs of
                            Left error -> Left error
                            Right (typedArgs' :: [Expr PossibleTypes]) -> 
                                let 
                                    paramAndArgMatch :: Sexp -> Expr PossibleTypes -> Bool
                                    paramAndArgMatch s e = 
                                        either (const False) (const True) $ intersectPossibleTypes (TheseTypes [s]) (getExprType e)
                                    filterPossibleMatchesByArgType :: Sexp -> Bool
                                    filterPossibleMatchesByArgType param = 
                                        let
                                            argValidations :: [Bool]
                                            argValidations = upTo (length typedArgs') 
                                                <&> (\i -> paramAndArgMatch (funTypeAtIndex i param) (typedArgs' !! i))
                                        in
                                            and argValidations
                                in
                                    case filter filterPossibleMatchesByArgType possibleMatches of
                                        [] -> Left $ NoFunctionWithThoseArgTypesError funName
                                        [exactMatch' :: Sexp] -> Right (thisType $ returnType' exactMatch', thisType <<$>> applyFunctionTypeToCall exactMatch' varExpr)
                                        possibleMatches' -> Left $ AmbiguousFunctionOverloadError funName

typeCheckCallWithFunctionType :: Env -> Sexp -> [Expr ()] -> Either TypeCheckError (PossibleTypes, [Expr PossibleTypes])
typeCheckCallWithFunctionType env functionType (varExpr@(VarExpr () funName) : args) = 
    let 
        args' :: Either TypeCheckError [Expr PossibleTypes]
        -- args' = sequence $ mapListWithIndex (\i arg -> typeCheckExpr env (TheseTypes [funTypeAtIndex i functionType]) arg) args
        args' = sequence $ mapListWithIndex (\i arg -> typeCheckExpr env (TheseTypes [funTypeAtIndex i functionType]) arg) args
    in 
        case args' of
            Left err -> Left err
            Right (args'' :: [Expr PossibleTypes]) -> Right (TheseTypes [returnType' functionType], VarExpr (TheseTypes [functionType]) funName : args'')

typeCheckExpr :: Env -> PossibleTypes -> Expr () -> Either TypeCheckError (Expr PossibleTypes)
typeCheckExpr _ expected (LitExpr lit) = 
    let 
        typedLit :: Lit Sexp
        typedLit = typeCheckLit lit
        finalLit :: Either TypeCheckError (Expr PossibleTypes)
        finalLit = Right $ LitExpr $ mapLitType thisType typedLit
    in 
        case expected of
            AllTypes -> finalLit
            NonVoidTypes -> finalLit
            TheseTypes types_ -> 
                if elem (getLitType typedLit) types_
                then finalLit
                else Left $ ExpectedXsButGotYsError expected (thisType $ getLitType typedLit)
typeCheckExpr env expected (VarExpr () varName) = 
    case typeCheckVarExpr env expected varName of
        Left err -> Left err
        Right (type_, varName') -> Right $ VarExpr type_ varName'
typeCheckExpr env expected (CallExpr () exprs) = uncurry CallExpr <$> typeCheckCall env expected exprs

typeCheckVarDef :: Env -> TopID -> VarDef () -> Either TypeCheckError (Env, VarDef PossibleTypes)
typeCheckVarDef env id (VarDef varNames varType varExprs) = 
    let 
        typedVarExprs :: [Maybe (Either TypeCheckError (Expr PossibleTypes))]
        typedVarExprs = typeCheckExpr env (TheseTypes [varType]) <<$>> varExprs
        typedVarExprs' :: Either TypeCheckError [Maybe (Expr PossibleTypes)]
        typedVarExprs' = sequenceMaybes typedVarExprs
        env' :: Either (String, EnvEntry, EnvEntry) Env
        env' = addManyToEnv ((, entryFromType id varType) <$> varNames) env
    in 
        case typedVarExprs' of
            Left err -> Left err
            Right typedVarExprs'' -> 
                case env' of
                    Left (dupVarName, _, _) -> Left $ DuplicateVariableNameError dupVarName
                    Right env'' -> Right (env'', VarDef varNames varType typedVarExprs'')

typeCheckFunDef :: Env -> TopID -> FunDef () -> Either TypeCheckError (Env, FunDef PossibleTypes)
typeCheckFunDef env topID funDef@(FunDef funName params returnType body) = 
    let 
        env' :: Either (String, EnvEntry, EnvEntry) Env
        env' = addToEnv funName (FunsEntry [(topID, getFunDefType funDef)]) env
        body' :: Either TypeCheckError (Env, [Body PossibleTypes])
        body' = typeCheckBodies env returnType body
    in
        case body' of
            Left err -> Left err
            Right (env', bodies) -> Right (env', FunDef funName params returnType bodies)

typeCheckIf :: Env -> Sexp -> IfDef () -> Either TypeCheckError (IfDef PossibleTypes)
typeCheckIf env returnType (IfDef ifsAndElseIfs else_) = 
    let 
        typeCheckIfAndElseIf :: (Expr (), [Body ()]) -> Either TypeCheckError (Expr PossibleTypes, [Body PossibleTypes])
        typeCheckIfAndElseIf (expr, bodies) = 
            let 
                expr' :: Either TypeCheckError (Expr PossibleTypes)
                expr' = typeCheckExpr env (thisAtom "bool") expr
                bodies' :: Either TypeCheckError [Body PossibleTypes]
                bodies' = snd <$> typeCheckBodies env returnType bodies
            in
                (,) <$> expr' <*> bodies'
        typeCheckElse :: Maybe [Body ()] -> Either TypeCheckError (Maybe [Body PossibleTypes])
        typeCheckElse Nothing = Right Nothing
        typeCheckElse (Just else') = Just . snd <$> typeCheckBodies env returnType else' 
        ifsAndElseIfs' :: Either TypeCheckError [(Expr PossibleTypes, [Body PossibleTypes])]
        ifsAndElseIfs' = mapM typeCheckIfAndElseIf ifsAndElseIfs
        else'' :: Either TypeCheckError (Maybe [Body PossibleTypes])
        else'' = typeCheckElse else_
    in
        IfDef <$> ifsAndElseIfs' <*> else''

typeCheckBody :: Env -> Sexp -> Body () -> Either TypeCheckError (Env, Body PossibleTypes)
typeCheckBody env returnType (FunBody funDef) = FunBody <<$>> typeCheckFunDef env Nothing funDef
typeCheckBody env returnType (RetBody retExpr) = 
    case (returnType, retExpr) of
        (Atom "void", Nothing) -> Right (env, RetBody Nothing)
        (Atom "void", Just retExpr') -> Left $ ExpectedXsButGotYsError voidType NonVoidTypes
        (nonVoidReturnType, Nothing) -> Left $ ExpectedXsButGotYsError NonVoidTypes voidType
        (nonVoidReturnType, Just retExpr') -> (env, ) . RetBody . Just <$> typeCheckExpr env (thisType returnType) retExpr'
typeCheckBody env returnType (VarBody varDef) = VarBody <<$>> typeCheckVarDef env Nothing varDef
typeCheckBody env returnType (IfBody ifDef) = (env, ) . IfBody <$> typeCheckIf env returnType ifDef
typeCheckBody env returnType (ForBody _ _ _ _) = undefined
typeCheckBody env returnType (CallBody exprs) = (env, ) . CallBody . snd <$> typeCheckCall env voidType exprs

typeCheckBodies :: Env -> Sexp -> [Body ()] -> Either TypeCheckError (Env, [Body PossibleTypes])
typeCheckBodies env returnType bodies = dropSnd <$> typeCheckBodies' env returnType bodies []
    where dropSnd (a, b, c) = (a, c)

typeCheckBodies' :: Env -> Sexp -> [Body ()] -> [Body PossibleTypes] -> Either TypeCheckError (Env, [Body ()], [Body PossibleTypes])
typeCheckBodies' env _ [] newBodies = Right (env, [], newBodies)
typeCheckBodies' env returnType (oldHead : oldTail) newBodies = 
    let 
        oldHead' :: Either TypeCheckError (Env, Body PossibleTypes)
        oldHead' = typeCheckBody env returnType oldHead
    in
        case oldHead' of
            Left err -> Left err
            Right (env', oldHead'') -> typeCheckBodies' env' returnType oldTail (newBodies ++ [oldHead''])

typeCheckTop :: Env -> Top () Int -> Either TypeCheckError (Top PossibleTypes Int)
typeCheckTop env (FunTop funDef id) = (`FunTop` id) . snd <$> typeCheckFunDef env (Just id) funDef
typeCheckTop _ (IncludeTop includes id) = Right $ IncludeTop includes id
typeCheckTop env (VarTop varDef id) = (`VarTop` id) . snd <$> typeCheckVarDef env (Just id) varDef

typeCheckStat :: Env -> Stat () -> Either TypeCheckError (Env, Stat PossibleTypes)
typeCheckStat env (VarStat varDef) = VarStat <<$>> typeCheckVarDef env Nothing varDef
typeCheckStat env (CallStat exprs) = (env, ) . CallStat . snd <$> typeCheckCall env (TheseTypes [Atom "void"]) exprs

globalEnv :: [Top () Int] -> Either TypeCheckError Env
globalEnv tops = 
    let 
        env :: Either (String, EnvEntry, EnvEntry) Env
        env = envFromTops tops
    in 
        case env of
            Right env -> Right env
            Left (name, leftEntry, rightEntry) ->
                case (leftEntry, rightEntry) of
                    (VarEntry _ _, VarEntry _ _) -> Left $ DuplicateVariableNameError name
                    (VarEntry _ varType, FunsEntry _) -> Left $ VarNameAndFunNameConflictError name
                    (FunsEntry _, VarEntry _ varType) -> Left $ VarNameAndFunNameConflictError name
                    (FunsEntry _, FunsEntry _) -> Left $ AmbiguousFunctionOverloadError name

-- topEnvEntry :: Top () -> [(String, EnvEntry)]
-- topEnvEntry (IncludeTop _) = []
-- topEnvEntry (VarTop varDef) = varDefEnvEntry varDef
-- topEnvEntry (FunTop funDef) = [funDefEnvEntry funDef]

-- varDefEnvEntry :: VarDef () -> [(String, EnvEntry)]
-- varDefEnvEntry = undefined

-- funDefEnvEntry :: FunDef () -> (String, EnvEntry)
-- funDefEnvEntry = undefined

-- data Stat a
--     = VarStat [String] Sexp [Maybe (Expr a)]
--     | CallStat [Expr a]
--     deriving (Show, Eq)

{-

filterNonSevere :: [[Either TypeCheckError (Typed Expr)]] -> Either TypeCheckError [[Typed Expr]]
filterNonSevere rows = 
    let 
        isNonSevere :: Either TypeCheckError [Typed Expr] -> Bool
        isNonSevere (Right _) = True
        isNonSevere (Left (ExpectedXsButGotYsError _ _)) = True
        isNonsever = False
        rows' :: [Either TypeCheckError [Typed Expr]]
        rows' = filter isNonSevere $ sequence <$> rows
    in 
        sequence rows' 

typeCheckExpr _ expected (LitExpr lit) = LitExpr <<$>> typeCheckLit' expected lit
typeCheckExpr env expected (VarExpr varName) = VarExpr <<$>> typeCheckVar env expected varName
typeCheckExpr env expected (CallExpr call) = CallExpr <<$>> typeCheckCall env expected call

-}

intersectPossibleTypes :: PossibleTypes -> PossibleTypes -> Either TypeCheckError PossibleTypes
intersectPossibleTypes AllTypes r = Right r
intersectPossibleTypes l AllTypes = Right l
intersectPossibleTypes NonVoidTypes NonVoidTypes = Right NonVoidTypes
intersectPossibleTypes l@NonVoidTypes r@(TheseTypes [Atom "void"]) = Left $ ExpectedXsButGotYsError l r
intersectPossibleTypes NonVoidTypes (TheseTypes r) = Right $ TheseTypes $ filter (/= Atom "void") r
intersectPossibleTypes l@(TheseTypes [Atom "void"]) r@NonVoidTypes = Left $ ExpectedXsButGotYsError l r
intersectPossibleTypes (TheseTypes l) NonVoidTypes = Right $ TheseTypes $ filter (/= Atom "void") l
intersectPossibleTypes l'@(TheseTypes l) r'@(TheseTypes r) = 
    case intersect l r of
        [] -> Left $ ExpectedXsButGotYsError l' r'
        valids -> Right $ TheseTypes valids

-- class Typeable t a where

-- applyExpectedTypes :: PossibleTypes -> (PossibleTypes, a) -> Either TypeCheckError (PossibleTypes, a)
-- applyExpectedTypes expected (actual, a) =
--     case intersectPossibleTypes expected actual of
--         Left err -> undefined
--         Right types -> undefined
        
    -- case intersectPossibleTypes expected actual of
    --     Left error -> Left error
    --     Right types -> Right $ Typed (types, a)