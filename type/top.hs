{-# LANGUAGE DeriveFunctor #-}

module Type.Top where

import Type.Sexp
import Utils

data PossibleTypes 
    = AllTypes
    | NonVoidTypes
    | TheseTypes [Sexp] -- Should never be empty
    deriving Show

data Lit a
    = BoolLit a Bool
    | IntLit a Int
    | StringLit a String
    deriving (Show, Eq, Functor)

data Expr a
    = CallExpr a [Expr a]
    | LitExpr (Lit a)
    | VarExpr a String
    deriving (Show, Eq, Functor)

data Body a
    = FunBody (FunDef a) -- String [(String, Sexp)] Sexp [Body a]
    | RetBody (Maybe (Expr a))
    | VarBody (VarDef a)
    | IfBody (IfDef a)
    | ForBody (Maybe (Stat a)) (Maybe (Expr a)) (Maybe (Stat a)) [Body a]
    | CallBody [Expr a]
    deriving (Show, Eq)

data Stat a
    = VarStat (VarDef a)
    | CallStat [Expr a]
    deriving (Show, Eq)

data Top t i
    = FunTop (FunDef t) i -- String [(String, Sexp)] Sexp [Body a]
    | VarTop (VarDef t) i
    | IncludeTop [String] i
    deriving Show

data VarDef a = VarDef [String] Sexp [Maybe (Expr a)] 
    deriving (Show, Eq)

data FunDef a = FunDef String [(String, Sexp)] Sexp [Body a]
    deriving (Show, Eq)

data IfDef a = IfDef [(Expr a, [Body a])] (Maybe [Body a]) 
    deriving (Show, Eq)

class (ReturnTypeable t a) where
    getReturnType :: t a -> a
    setReturnType :: b -> t a -> t b

mapReturnType :: ReturnTypeable t a => (a -> b) -> t a -> t b
mapReturnType f rt = setReturnType (f $ getReturnType rt) rt

getTopID :: Top a i -> i
getTopID (FunTop (FunDef {}) id) = id
getTopID (VarTop (VarDef {}) id) = id
getTopID (IncludeTop _ id) = id

setTopID :: j -> Top a i -> Top a j
setTopID id (FunTop fd@(FunDef {}) _) = FunTop fd id
setTopID id (VarTop vd@(VarDef {}) _) = VarTop vd id
setTopID id (IncludeTop includes _) = IncludeTop includes id

getTheseReturnTypes :: forall t. ReturnTypeable t PossibleTypes => t PossibleTypes -> [Sexp]
getTheseReturnTypes t =
    case getReturnType t of
        (TheseTypes types) -> types
        AllTypes -> error "getTheseTypes: found AllTypes instead"
        NonVoidTypes -> error "getTheseTypes: found NonVoidTypes instead"

getOneReturnType :: forall t. ReturnTypeable t PossibleTypes => t PossibleTypes -> Sexp
getOneReturnType t = 
    case getReturnType t of
        AllTypes -> error "getTheseTypes: found AllTypes instead"
        NonVoidTypes -> error "getTheseTypes: found NonVoidTypes instead"
        (TheseTypes []) -> error "getTheseTypes: found TheseTypes with zero types"
        (TheseTypes [t]) -> t
        (TheseTypes _) -> error "getTheseTypes: found TheseTypes with multiple types"

applyFunctionTypeToCall :: Sexp -> [Expr ()] -> [Expr Sexp]
applyFunctionTypeToCall funType@(List (Atom "->" : types)) ((VarExpr () varName) : argExprs) = 
    let 
        mapArg :: Int -> Expr () -> Expr Sexp
        mapArg i (VarExpr () v) = VarExpr (types !! i) v
        mapArg i l@(LitExpr _) = types !! i <$ l
        mapArg i (CallExpr _ _) = error "applyFunctionTypeToCall: recursive application not yet implemented"
    in
        VarExpr funType varName : mapListWithIndex mapArg argExprs
applyFunctionTypeToCall _ _ = nonEx "applyFunctionTypeToCall"

thisType :: Sexp -> PossibleTypes
thisType s = TheseTypes [s]

thisAtom :: String -> PossibleTypes
thisAtom a = thisType $ Atom a

voidType :: PossibleTypes
voidType = thisAtom "void"

getFunDefType :: FunDef a -> Sexp
getFunDefType (FunDef _ params returnType _) = List ([Atom "->"] ++ (snd <$> params) ++ [returnType]) 

getLitType :: Lit a -> a
getLitType (BoolLit a _) = a
getLitType (IntLit a _) = a
getLitType (StringLit a _) = a

setLitType :: b -> Lit a -> Lit b
setLitType b (BoolLit _ bool) = BoolLit b bool
setLitType b (IntLit _ i) = IntLit b i
setLitType b (StringLit _ s) = StringLit b s

mapLitType :: (a -> b) -> Lit a -> Lit b
mapLitType f lit = setLitType (f $ getLitType lit) lit

getExprType :: Expr a -> a
getExprType (CallExpr a _) = a
getExprType (LitExpr lit) = getLitType lit
getExprType (VarExpr type_ _) = type_

-- instance ReturnTypeable Lit a where
--     getReturnType (BoolLit a _) = a
--     getReturnType (IntLit a _) = a
--     getReturnType (StringLit a _) = a
--     setReturnType = undefined

-- instance ReturnTypeable Expr a where
--     getReturnType (CallExpr list) = undefined -- _a $ head list -- getReturnType $ last list
--     getReturnType (LitExpr lit) = getReturnType lit
--     getReturnType (VarExpr a _) = a
--     setReturnType = undefined