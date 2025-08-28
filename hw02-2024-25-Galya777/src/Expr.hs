{-# LANGUAGE EmptyDataDeriving #-}

module Expr where

import Prelude hiding (lookup, unlines, unwords)
import Data.List (nub)

data Expr
  = Var String
  | Val Integer
  | Oper OperType Expr Expr
  | If Expr Expr Expr
  | SumList [Expr]
  | Sum String Expr Expr
  deriving (Show)

data OperType
  = Plus
  | Mult
  deriving (Show)

type Context = [(String, Integer)]

extend :: String -> Integer -> Context -> Context
extend x n = ((x, n) :)

lookup :: String -> Context -> Maybe Integer
lookup _ [] = Nothing
lookup key ((k, v) : rest)
  | key == k = Just v
  | otherwise = lookup key rest

maybeAndThen :: Maybe a -> (a -> Maybe b) -> Maybe b
maybeAndThen Nothing _ = Nothing
maybeAndThen (Just x) f = f x

infixl 1 `maybeAndThen`

traverseListMaybe :: (a -> Maybe b) -> [a] -> Maybe [b]
traverseListMaybe _ [] = Just []
traverseListMaybe f (x : xs) =
  f x `maybeAndThen` \y ->
    traverseListMaybe f xs `maybeAndThen` \ys ->
      Just (y : ys)

freeVars :: Expr -> [String]
freeVars (Var s) = [s]
freeVars (Val _) = []
freeVars (Oper _ e1 e2) = nub (freeVars e1 ++ freeVars e2)
freeVars (If c t e) = nub (freeVars c ++ freeVars t ++ freeVars e)
freeVars (SumList es) = nub (concatMap freeVars es)
freeVars (Sum i lim inside) =
  nub (freeVars lim ++ filter (/= i) (freeVars inside))

eval :: Context -> Expr -> Maybe Integer
eval _ (Val n) = Just n
eval ctxt (Var x) = lookup x ctxt
eval ctxt (Oper op e1 e2) =
  eval ctxt e1 `maybeAndThen` \v1 ->
    eval ctxt e2 `maybeAndThen` \v2 ->
      Just $ case op of
        Plus -> v1 + v2
        Mult -> v1 * v2
eval ctxt (If c t e) =
  eval ctxt c `maybeAndThen` \cv ->
    if cv == 0 then eval ctxt t else eval ctxt e
eval ctxt (SumList es) =
  traverseListMaybe (eval ctxt) es `maybeAndThen` \vals ->
    Just (sum vals)
eval ctxt (Sum i lim inside) =
  eval ctxt lim `maybeAndThen` \limv ->
    if limv < 0
      then Just 0
      else go 0 limv 0
  where
    go :: Integer -> Integer -> Integer -> Maybe Integer
    go k limv acc
      | k > limv = Just acc
      | otherwise =
          eval (extend i k ctxt) inside `maybeAndThen` \v ->
            go (k + 1) limv (acc + v)

intersperse :: a -> [a] -> [a]
intersperse _ [] = []
intersperse _ [x] = [x]
intersperse sep (x : xs) = x : sep : intersperse sep xs

unwords :: [String] -> String
unwords [] = ""
unwords [x] = x
unwords xs = foldr1 (\a b -> a ++ " " ++ b) xs

unlines :: [String] -> String
unlines [] = ""
unlines [x] = x
unlines xs = foldr1 (\a b -> a ++ "\n" ++ b) xs

solvingCompiler :: Bool
solvingCompiler = True

newtype RacketProgram = MkRacketProgram [RacketExpr]

data RacketExpr
  = Name String
  | List [RacketExpr]
  deriving (Show)

printRacketExpr :: RacketExpr -> String
printRacketExpr (Name s) = s
printRacketExpr (List xs) = "(" ++ unwords (map printRacketExpr xs) ++ ")"

printRacketProgram :: Context -> RacketProgram -> String
printRacketProgram ctxt (MkRacketProgram exprs) =
  unlines $
    ["#lang racket"]
      ++ map define ctxt
      ++ map printRacketExpr exprs
  where
    define (x, n) = "(define " ++ x ++ " " ++ show n ++ ")"

compileToRacket :: Expr -> RacketExpr
compileToRacket (Var s) = Name s
compileToRacket (Val n) = Name (show n)
compileToRacket (Oper op e1 e2) =
  List [Name (case op of Plus -> "+"; Mult -> "*"), compileToRacket e1, compileToRacket e2]
compileToRacket (If c t e) =
  List [Name "if", List [Name "=", compileToRacket c, Name "0"], compileToRacket t, compileToRacket e]
compileToRacket (SumList es) =
  case map compileToRacket es of
    [] -> Name "0"
    [x] -> x
    xs -> List (Name "+" : xs)
compileToRacket (Sum i lim inside) =
  let limR = compileToRacket lim
      insideR = compileToRacket inside
      limitName = Name "limit"
      accName = Name "acc"
      iName = Name i
      loopName = Name "loop"
      namedLet =
        List
          [ Name "let"
          , loopName
          , List [List [accName, Name "0"], List [iName, Name "0"]]
          , List
              [ Name "if"
              , List [Name ">", iName, limitName]
              , accName
              , List
                  [ loopName
                  , List [Name "+", accName, insideR]
                  , List [Name "+", iName, Name "1"]
                  ]
              ]
          ]
   in List
        [ Name "let*"
        , List [List [limitName, limR]]
        , List
            [ Name "if"
            , List [Name "<", limitName, Name "0"]
            , Name "0"
            , namedLet
            ]
        ]

solvingPartialEval :: Bool
solvingPartialEval = True

partialEval :: Expr -> Expr
partialEval = go []
  where
    go :: Context -> Expr -> Expr
    go _ (Val n) = Val n
    go ctxt (Var x) =
      case lookup x ctxt of
        Just n -> Val n
        Nothing -> Var x
    go ctxt (Oper op e1 e2) =
      let e1' = go ctxt e1
          e2' = go ctxt e2
       in case (e1', e2') of
            (Val v1, Val v2) -> Val (case op of Plus -> v1 + v2; Mult -> v1 * v2)
            _ -> Oper op e1' e2'
    go ctxt (If c t e) =
      case go ctxt c of
        Val n -> if n == 0 then go ctxt t else go ctxt e
        c' -> If c' (go ctxt t) (go ctxt e)
    go ctxt (SumList es) =
      let es' = map (go ctxt) es
       in if all isVal es'
            then Val (sum (map getVal es'))
            else SumList es'
    go ctxt (Sum i lim inside) =
      let lim' = go ctxt lim
          inside' = go (removeBinding i ctxt) inside
       in case lim' of
            Val n | n < 0 -> Val 0
            Val n ->
              let terms = [go (extend i k ctxt) inside | k <- [0 .. n]]
               in if all isVal terms
                    then Val (sum (map getVal terms))
                    else SumList terms
            _ -> Sum i lim' inside'

    isVal (Val _) = True
    isVal _ = False

    getVal (Val n) = n
    getVal _ = error "unreachable"

    removeBinding :: String -> Context -> Context
    removeBinding name = filter ((/= name) . fst)

solvingSum :: Bool
solvingSum = True
