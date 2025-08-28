module TicTacToe where

import Matrix

data Marker = X | O
  deriving (Eq, Show)

type Spot = Maybe Marker

type Board = Matrix Spot

data Result = Full | HasEmpty | Wins Marker
  deriving (Show)

infixr 2 `join`

join :: Result -> Result -> Result
join (Wins m) _ = Wins m
join _ (Wins m) = Wins m
join HasEmpty _ = HasEmpty
join _ HasEmpty = HasEmpty
join Full Full = Full

checkThreeSpots :: Thrice Spot -> Result
checkThreeSpots t =
  case (t Zero, t One, t Two) of
    (Just m1, Just m2, Just m3) -> if m1 == m2 && m2 == m3 then Wins m1 else Full
    _ -> HasEmpty

winnerRows :: Board -> Result
winnerRows b = foldThriceWith join $ \i -> checkThreeSpots (getRow i b)

winnerCols :: Board -> Result
winnerCols b = foldThriceWith join $ \j -> checkThreeSpots (getCol j b)

winnerDiags :: Board -> Result
winnerDiags b = checkThreeSpots (getDiag b) `join` checkThreeSpots (getOtherDiag b)

winner :: Board -> Result
winner b = winnerRows b `join` winnerCols b `join` winnerDiags b

emptySpots :: Board -> [(Three, Three)]
emptySpots (MkMatrix m) =
  [ (i, j)
  | i <- [Zero, One, Two]
  , j <- [Zero, One, Two]
  , m i j == Nothing
  ]
