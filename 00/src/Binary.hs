module Binary where

data Binary
  = End
  | Binary :. Bit
  deriving (Show)

data Bit = Zero | One
  deriving (Show)

infixl 6 :.

succBinary :: Binary -> Binary
succBinary End = End :. One
succBinary (bi :. Zero) = bi :. One
succBinary (bi :. One) = succBinary bi :. Zero

integerToBinary :: Integer -> Binary
integerToBinary 0 = End
integerToBinary n =
  let q = n `div` 2
      r = n `mod` 2
      bit = if r == 0 then Zero else One
   in integerToBinary q :. bit

binaryToInteger :: Binary -> Integer
binaryToInteger End = 0
binaryToInteger (bi :. Zero) = 2 * binaryToInteger bi
binaryToInteger (bi :. One) = 2 * binaryToInteger bi + 1

hasLeadingZero :: Binary -> Bool
hasLeadingZero End = False
hasLeadingZero (End :. Zero) = True
hasLeadingZero (End :. One) = False
hasLeadingZero (bi :. _) = hasLeadingZero bi

isEnd :: Binary -> Bool
isEnd End = True
isEnd _ = False

canonicalise :: Binary -> Binary
canonicalise End = End
canonicalise (bi :. Zero) =
  let bi' = canonicalise bi
   in if isEnd bi'
        then End
        else bi' :. Zero
canonicalise (bi :. One) =
  let bi' = canonicalise bi
   in if isEnd bi'
        then End :. One
        else bi' :. One

addBinary :: Binary -> Binary -> Binary
addBinary a b = go a b False
  where
    go :: Binary -> Binary -> Bool -> Binary
    go End End carry = if carry then End :. One else End
    go (bi1 :. b1) End carry =
      let (s, c') = addBits b1 Zero carry
       in go bi1 End c' :. s
    go End (bi2 :. b2) carry =
      let (s, c') = addBits Zero b2 carry
       in go End bi2 c' :. s
    go (bi1 :. b1) (bi2 :. b2) carry =
      let (s, c') = addBits b1 b2 carry
       in go bi1 bi2 c' :. s

    addBits :: Bit -> Bit -> Bool -> (Bit, Bool)
    addBits Zero Zero False = (Zero, False)
    addBits Zero Zero True = (One, False)
    addBits Zero One False = (One, False)
    addBits Zero One True = (Zero, True)
    addBits One Zero False = (One, False)
    addBits One Zero True = (Zero, True)
    addBits One One False = (Zero, True)
    addBits One One True = (One, True)
