{-# LANGUAGE EmptyDataDeriving #-}

module Can where

import Binary (Binary (..), Bit (..))

-- LeadingOne encodes a non-empty canonical binary with a leading One followed by more bits.
-- We encode as an inductive structure that keeps the Binary tail as canonical.
-- Representation by construction:
--   LOEnd represents exactly the value 1
--   LOSnoc lo bit appends a bit to the right, preserving canonicality
--   Appending Zero is allowed and does not introduce leading zeros
--   Appending One obviously preserves canonicality

data LeadingOne
  = LOEnd             -- represents exactly 1 (End :. One)
  | LOSnoc LeadingOne Bit -- append a bit on the right
  deriving (Show)

canOne :: LeadingOne
canOne = LOEnd

-- Can represents canonical binaries: either zero or a value with a leading one

data Can
  = CanZero
  | CanOne LeadingOne
  deriving (Show)

canZero :: Can
canZero = CanZero

snoc :: Can -> Bit -> Can
snoc CanZero Zero = CanZero
snoc CanZero One = CanOne LOEnd
snoc (CanOne lo) bit = CanOne (LOSnoc lo bit)

forgetLeadingOne :: LeadingOne -> Binary
forgetLeadingOne LOEnd = End :. One
forgetLeadingOne (LOSnoc lo Zero) = forgetLeadingOne lo :. Zero
forgetLeadingOne (LOSnoc lo One) = forgetLeadingOne lo :. One

forget :: Can -> Binary
forget CanZero = End
forget (CanOne lo) = forgetLeadingOne lo

-- canonicalise Binary to Can, preserving canonicality evidence
canonicalise :: Binary -> Can
canonicalise = toCan . dropLeadingZeros
  where
    dropLeadingZeros :: Binary -> Binary
    dropLeadingZeros End = End
    dropLeadingZeros (bi :. Zero) =
      case dropLeadingZeros bi of
        End -> End
        bi' -> bi' :. Zero
    dropLeadingZeros (bi :. One) =
      case dropLeadingZeros bi of
        End -> End :. One
        bi' -> bi' :. One

    toCan :: Binary -> Can
    toCan End = CanZero
    toCan (bi :. Zero) =
      case toCan bi of
        CanZero -> CanZero -- should not happen after dropLeadingZeros resulting in trailing Zero with End, but keep safe
        CanOne lo -> CanOne (LOSnoc lo Zero)
    toCan (bi :. One) =
      case toCan bi of
        CanZero -> CanOne LOEnd
        CanOne lo -> CanOne (LOSnoc lo One)
