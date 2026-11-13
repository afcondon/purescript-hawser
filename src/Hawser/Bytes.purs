-- | Numbers to and from big-endian bytes. The only foreign code in Hawser.
module Hawser.Bytes
  ( int32ToBytes
  , int32FromBytes
  , float64ToBytes
  , float64FromBytes
  ) where

import Data.Int.Bits (shl, shr, (.&.), (.|.))
import Data.Maybe (Maybe(..))

-- | Four big-endian bytes of a signed 32-bit integer.
int32ToBytes :: Int -> Array Int
int32ToBytes value =
  [ (value `shr` 24) .&. 255
  , (value `shr` 16) .&. 255
  , (value `shr` 8) .&. 255
  , value .&. 255
  ]

int32FromBytes :: Array Int -> Maybe Int
int32FromBytes = case _ of
  [ first, second, third, fourth ] ->
    Just ((first `shl` 24) .|. (second `shl` 16) .|. (third `shl` 8) .|. fourth)
  _ -> Nothing

-- | Eight big-endian bytes of an IEEE 754 binary64.
foreign import float64ToBytes :: Number -> Array Int

-- | `Nothing` when there are not eight bytes, or when they are a value the
-- | runtime cannot hold. JavaScript holds every binary64. The BEAM has no
-- | NaN and no infinity, so there those bit patterns are `Nothing`.
float64FromBytes :: Array Int -> Maybe Number
float64FromBytes = float64FromBytesImpl Just Nothing

foreign import float64FromBytesImpl :: (Number -> Maybe Number) -> Maybe Number -> Array Int -> Maybe Number
