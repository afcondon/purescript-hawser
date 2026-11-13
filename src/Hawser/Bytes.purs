-- | Numbers to and from big-endian bytes. The only foreign code in Hawser.
module Hawser.Bytes
  ( int32ToBytes
  , int32FromBytes
  , float64ToBytes
  , float64FromBytes
  , float32ToBytes
  , float32FromBytes
  , int64ToBytes
  , int64FromBytes
  , utf8ToBytes
  , utf8FromBytes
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

-- | Four big-endian bytes of an IEEE 754 binary32: the nearest one to the
-- | number, so reading it back gives that nearest value, not the original.
foreign import float32ToBytes :: Number -> Array Int

-- | As `float64FromBytes`, for four bytes.
float32FromBytes :: Array Int -> Maybe Number
float32FromBytes = float32FromBytesImpl Just Nothing

foreign import float32FromBytesImpl :: (Number -> Maybe Number) -> Maybe Number -> Array Int -> Maybe Number

-- | Eight big-endian bytes of a signed 64-bit integer. The number is held
-- | as a `Number`, which is exact only below 2^53 in size; a caller keeps
-- | to that with a rule.
foreign import int64ToBytes :: Number -> Array Int

-- | `Nothing` when there are not eight bytes, or the integer is 2^53 or
-- | more in size and so cannot be held exactly.
int64FromBytes :: Array Int -> Maybe Number
int64FromBytes = int64FromBytesImpl Just Nothing

foreign import int64FromBytesImpl :: (Number -> Maybe Number) -> Maybe Number -> Array Int -> Maybe Number

-- | A string as UTF-8.
foreign import utf8ToBytes :: String -> Array Int

-- | `Nothing` when the bytes are not well-formed UTF-8.
utf8FromBytes :: Array Int -> Maybe String
utf8FromBytes = utf8FromBytesImpl Just Nothing

foreign import utf8FromBytesImpl :: (String -> Maybe String) -> Maybe String -> Array Int -> Maybe String
