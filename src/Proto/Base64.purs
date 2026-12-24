module Proto.Base64 (encode, encodeUnpadded, decode) where

import Prelude
import Data.Binary.Base64 as Base64
import Data.Either (hush)
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), contains)
import Data.String.CodeUnits (takeWhile)
import Proto.Uint8Array (Uint8Array, unwrap, wrap)

encode :: Uint8Array -> String
encode = Base64.encode <<< unwrap

encodeUnpadded :: Uint8Array -> String
encodeUnpadded = takeWhile (_ /= '=') <<< encode

-- Reject the URL-safe alphabet, which b64 also accepts.
decode :: String -> Maybe Uint8Array
decode text
  | contains (Pattern "-") text || contains (Pattern "_") text = Nothing
  | otherwise = wrap <$> hush (Base64.decode text)
