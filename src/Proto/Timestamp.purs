module Proto.Timestamp (dateMillis, isoString, isoFormat) where

import Prelude
import Data.DateTime.Instant (fromDateTime, unInstant)
import Data.DateTime.Parsing (parseFullDateTime, toUTC)
import Data.Either (hush)
import Data.Formatter.DateTime (format, parseFormatString)
import Data.JSDate as Date
import Data.Maybe (fromMaybe)
import Data.Number as Number
import Data.Time.Duration (Milliseconds(..))
import Parsing (runParser)
import Parsing.String (eof)

-- Require an explicit offset and consume the whole timestamp.
dateMillis :: String -> Number
dateMillis text = fromMaybe Number.nan do
  timestamp <- hush (runParser text (parseFullDateTime <* eof))
  utc <- toUTC timestamp
  let Milliseconds ms = unInstant (fromDateTime utc)
  pure ms

-- Parse each fixed format once, outside the per-date call.
isoFormat :: String -> Date.JSDate -> String
isoFormat pattern =
  let formatter = hush (parseFormatString pattern)
  in \date -> fromMaybe "" (format <$> formatter <*> Date.toDateTime date)

isoString :: Date.JSDate -> String
isoString = isoFormat "YYYY-MM-DDTHH:mm:ss.SSSZ"
