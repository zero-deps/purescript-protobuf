module Test.Message (test) where

import Prelude
import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), isNothing)
import Data.Nullable (toMaybe)
import Effect (Effect)
import Effect.Console (log)
import Effect.Exception (throw)
import Proto.Base64 as Base64
import Proto.Message (encode, field, int64, message, repeated, required, string, timestamp)
import Proto.Uint8Array as Bytes

check :: String -> Boolean -> Effect Unit
check label ok = unless ok (throw label)

test :: Effect Unit
test = do
  let event = message $ (\at -> { at }) <$> field "at" _.at (required 1 timestamp)
      events = message $ (\items -> { items }) <$> field "items" _.items (repeated 1 event)
      roundTrip at = do
        bytes <- toMaybe (event.encode { at })
        _.at <$> toMaybe (event.decode bytes)
  check "offset across midnight"
    (roundTrip "2024-02-29T23:30:00.12-02:30" == Just "2024-03-01T02:00:00.120Z")
  check "epoch"
    (roundTrip "1970-01-01T01:00:00+01:00" == Just "1970-01-01T00:00:00.000Z")
  check "sub-millisecond truncation"
    (roundTrip "2026-01-01T00:00:00.001987Z" == Just "2026-01-01T00:00:00.001Z")
  for_ [ "0001-01-01T00:00:00.000Z", "1969-12-31T23:59:59.999Z", "9999-12-31T23:59:59.999Z" ] \at ->
    check at (roundTrip at == Just at)
  for_ [ "2026-12-01T12:00:00", "2026-02-29T00:00:00Z", "2026-01-01T12:00:00+20:60"
       , "2026-01-01T12:00:00Zextra", "2026-01-01T12:00:00+02:00Z" ] \at ->
    check at (isNothing (toMaybe (event.encode { at })))
  check "nested timestamp" (isNothing (toMaybe (events.encode { items: [ { at: "invalid" } ] })))
  check "nested missing field"
    (events.invalidPath (Bytes.fromArray [ 10, 2, 10, 0, 10, 0 ]) == "items[1].at")
  log "timestamps and nested field paths: ok"

  let large = Bytes.fromArray (Array.replicate 70000 255)
      bytes = Bytes.fromArray [ 251, 255 ]
  check "large payload" (Base64.decode (Base64.encode large) == Just large)
  check "invalid encoding" (Base64.decode "?!" == Nothing)
  check "padded" (Base64.encode bytes == "+/8=")
  check "unpadded" (Base64.encodeUnpadded bytes == "+/8")
  check "unpadded input" (Base64.decode "+/8" == Just bytes)
  check "URL-safe alphabet" (Base64.decode "-_8" == Nothing)
  log "Base64: ok"

  let codec = message $ (\values -> { values }) <$> field "values" _.values (repeated 1 string)
      value = { values: map show (Array.range 1 10000) }
  encoded <- encode codec value
  check "repeated order" (toMaybe (codec.decode encoded) == Just value)
  check "invalid UTF-8" (codec.invalidPath (Bytes.fromArray [ 10, 1, 255 ]) == "values[0]")
  log "repeated strings: ok"

  let counter = message $ (\count -> { count }) <$> field "count" _.count (required 1 int64)
  for_ [ [], [ 0 ], [ 8, 128 ], [ 10, 0 ], [ 8, 0, 88, 1 ]
       , [ 8 ] <> Array.replicate 9 128 <> [ 2 ]
       , [ 8 ] <> Array.replicate 7 128 <> [ 16 ]
       ] \input -> check (show input) (isNothing (toMaybe (counter.decode (Bytes.fromArray input))))
  log "strict varint decoding: ok"
