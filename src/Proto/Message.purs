module Proto.Message
  ( Message, message, Schema, field, encode, required, optional, repeated, dictionary, dictionaryWith
  , string, byteString, boolean, double, int32, int64, uint32, timestamp, enumeration, alternative, choice, Alternative, Field, Encoder, Reader
  ) where

import Prelude
import Control.Monad.Error.Class (class MonadThrow, throwError)
import Control.Monad.Rec.Class (Step(..), tailRecM)
import Control.Monad.ST (ST, run)
import Control.Monad.ST.Ref as Ref
import Data.Array as Array
import Data.Either (Either(..), either, hush, note)
import Data.Int as Int
import Data.JSDate as Date
import Data.List (List(..))
import Data.List as List
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Nullable (Nullable, notNull, null, toMaybe, toNullable)
import Data.Number as Number
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Effect.Exception (Error, error)
import Foreign.Object (Object)
import Foreign.Object as Object
import Proto.Decode as Decode
import Proto.Encode as Encode
import Proto.Timestamp (dateMillis, isoString)
import Proto.Uint8Array (Uint8Array)
import Proto.Uint8Array as Bytes

type Reader a = Uint8Array -> Int -> Either String { pos :: Int, val :: a }
type Encoder a r =
  { encode :: a -> Nullable Uint8Array, wire :: Int, nested :: Boolean, read :: Reader a | r }
type Message a = Encoder a
  ( decode :: Uint8Array -> Nullable a
  , invalidPath :: Uint8Array -> String
  )

foreign import isSafeInteger :: Number -> Boolean
foreign import utf8 :: Uint8Array -> Nullable String
foreign import subarray :: Uint8Array -> Int -> Int -> Uint8Array
foreign import dictionaryObject :: forall a. Array { key :: String, value :: a } -> Object a

encode :: forall a m. MonadThrow Error m => Message a -> a -> m Uint8Array
encode codec value = case toMaybe (codec.encode value) of
  Just bytes -> pure bytes
  Nothing -> throwError (error "Invalid protobuf")

varint :: Reader Number
varint bytes start = case Decode.signedVarint64 bytes start of
  Right r | r.pos <= Bytes.length bytes &&
    (r.pos - start /= 10 || either (const false) (_ <= 1) (Bytes.index bytes (r.pos - 1))) -> Right r
  _ -> Left ""

block :: Reader Uint8Array
block bytes start = do
  { pos, val } <- varint bytes start
  if val < 0.0 || val > Int.toNumber (Bytes.length bytes - pos) then Left ""
  else do
    let end = pos + Int.floor val
    pure { pos: end, val: subarray bytes pos end }

convert :: forall a b. Reader a -> (a -> Either String b) -> Reader b
convert read f bytes start = do
  { pos, val } <- read bytes start
  value <- f val
  pure { pos, val: value }

numeric :: forall a. (a -> Uint8Array) -> (Number -> Maybe a) -> Encoder a ()
numeric write check = { encode: notNull <<< write, wire: 0, nested: false, read: convert varint (note "" <<< check) }

string :: Encoder String ()
string = { encode: notNull <<< Encode.string, wire: 2, nested: false, read: convert block (note "" <<< toMaybe <<< utf8) }

byteString :: Encoder Uint8Array ()
byteString = { encode: notNull <<< Encode.bytes, wire: 2, nested: false, read: block }

boolean :: Encoder Boolean ()
boolean = numeric Encode.boolean case _ of
  0.0 -> Just false
  1.0 -> Just true
  _ -> Nothing

double :: Encoder Number ()
double =
  { encode: notNull <<< Encode.double, wire: 1, nested: false
  , read: \bytes start -> either (const (Left "")) Right (Decode.double bytes start)
  }

int32 :: Encoder Int ()
int32 = numeric Encode.signedVarint32 Int.fromNumber

int64 :: Encoder Number ()
int64 = numeric Encode.signedVarint64 \n -> if isSafeInteger n then Just n else Nothing

uint32 :: Encoder Number ()
uint32 = numeric Encode.signedVarint64 \n -> if n >= 0.0 && n <= 4294967295.0 then Just n else Nothing

enumeration :: forall a. Eq a => Array { number :: Int, value :: a } -> Encoder a ()
enumeration values =
  { wire: 0, nested: false
  , encode: \value -> toNullable $ Encode.signedVarint32 <<< _.number <$> Array.find (\e -> e.value == value) values
  , read: convert varint \n -> note "" $ _.value <$> Array.find (\e -> Int.toNumber e.number == n) values
  }

-- Epoch components have implicit presence. Floor the seconds so nanos
-- remain nonnegative for instants before the epoch.
timestamp :: Encoder String ()
timestamp = { encode: write, wire: 2, nested: true, read: convert parts.read fromParts }
  where
  parts = message $ (\seconds nanos -> { seconds, nanos })
    <$> field "seconds" _.seconds (optional 1 int64)
    <*> field "nanos" _.nanos (optional 2 int32)
  write iso =
    let ms = dateMillis iso
        seconds = Number.floor (ms / 1000.0)
    in if not (Number.isFinite ms) then null
       else parts.encode { seconds: notNull seconds, nanos: notNull (Int.floor ((ms - seconds * 1000.0) * 1.0e6)) }
  fromParts value =
    let seconds = fromMaybe 0.0 (toMaybe value.seconds)
        nanos = fromMaybe 0 (toMaybe value.nanos)
    in if seconds < -62135596800.0 || seconds > 253402300799.0 || nanos < 0 || nanos >= 1000000000 then Left ""
       else Right (isoString (Date.fromTime (seconds * 1000.0 + Int.toNumber (nanos / 1000000))))

-- Each reader closes over a typed accumulator local to this decode. The
-- dispatch table only needs the wire tag and the next byte position.
type Slot s =
  { number :: Int
  , accept :: Int -> Uint8Array -> Int -> ST s (Either String Int)
  }

type Parser s a = { slots :: Array (Slot s), finish :: ST s (Either String a) }

newtype Schema input a = Schema
  { write :: input -> Maybe (Array Uint8Array)
  , setup :: forall s. ST s (Parser s a)
  }

instance Functor (Schema input) where
  map f (Schema x) = Schema
    { write: x.write
    , setup: do
        p <- x.setup
        pure { slots: p.slots, finish: map (map f) p.finish }
    }

instance Apply (Schema input) where
  apply (Schema f) (Schema x) = Schema
    { write: \input -> append <$> f.write input <*> x.write input
    , setup: do
        a <- f.setup
        b <- x.setup
        pure { slots: a.slots <> b.slots, finish: apply <$> a.finish <*> b.finish }
    }

instance Applicative (Schema input) where
  pure value = Schema
    { write: const (Just [])
    , setup: pure { slots: [], finish: pure (Right value) }
    }

type Member a = { number :: Int, path :: String, wire :: Int, read :: Reader a }
newtype Alternative a = Alternative { member :: Member a, write :: a -> Maybe (Array Uint8Array) }
newtype Field a = Field
  { write :: a -> Maybe (Array Uint8Array)
  , setup :: forall s. String -> ST s (Parser s a)
  }

field :: forall input a. String -> (input -> a) -> Field a -> Schema input a
field path get (Field f) = Schema { write: f.write <<< get, setup: f.setup path }

data Mode = Single | Optional | Choice | Repeated | Dictionary
derive instance Eq Mode

collect :: forall a b. Mode -> Array (Member a) -> (List a -> Maybe b) ->
  (b -> Maybe (Array Uint8Array)) -> Field b
collect mode members finish write = Field
  { -- JavaScript callers can omit a required property despite its record type.
    write: if mode == Optional then write else \value -> toMaybe (notNull value) >>= write
  , setup: \name -> do
      pending <- Ref.new { count: 0, values: Nil }
      let slot item =
            { number: item.number
            , accept: \wire bytes start -> do
                prev <- Ref.read pending
                let path = (if item.path == "" then name else item.path) <>
                      if mode == Repeated then "[" <> show prev.count <> "]" else ""
                    qualify nested = if nested == "" then path else path <> "." <> nested
                if wire /= item.wire || (mode == Choice && prev.count > 0) then pure (Left path)
                else case item.read bytes start of
                  Left nested -> pure (Left (qualify nested))
                  Right { pos, val } -> do
                    let tail = if mode == Repeated || mode == Dictionary then prev.values else Nil
                    _ <- Ref.write { count: prev.count + 1, values: Cons val tail } pending
                    pure (Right pos)
            }
      pure { slots: map slot members, finish: note name <<< finish <<< _.values <$> Ref.read pending }
  }

member :: forall a r. Int -> Encoder a r -> Member a
member number codec = { number, path: "", wire: codec.wire, read: codec.read }

tagged :: forall a r. Int -> Encoder a r -> a -> Maybe (Array Uint8Array)
tagged number codec =
  let tag = Encode.unsignedVarint32 (number * 8 + codec.wire)
  in \value -> do
    bytes <- toMaybe (codec.encode value)
    pure [ tag, if codec.nested then Encode.bytes bytes else bytes ]

required :: forall a r. Int -> Encoder a r -> Field a
required number codec = collect Single [ member number codec ] List.head (tagged number codec)

optional :: forall a r. Int -> Encoder a r -> Field (Nullable a)
optional number codec = collect Optional [ member number codec ] (Just <<< toNullable <<< List.head)
  (maybe (Just []) (tagged number codec) <<< toMaybe)

ordered :: forall a. List a -> Array a
ordered = Array.fromFoldable <<< List.reverse

repeated :: forall a r. Int -> Encoder a r -> Field (Array a)
repeated number codec = collect Repeated [ member number codec ] (Just <<< ordered)
  (map Array.concat <<< traverse (tagged number codec))

alternative :: forall a b r. String -> Int -> Encoder b r -> (b -> a) -> (a -> Nullable b) -> Alternative a
alternative path number codec inject project = Alternative
  { member: { number, path, wire: codec.wire, read: convert codec.read (Right <<< inject) }
  , write: maybe (Just []) (tagged number codec) <<< toMaybe <<< project
  }

choice :: forall a. Array (Alternative a) -> Field a
choice alternatives = collect Choice (map (\(Alternative a) -> a.member) alternatives) List.head \value -> do
  chunks <- Array.concat <$> traverse (\(Alternative a) -> a.write value) alternatives
  if Array.null chunks then Nothing else Just chunks

dictionary :: Int -> Field (Object String)
dictionary number = dictionaryWith number string ""

dictionaryWith :: forall a r. Int -> Encoder a r -> a -> Field (Object a)
dictionaryWith number codec fallback = collect Dictionary [ member number entry ]
  (Just <<< dictionaryObject <<< map pair <<< ordered)
  (map Array.concat <<< traverse (tagged number entry) <<< Object.toArrayWithKey (\k v -> { key: notNull k, value: notNull v }))
  where
  pair item = { key: fromMaybe "" (toMaybe item.key), value: fromMaybe fallback (toMaybe item.value) }
  entry = message $ (\key value -> { key, value })
    <$> field "key" _.key (optional 1 string)
    <*> field "value" _.value (optional 2 codec)

parseFields :: forall s. Object (Slot s) -> Uint8Array -> ST s (Either String Unit)
parseFields slots bytes = tailRecM go 0
  where
  go start
    | start == Bytes.length bytes = pure (Done (Right unit))
    | otherwise = case varint bytes start of
        Right tag | tag.val >= 8.0 && tag.val <= 4294967295.0 -> do
          let number = Int.floor (tag.val / 8.0)
              wire = Int.floor (tag.val - Int.toNumber number * 8.0)
          case Object.lookup (show number) slots of
            Nothing -> pure (Done (Left ""))
            Just slot -> either (Done <<< Left) Loop <$> slot.accept wire bytes tag.pos
        _ -> pure (Done (Left ""))

message :: forall a. Schema a a -> Message a
message (Schema schema) =
  { wire: 2, nested: true, encode: toNullable <<< map Bytes.concatAll <<< schema.write
  , read: convert block parse
  , decode: toNullable <<< hush <<< parse
  , invalidPath: either identity (const "") <<< parse
  }
  where
  parse bytes = run do
    parser <- schema.setup
    let slots = Object.fromFoldable (map (\slot -> Tuple (show slot.number) slot) parser.slots)
    parseFields slots bytes >>= case _ of
      Left path -> pure (Left path)
      Right _ -> parser.finish
