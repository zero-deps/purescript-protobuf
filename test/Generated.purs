-- Generated from example.proto.
module Test.Generated where

import Prelude (($), (<$>), (<*>), class Eq, class Ord)
import Proto.Message (Encoder, Message, alternative, byteString, choice, enumeration, field, int64, message, optional, required, string)
import Data.Nullable (Nullable, notNull, null)
import Proto.Uint8Array (Uint8Array)

data ReplyStatus = ReplyStatusAccepted | ReplyStatusRejected
derive instance Eq ReplyStatus
derive instance Ord ReplyStatus

enumReplyStatus :: Encoder ReplyStatus ()
enumReplyStatus = enumeration
  [ { number: 1, value: ReplyStatusAccepted }
  , { number: 2, value: ReplyStatusRejected }
  ]

type ReplyError =
  { message :: String
  }

msgReplyError :: Message ReplyError
msgReplyError = message $
  (\message -> { message })
    <$> field "message" _.message (required 1 string)

data ReplyOutcome
  = ReplyResult Uint8Array
  | ReplyError ReplyError

derive instance Eq ReplyOutcome

type Reply =
  { status :: ReplyStatus
  , sequence :: Nullable Number
  , outcome :: ReplyOutcome
  }

msgReply :: Message Reply
msgReply = message $
  (\status sequence outcome -> { status, sequence, outcome })
    <$> field "status" _.status (required 1 enumReplyStatus)
    <*> field "sequence" _.sequence (optional 2 int64)
    <*> field "outcome" _.outcome (choice
      [ alternative "result" 3 byteString ReplyResult (case _ of
        ReplyResult value -> notNull value
        _ -> null)
      , alternative "error" 4 msgReplyError ReplyError (case _ of
        ReplyError value -> notNull value
        _ -> null)
      ])
