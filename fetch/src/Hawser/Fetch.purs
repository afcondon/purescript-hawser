-- | Asking a described operation of a server, with the platform's `fetch`.
-- |
-- | ```purescript
-- | ask store Api.getContent { hash } :: Aff (Either Trouble Content)
-- | ```
-- |
-- | Everything about the request (method, path, query, body) and about
-- | reading the answer comes from the `Endpoint`. This module adds only the
-- | sending, a time limit, and one type for everything that is not success.
module Hawser.Fetch
  ( Store
  , Trouble(..)
  , troubleText
  , ask
  ) where

import Prelude

import Data.Either (Either(..))
import Effect (Effect)
import Effect.Aff (Aff, effectCanceler, makeAff)
import Effect.Uncurried (EffectFn1, EffectFn6, mkEffectFn1, runEffectFn6)
import Hawser.Http (Endpoint, call, outcome, target)
import Hawser.Http as Http

-- | Where the server is (`http://localhost:3024`, no slash at the end) and
-- | how long to wait for it.
type Store = { base :: String, timeoutMs :: Int }

-- | Everything that is not the operation's success.
data Trouble
  -- | Not sent: the request breaks a rule of its own description. The tag
  -- | of the rule.
  = NotSent String
  -- | No answer: the server is down, or slower than the time limit.
  | Unreachable String
  -- | A failure the operation declares: its status and body.
  | Failed Int String
  -- | An answer the operation does not declare.
  | Undeclared Int String

derive instance Eq Trouble

troubleText :: Trouble -> String
troubleText = case _ of
  NotSent tag -> "not sent: " <> tag
  Unreachable why -> "no answer: " <> why
  Failed status replied -> "answered " <> show status <> ": " <> replied
  Undeclared status replied -> "an undeclared answer, " <> show status <> ": " <> replied

type Replied = { status :: Int, body :: String }

-- | (url, method, body or "", time limit, on an answer, on none) and gives
-- | back what cancels it.
foreign import exchangeImpl
  :: EffectFn6 String String String Int (EffectFn1 Replied Unit) (EffectFn1 String Unit) (Effect Unit)

ask :: forall request reply. Store -> Endpoint request reply -> request -> Aff (Either Trouble reply)
ask store described request = case call described request of
  Left tag -> pure (Left (NotSent tag))
  Right wire -> makeAff \done -> do
    cancel <- runEffectFn6 exchangeImpl (store.base <> target wire) wire.method wire.body store.timeoutMs
      ( mkEffectFn1 \replied -> done $ Right case outcome described replied.status replied.body of
          Http.Replied value -> Right value
          Http.Failed status said -> Left (Failed status said)
          Http.Undeclared status said -> Left (Undeclared status said)
      )
      (mkEffectFn1 \why -> done (Right (Left (Unreachable why))))
    pure (effectCanceler cancel)
