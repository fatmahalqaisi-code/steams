module Steams.IO.Model (Transport, fixtures, read, commit) where

import Prelude (Unit, bind, discard, mempty, otherwise, pure, show, unless, ($), (+), (-), (<>), (==))

import Data.Array as Array
import Data.DateTime.Instant (unInstant)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.Number ((%))
import Effect (Effect)
import Effect.Aff (Aff, Milliseconds(..), delay, launchAff_)
import Effect.Class (liftEffect)
import Effect.Now (now)
import Effect.Ref as Ref
import Steams.Constants as Constants
import Steams.Pure.Model (Message(..), OpId(..), Reply(..), Request(..), decodeReply, decodeRequest, encodeReply, encodeRequest)

type Transport = { send :: String -> Aff Unit, listen :: (String -> Effect Unit) -> Effect Unit }

read :: Transport -> (Array Reply -> Effect Unit) -> Effect Unit
read transport handle = do
  queue <- Ref.new []
  armed <- Ref.new false
  let
    pulse :: Aff Unit
    pulse = do
      current <- liftEffect now
      delay (wait (unInstant current))
      liftEffect $ do
        replies <- Ref.read queue
        Ref.write [] queue
        Ref.write false armed
        handle replies

    receive :: String -> Effect Unit
    receive bytes = case decodeReply bytes of
      Just reply -> do
        Ref.modify_ (\replies -> Array.snoc replies reply) queue
        isArmed <- Ref.read armed
        unless isArmed $ do
          Ref.write true armed
          launchAff_ pulse
      Nothing -> pure mempty
  transport.listen receive
  where
  wait :: Milliseconds -> Milliseconds
  wait (Milliseconds elapsed) = Milliseconds (Constants.pulseMilliseconds - elapsed % Constants.pulseMilliseconds)

commit :: Transport -> Request -> Aff Unit
commit transport request = transport.send (encodeRequest request)

fixtures :: Effect Transport
fixtures = do
  receivers <- Ref.new []
  latestRev <- Ref.new 0
  let
    reply :: String -> Effect Unit
    reply bytes = do
      current <- Ref.read receivers
      for_ current (\receive -> receive bytes)

    answer :: Request -> Aff Unit
    answer (Send op@(OpId number) chat text) = do
      delay (Milliseconds Constants.serverDelayMilliseconds)
      rev <- liftEffect (Ref.modify ((+) 1) latestRev)
      liftEffect (reply (encodeReply (respond op number chat text rev)))

    send :: String -> Aff Unit
    send bytes = case decodeRequest bytes of
      Just request -> liftEffect (launchAff_ (answer request))
      Nothing -> pure mempty

    listen :: (String -> Effect Unit) -> Effect Unit
    listen receive = Ref.modify_ (\current -> Array.snoc current receive) receivers
  pure { send, listen }
  where
  respond :: OpId -> Int -> String -> String -> Int -> Reply
  respond op number chat text rev
    | text == Constants.refusedText = Refused op Constants.refusalReason
    | otherwise =
        Accepted op (Message (Constants.messageIdPrefix <> show number) chat Constants.selfAuthor text rev)
