module Steams.MVVM.Model.IOModel (Transport, fixtures, read, commit) where

import Prelude (Unit, bind, discard, mempty, otherwise, pure, show, unless, ($), (+), (-), (/=), (<>), (==))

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
import Steams.Config.Config as Config
import Steams.MVVM.Model.PureModel (UTuple(..), Message(..), OpId(..), Reply(..), Request(..), decodeReply, decodeRequest, encodeReply, encodeRequest)

type Transport = { send :: String -> Aff Unit, listen :: (String -> Effect Unit) -> Effect (Effect Unit) }

read :: Transport -> (Array Reply -> Effect Unit) -> Effect (Effect Unit)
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
        unless (Array.null replies) (handle replies)

    receive :: String -> Effect Unit
    receive bytes = case decodeReply bytes of
      Just reply -> do
        Ref.modify_ (\replies -> Array.snoc replies reply) queue
        isArmed <- Ref.read armed
        unless isArmed $ do
          Ref.write true armed
          launchAff_ pulse
      Nothing -> pure mempty
  stop <- transport.listen receive
  pure $ do
    stop
    Ref.write [] queue
  where
  wait :: Milliseconds -> Milliseconds
  wait (Milliseconds elapsed) = Milliseconds (Config.pulseMilliseconds - elapsed % Config.pulseMilliseconds)

commit :: Transport -> Request -> Aff Unit
commit transport request = transport.send (encodeRequest request)

fixtures :: Effect Transport
fixtures = do
  receivers <- Ref.new []
  latestId <- Ref.new 0
  latestRev <- Ref.new 0
  let
    reply :: String -> Effect Unit
    reply bytes = do
      current <- Ref.read receivers
      for_ current (\(UTuple _ receive) -> receive bytes)

    answer :: Request -> Aff Unit
    answer (Send op@(OpId number) chat text) = do
      delay (Milliseconds Config.serverDelayMilliseconds)
      rev <- liftEffect (Ref.modify ((+) 1) latestRev)
      liftEffect (reply (encodeReply (respond op number chat text rev)))

    send :: String -> Aff Unit
    send bytes = case decodeRequest bytes of
      Just request -> liftEffect (launchAff_ (answer request))
      Nothing -> pure mempty

    listen :: (String -> Effect Unit) -> Effect (Effect Unit)
    listen receive = do
      id <- Ref.modify ((+) 1) latestId
      Ref.modify_ (\current -> Array.snoc current (UTuple id receive)) receivers
      pure (Ref.modify_ (Array.filter (\(UTuple other _) -> other /= id)) receivers)
  pure { send, listen }
  where
  respond :: OpId -> Int -> String -> String -> Int -> Reply
  respond op number chat text rev
    | text == Config.refusedText = Refused op Config.refusalReason
    | otherwise =
        Accepted op (Message (Config.messageIdPrefix <> show number) chat Config.selfAuthor text rev)
