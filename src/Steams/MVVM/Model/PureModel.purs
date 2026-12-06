module Steams.MVVM.Model.PureModel
  ( UTuple(..)
  , OpId(..)
  , ChatId
  , Rev
  , Message(..)
  , Request(..)
  , Reply(..)
  , State(..)
  , initial
  , decide
  , encodeRequest
  , encodeReply
  , decodeRequest
  , decodeReply
  ) where

import Prelude (bind, otherwise, pure, ($), (==), (>=), (>>=))

import Data.Argonaut.Core (Json, fromObject, stringify)
import Data.Argonaut.Decode (decodeJson, parseJson)
import Data.Argonaut.Decode.Combinators (getField)
import Data.Argonaut.Decode.Error (JsonDecodeError)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Either (Either, hush)
import Data.Maybe (Maybe(..), fromMaybe)
import Foreign.Object (Object)
import Foreign.Object as Object
import Steams.Config.Config as Config

data UTuple a b = UTuple a b

newtype OpId = OpId Int

type ChatId = String
type Rev = Int

data Message = Message String ChatId String String Rev

data Request = Send OpId ChatId String

data Reply
  = Accepted OpId Message
  | Refused OpId String
  | Pushed Message

data State = State (Array Message)

initial :: State
initial = State []

decide :: Reply -> State -> State
decide reply (State store) = case reply of
  Accepted _ message -> State (keep message store)
  Refused _ _ -> State store
  Pushed message -> State (keep message store)
  where
  keep :: Message -> Array Message -> Array Message
  keep message@(Message id _ _ _ rev) messages =
    case Array.findIndex (\(Message existing _ _ _ _) -> existing == id) messages of
      Nothing -> Array.snoc messages message
      Just index -> case Array.index messages index of
        Just (Message _ _ _ _ existingRev) | existingRev >= rev -> messages
        _ -> fromMaybe messages (Array.updateAt index message messages)

encodeRequest :: Request -> String
encodeRequest (Send (OpId op) chat text) =
  stringify $ fromObject $
    Object.insert Config.opField (encodeJson op) $
    Object.insert Config.chatField (encodeJson chat) $
    Object.insert Config.textField (encodeJson text) Object.empty

encodeReply :: Reply -> String
encodeReply answer = stringify (fromObject (format answer))
  where
  format :: Reply -> Object Json
  format (Accepted (OpId op) message) =
    Object.insert Config.kindField (encodeJson Config.acceptedKind) $
    Object.insert Config.opField (encodeJson op) $
    Object.insert Config.messageField (encodeMessage message) Object.empty
  format (Refused (OpId op) reason) =
    Object.insert Config.kindField (encodeJson Config.refusedKind) $
    Object.insert Config.opField (encodeJson op) $
    Object.insert Config.reasonField (encodeJson reason) Object.empty
  format (Pushed message) =
    Object.insert Config.kindField (encodeJson Config.pushedKind) $
    Object.insert Config.messageField (encodeMessage message) Object.empty

  encodeMessage :: Message -> Json
  encodeMessage (Message id chat author text rev) =
    fromObject $
      Object.insert Config.idField (encodeJson id) $
      Object.insert Config.chatField (encodeJson chat) $
      Object.insert Config.authorField (encodeJson author) $
      Object.insert Config.textField (encodeJson text) $
      Object.insert Config.revField (encodeJson rev) Object.empty

decodeRequest :: String -> Maybe Request
decodeRequest text = hush $ do
  object <- parseJson text >>= decodeJson
  op <- getField object Config.opField
  chat <- getField object Config.chatField
  body <- getField object Config.textField
  pure (Send (OpId op) chat body)

decodeReply :: String -> Maybe Reply
decodeReply text = do
  object <- hush (parseJson text >>= decodeJson)
  kind <- hush (getField object Config.kindField)
  decodeKind kind object
  where
  decodeKind :: String -> Object Json -> Maybe Reply
  decodeKind kind object
    | kind == Config.acceptedKind = hush $ do
        op <- getField object Config.opField
        message <- getField object Config.messageField >>= decodeMessage
        pure (Accepted (OpId op) message)
    | kind == Config.refusedKind = hush $ do
        op <- getField object Config.opField
        reason <- getField object Config.reasonField
        pure (Refused (OpId op) reason)
    | kind == Config.pushedKind = hush $ do
        message <- getField object Config.messageField >>= decodeMessage
        pure (Pushed message)
    | otherwise = Nothing

  decodeMessage :: Object Json -> Either JsonDecodeError Message
  decodeMessage object = do
    id <- getField object Config.idField
    chat <- getField object Config.chatField
    author <- getField object Config.authorField
    body <- getField object Config.textField
    rev <- getField object Config.revField
    pure (Message id chat author body rev)
