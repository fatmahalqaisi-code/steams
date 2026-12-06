module Steams.MVVM.ViewModel.PureViewModel
  ( Sync(..)
  , Line(..)
  , Screen(..)
  , Intent(..)
  , State
  , Input(..)
  , initial
  , decide
  , encodeScreen
  ) where

import Prelude (map, not, otherwise, (+), (/=), (<>), (==))

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String as String
import Steams.Config.Config as Config
import Steams.MVVM.Model.PureModel (UTuple(..), Message(..), OpId(..), Reply(..))
import Steams.MVVM.Model.PureModel as PureModel

data Sync = Settled | Updating

data Line = Line String String Sync

data Screen = Screen String (Array Line) String Boolean

data Intent
  = Type String
  | Send

data Pending = Pending Int String String

data State = State (Array Pending) Int String String

data Input = FromView Intent | FromModel Reply

initial :: State
initial = State [] 0 Config.startChat Config.emptyText

decide :: Input -> State -> UTuple (Array PureModel.Request) State
decide input state@(State pending nextOp chat draft) = case input of
  FromView (Type text) -> UTuple [] (State pending nextOp chat text)
  FromView Send
    | blank draft -> UTuple [] state
    | otherwise ->
        UTuple [ PureModel.Send (OpId nextOp) chat draft ]
          (State (Array.snoc pending (Pending nextOp chat draft)) (nextOp + 1) chat Config.emptyText)
  FromModel (Accepted (OpId op) _) -> UTuple [] (State (forget op) nextOp chat draft)
  FromModel (Refused (OpId op) _) ->
    case Array.find (\(Pending pendingOp _ _) -> pendingOp == op) pending of
      Just (Pending _ _ text) -> UTuple [] (State (forget op) nextOp chat (restore text))
      Nothing -> UTuple [] state
  FromModel (Pushed _) -> UTuple [] state
  where
  forget op = Array.filter (\(Pending pendingOp _ _) -> pendingOp /= op) pending

  restore text
    | blank draft = text
    | otherwise = text <> Config.draftGap <> draft

  blank text = String.null (String.trim text)

encodeScreen :: PureModel.State -> State -> Screen
encodeScreen (PureModel.State store) (State pending _ chat draft) =
  Screen chat lines draft (not (String.null (String.trim draft)))
  where
  lines =
    map settled (Array.sortWith (\(Message _ _ _ _ rev) -> rev) (Array.filter (\(Message _ messageChat _ _ _) -> messageChat == chat) store))
      <> map proposed (Array.filter (\(Pending _ pendingChat _) -> pendingChat == chat) pending)

  settled (Message _ _ author text _) = Line author text Settled

  proposed (Pending _ _ text) = Line Config.selfAuthor text Updating
