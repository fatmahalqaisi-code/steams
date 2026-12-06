module Steams.MVVM.View.PureView
  ( Html(..)
  , Tag(..)
  , Attribute(..)
  , Change(..)
  , Patch(..)
  , decide
  , encodePatches
  ) where

import Prelude (map, not, otherwise, (<>), (==))

import Data.Array as Array
import Data.Foldable (any)
import Data.Maybe (Maybe(..))
import Steams.Config.Config as Config
import Steams.MVVM.ViewModel.PureViewModel (Intent(..), Line(..), Screen(..), Sync(..))

data Tag
  = Main
  | Heading
  | OrderedList
  | ListItem
  | Bold
  | Small
  | Box
  | TextInput
  | Button

data Attribute message
  = ClassName String
  | Value String
  | Placeholder String
  | Disabled Boolean
  | OnClick message
  | OnInput (String -> message)

data Html message
  = Element Tag (Array (Attribute message)) (Array (Html message))
  | Text String

data Change message
  = SetText String
  | Set (Attribute message)
  | Clear (Attribute message)
  | Append (Html message)
  | Replace (Html message)
  | RemoveLast

data Patch message = Patch (Array Int) (Change message)

decide :: Screen -> Html Intent
decide (Screen chat lines draft canSend) =
  Element Main []
    [ Element Heading [] [ Text (Config.chatTitlePrefix <> chat) ]
    , Element OrderedList [] (map line lines)
    , Element Box []
        [ Element TextInput
            [ Value draft
            , Placeholder (Config.placeholderPrefix <> chat)
            , OnInput Type
            ]
            []
        , Element Button [ Disabled (not canSend), OnClick Send ] [ Text Config.sendLabel ]
        ]
    ]
  where
  line :: Line -> Html Intent
  line (Line author text sync) =
    Element ListItem [ ClassName (className sync) ]
      ( [ Element Bold [] [ Text author ]
        , Text (Config.authorTextGap <> text)
        ]
          <> status sync
      )

  className Settled = Config.settledClass
  className Updating = Config.updatingClass

  status Updating = [ Element Small [] [ Text Config.updatingNote ] ]
  status Settled = []

encodePatches :: forall message. Maybe (Html message) -> Html message -> Array (Patch message)
encodePatches Nothing next = [ Patch [] (Append next) ]
encodePatches (Just previous) next = changes [ 0 ] previous next
  where
  changes :: Array Int -> Html message -> Html message -> Array (Patch message)
  changes path (Text before) (Text after)
    | before == after = []
    | otherwise = [ Patch path (SetText after) ]
  changes path (Element oldTag oldAttributes oldChildren) (Element newTag newAttributes newChildren)
    | sameTag oldTag newTag =
        map (\attribute -> Patch path (Clear attribute)) (Array.filter (dropped newAttributes) oldAttributes)
          <> map (\attribute -> Patch path (Set attribute)) newAttributes
          <> Array.concat (Array.mapWithIndex (child path oldChildren) newChildren)
          <> map (\_ -> Patch path RemoveLast) (Array.drop (Array.length newChildren) oldChildren)
  changes path _ after = [ Patch path (Replace after) ]

  child :: Array Int -> Array (Html message) -> Int -> Html message -> Array (Patch message)
  child path oldChildren index after = case Array.index oldChildren index of
    Just before -> changes (Array.snoc path index) before after
    Nothing -> [ Patch path (Append after) ]

  dropped :: Array (Attribute message) -> Attribute message -> Boolean
  dropped newAttributes attribute = not (any (sameKind attribute) newAttributes)

  sameKind :: Attribute message -> Attribute message -> Boolean
  sameKind (ClassName _) (ClassName _) = true
  sameKind (Value _) (Value _) = true
  sameKind (Placeholder _) (Placeholder _) = true
  sameKind (Disabled _) (Disabled _) = true
  sameKind (OnClick _) (OnClick _) = true
  sameKind (OnInput _) (OnInput _) = true
  sameKind _ _ = false

  sameTag :: Tag -> Tag -> Boolean
  sameTag Main Main = true
  sameTag Heading Heading = true
  sameTag OrderedList OrderedList = true
  sameTag ListItem ListItem = true
  sameTag Bold Bold = true
  sameTag Small Small = true
  sameTag Box Box = true
  sameTag TextInput TextInput = true
  sameTag Button Button = true
  sameTag _ _ = false
