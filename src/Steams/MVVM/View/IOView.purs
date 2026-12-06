module Steams.MVVM.View.IOView (Node, commitContainer, commit) where

import Prelude (Unit, bind, discard, mempty, pure, unless, ($), (<<<), (>>=))

import Data.Foldable (foldM, for_)
import Effect (Effect)
import Steams.Config.Config as Config
import Steams.MVVM.View.PureView (Attribute(..), Change(..), Html(..), Patch(..), Tag(..))

foreign import data Node :: Type

foreign import data Event :: Type

foreign import body :: Effect Node

foreign import createElement :: String -> Effect Node

foreign import createText :: String -> Effect Node

foreign import appendChild :: Node -> Node -> Effect Unit

foreign import replaceNode :: Node -> Node -> Effect Unit

foreign import removeLastChild :: Node -> Effect Unit

foreign import childAt :: Int -> Node -> Effect Node

foreign import setText :: String -> Node -> Effect Unit

foreign import setProperty :: forall value. String -> value -> Node -> Effect Unit

foreign import clearProperty :: String -> Node -> Effect Unit

foreign import setHandler :: String -> (Event -> Effect Unit) -> Node -> Effect Unit

foreign import eventValue :: Event -> Effect String

foreign import isFocused :: Node -> Effect Boolean

read :: forall message. (message -> Effect Unit) -> Node -> Attribute message -> Effect Unit
read dispatch node (OnClick message) =
  setHandler Config.clickProperty (\_ -> dispatch message) node
read dispatch node (OnInput toMessage) =
  setHandler Config.inputProperty (\event -> eventValue event >>= (dispatch <<< toMessage)) node
read _ _ _ = pure mempty

commitContainer :: Effect Node
commitContainer = do
  container <- createElement Config.boxTag
  page <- body
  appendChild container page
  pure container

commit :: forall message. (message -> Effect Unit) -> Node -> Patch message -> Effect Unit
commit dispatch container (Patch path patchChange) = do
  node <- foldM (\current index -> childAt index current) container path
  change node patchChange
  where
  change :: Node -> Change message -> Effect Unit
  change node (SetText text) = setText text node
  change node (Set attribute) = set node attribute
  change node (Clear attribute) = clear node attribute
  change node (Append html) = do
    child <- create html
    appendChild child node
  change node (Replace html) = do
    replacement <- create html
    replaceNode replacement node
  change node RemoveLast = removeLastChild node

  create :: Html message -> Effect Node
  create (Text content) = createText content
  create (Element tag attributes children) = do
    node <- createElement (tagName tag)
    for_ attributes (set node)
    for_ children $ \child -> do
      childNode <- create child
      appendChild childNode node
    pure node

  set :: Node -> Attribute message -> Effect Unit
  set node (ClassName name) = setProperty Config.classNameProperty name node
  set node (Value text) = do
    focused <- isFocused node
    unless focused (setProperty Config.valueProperty text node)
  set node (Placeholder text) = setProperty Config.placeholderProperty text node
  set node (Disabled flag) = setProperty Config.disabledProperty flag node
  set node handler = read dispatch node handler

  clear :: Node -> Attribute message -> Effect Unit
  clear node (ClassName _) = setProperty Config.classNameProperty Config.emptyText node
  clear node (Value _) = setProperty Config.valueProperty Config.emptyText node
  clear node (Placeholder _) = setProperty Config.placeholderProperty Config.emptyText node
  clear node (Disabled _) = setProperty Config.disabledProperty false node
  clear node (OnClick _) = clearProperty Config.clickProperty node
  clear node (OnInput _) = clearProperty Config.inputProperty node

  tagName :: Tag -> String
  tagName Main = Config.mainTag
  tagName Heading = Config.headingTag
  tagName OrderedList = Config.orderedListTag
  tagName ListItem = Config.listItemTag
  tagName Bold = Config.boldTag
  tagName Small = Config.smallTag
  tagName Box = Config.boxTag
  tagName TextInput = Config.textInputTag
  tagName Button = Config.buttonTag
