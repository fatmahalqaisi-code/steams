module Steams.Config.Config where

emptyText :: String
emptyText = ""

selfAuthor :: String
selfAuthor = "me"

serverDelayMilliseconds :: Number
serverDelayMilliseconds = 1200.0

pulseMilliseconds :: Number
pulseMilliseconds = 250.0

draftGap :: String
draftGap = " "

refusedText :: String
refusedText = "fail"

refusalReason :: String
refusalReason = "the server refused this message"

messageIdPrefix :: String
messageIdPrefix = "message"

acceptedKind :: String
acceptedKind = "accepted"

refusedKind :: String
refusedKind = "refused"

pushedKind :: String
pushedKind = "pushed"

startChat :: String
startChat = "p2p-core"

chatTitlePrefix :: String
chatTitlePrefix = "# "

placeholderPrefix :: String
placeholderPrefix = "Message #"

sendLabel :: String
sendLabel = "Send"

updatingNote :: String
updatingNote = " updating"

authorTextGap :: String
authorTextGap = " "

settledClass :: String
settledClass = "settled"

updatingClass :: String
updatingClass = "updating"

mainTag :: String
mainTag = "main"

headingTag :: String
headingTag = "h1"

orderedListTag :: String
orderedListTag = "ol"

listItemTag :: String
listItemTag = "li"

boldTag :: String
boldTag = "b"

smallTag :: String
smallTag = "small"

boxTag :: String
boxTag = "div"

textInputTag :: String
textInputTag = "input"

buttonTag :: String
buttonTag = "button"

classNameProperty :: String
classNameProperty = "className"

valueProperty :: String
valueProperty = "value"

placeholderProperty :: String
placeholderProperty = "placeholder"

disabledProperty :: String
disabledProperty = "disabled"

clickProperty :: String
clickProperty = "onclick"

inputProperty :: String
inputProperty = "oninput"

opField :: String
opField = "op"

chatField :: String
chatField = "chat"

textField :: String
textField = "text"

kindField :: String
kindField = "kind"

reasonField :: String
reasonField = "reason"

messageField :: String
messageField = "message"

idField :: String
idField = "id"

authorField :: String
authorField = "author"

revField :: String
revField = "rev"
