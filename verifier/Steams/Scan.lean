import Steams.Layers
import Steams.Constants

namespace Steams

open Constants

def charactersToString (characters : List Char) : String :=
  String.join (characters.map Char.toString)

def isIdentifierCharacter (character : Char) : Bool :=
  character.isAlphanum || character == underscore || character == apostrophe

def isNameCharacter (character : Char) : Bool := isIdentifierCharacter character || character == dot

def isNumberCharacter (character : Char) : Bool :=
  character.isAlphanum || character == dot || character == underscore

def startsWith (characters : List Char) (namePrefix : String) : Bool :=
  namePrefix.toList.isPrefixOf characters

def hasPrefix (moduleName namePrefix : String) : Bool :=
  moduleName == namePrefix || (namePrefix ++ moduleSeparator).toList.isPrefixOf moduleName.toList

def ownName (moduleName : String) : Bool := hasPrefix moduleName ownRoot

def isConstantsModule (moduleName : String) : Bool := moduleName == constantsModule

def classifyOwn (moduleName : String) : Option Layer :=
  if moduleName == appModule then some .app
  else if moduleName == constantsModule then some .constants
  else if moduleName == modelModule then some .model
  else if moduleName == viewModelModule then some .viewModel
  else if moduleName == viewModule then some .view
  else if moduleName == modelIOModule then some .modelIO
  else if moduleName == viewModelIOModule then some .viewModelIO
  else if moduleName == viewIOModule then some .viewIO
  else none

def longer (best : Option LibraryRoot) (root : LibraryRoot) : Option LibraryRoot :=
  match best with
  | some current => if current.name.length < root.name.length then some root else best
  | none => some root

def classifyLibrary (moduleName : String) : Lib :=
  match (LibraryRoot.all.filter (fun root => hasPrefix moduleName root.name)).foldl longer none with
  | some root => root.lib
  | none => unknownLibrary

def target (moduleName : String) : Option Target :=
  if ownName moduleName then (classifyOwn moduleName).map .layer
  else some (.lib (classifyLibrary moduleName))

def newlines (characters : List Char) : Nat := (characters.filter (· == newline)).length

partial def readQuoted (close : Char) : List Char → List Char → List Char × List Char
  | [], collected => (collected.reverse, [])
  | character :: rest, collected =>
    if character == backslash then
      match rest with
      | escaped :: remaining => readQuoted close remaining (escaped :: character :: collected)
      | [] => (collected.reverse, [])
    else if character == close then (collected.reverse, rest)
    else readQuoted close rest (character :: collected)

partial def readRaw : List Char → List Char → List Char × List Char
  | [], collected => (collected.reverse, [])
  | characters@(character :: rest), collected =>
    if startsWith characters tripleQuote then (collected.reverse, characters.drop tripleQuote.length)
    else readRaw rest (character :: collected)

structure Literal where
  line : Nat
  text : String

partial def literalsGo : List Char → Nat → Char → Nat → Array Literal → Array Literal
  | [], _, _, _, collected => collected
  | characters@(character :: rest), line, previous, depth, collected =>
    if character == newline then literalsGo rest (line + 1) character depth collected
    else if depth > 0 then
      if startsWith characters blockCommentClose then
        literalsGo (characters.drop blockCommentClose.length) line space (depth - 1) collected
      else if startsWith characters blockCommentOpen then
        literalsGo (characters.drop blockCommentOpen.length) line space (depth + 1) collected
      else literalsGo rest line character depth collected
    else if startsWith characters blockCommentOpen then
      literalsGo (characters.drop blockCommentOpen.length) line space (depth + 1) collected
    else if startsWith characters lineComment then
      literalsGo (characters.dropWhile (· != newline)) line space depth collected
    else if startsWith characters tripleQuote then
      let (body, after) := readRaw (characters.drop tripleQuote.length) []
      let found := tripleQuote ++ charactersToString body ++ tripleQuote
      literalsGo after (line + newlines body) quote depth (collected.push ⟨line, found⟩)
    else if character == quote then
      let (body, after) := readQuoted quote rest []
      let found := charactersToString (quote :: body ++ [quote])
      literalsGo after (line + newlines body) quote depth (collected.push ⟨line, found⟩)
    else if character == apostrophe && !isIdentifierCharacter previous then
      let (body, after) := readQuoted apostrophe rest []
      let found := charactersToString (apostrophe :: body ++ [apostrophe])
      literalsGo after line apostrophe depth (collected.push ⟨line, found⟩)
    else if character.isDigit && !isIdentifierCharacter previous then
      let digits := characters.takeWhile isNumberCharacter
      let next :=
        if isAllowedNumber (charactersToString digits) then collected
        else collected.push ⟨line, charactersToString digits⟩
      literalsGo (characters.drop digits.length) line space depth next
    else literalsGo rest line character depth collected

def literals (text : String) : List Literal :=
  (literalsGo (text.toList.filter (· != carriageReturn)) firstLine newline 0 #[]).toList

def isOperatorCharacter (character : Char) : Bool := operatorCharacters.toList.contains character

def standIn (collected : Array Char) (body : List Char) : Array Char :=
  (collected.push literalStandIn) ++ (List.replicate (newlines body) newline).toArray

partial def codeGo : List Char → Char → Nat → Array Char → Array Char
  | [], _, _, collected => collected
  | characters@(character :: rest), previous, depth, collected =>
    if character == newline then codeGo rest character depth (collected.push character)
    else if depth > 0 then
      if startsWith characters blockCommentClose then
        codeGo (characters.drop blockCommentClose.length) space (depth - 1) collected
      else if startsWith characters blockCommentOpen then
        codeGo (characters.drop blockCommentOpen.length) space (depth + 1) collected
      else codeGo rest character depth collected
    else if startsWith characters blockCommentOpen then
      codeGo (characters.drop blockCommentOpen.length) space (depth + 1) collected
    else if startsWith characters lineComment then
      codeGo (characters.dropWhile (· != newline)) space depth collected
    else if startsWith characters tripleQuote then
      let (body, after) := readRaw (characters.drop tripleQuote.length) []
      codeGo after literalStandIn depth (standIn collected body)
    else if character == quote then
      let (body, after) := readQuoted quote rest []
      codeGo after literalStandIn depth (standIn collected body)
    else if character == apostrophe && !isIdentifierCharacter previous then
      let (body, after) := readQuoted apostrophe rest []
      codeGo after literalStandIn depth (standIn collected body)
    else codeGo rest character depth (collected.push character)

def codeLines (text : String) : List (List Char) :=
  let code := codeGo (text.toList.filter (· != carriageReturn)) newline 0 #[]
  ((charactersToString code.toList).splitOn lineBreak).map String.toList

def containsText : List Char → List Char → Bool
  | [], pattern => pattern.isEmpty
  | characters@(_ :: rest), pattern => pattern.isPrefixOf characters || containsText rest pattern

def afterText : List Char → List Char → Option (List Char)
  | [], _ => none
  | characters@(_ :: rest), pattern =>
    if pattern.isPrefixOf characters then some (characters.drop pattern.length) else afterText rest pattern

def beforeText : List Char → List Char → List Char
  | [], _ => []
  | characters@(character :: rest), pattern =>
    if pattern.isPrefixOf characters then [] else character :: beforeText rest pattern

def addWord (current : List Char) (collected : List String) : List String :=
  if current.isEmpty then collected else charactersToString current.reverse :: collected

def splitWords (keep : Char → Bool) : List Char → List Char → List String → List String
  | [], current, collected => (addWord current collected).reverse
  | character :: rest, current, collected =>
    if keep character then splitWords keep rest (character :: current) collected
    else splitWords keep rest [] (addWord current collected)

partial def hasFieldSection : Char → List Char → Bool
  | previous, first :: second :: third :: rest =>
    (first == underscore && second == dot && third.isLower && !isIdentifierCharacter previous) ||
      hasFieldSection first (second :: third :: rest)
  | _, _ => false

partial def hasUnderscoreSection : List Char → Bool
  | first :: second :: third :: fourth :: rest =>
    (first == openParenthesis && second == underscore && third == space && isOperatorCharacter fourth) ||
      (isOperatorCharacter first && second == space && third == underscore && fourth == closeParenthesis) ||
      hasUnderscoreSection (second :: third :: fourth :: rest)
  | _ => false

def endsArgument (previous : Char) : Bool :=
  isIdentifierCharacter previous || previous == closeParenthesis || previous == closeBracket

def hasLambdaArgument : Option Char → List Char → Bool
  | _, [] => false
  | last, character :: rest =>
    let afterArgument := match last with
      | some previous => endsArgument previous
      | none => false
    (character == backslash && afterArgument) ||
      hasLambdaArgument (if character == space then last else some character) rest

def opens (character : Char) : Bool :=
  character == openParenthesis || character == openBracket || character == openBrace

def closes (character : Char) : Bool :=
  character == closeParenthesis || character == closeBracket || character == closeBrace

def hasTopLevelComma : Nat → List Char → Bool
  | _, [] => false
  | depth, character :: rest =>
    (character == comma && depth == 0) ||
      hasTopLevelComma (if opens character then depth + 1 else if closes character then depth - 1 else depth) rest

def hasMultipleCase (line : List Char) : Bool :=
  match afterText line caseKeyword.toList with
  | some rest => hasTopLevelComma 0 (beforeText rest ofKeyword.toList)
  | none => false

def formsOn (line : List Char) : List Form :=
  let words := splitWords isIdentifierCharacter line [] []
  let operators := splitWords isOperatorCharacter line [] []
  let found : List (Bool × Form) := [
    (containsText line anonymousCaseText.toList, .anonymousCase),
    (hasFieldSection space line, .fieldSection),
    (hasUnderscoreSection line, .underscoreSection),
    (hasMultipleCase line, .multipleCase),
    (startsWith (line.dropWhile (· == space)) deriveKeyword, .deriveInstance),
    (words.contains unitWord, .unitValue),
    (words.contains tupleWord, .tupleType),
    (operators.contains reverseApplyOperator || operators.contains reverseMapOperator, .reverseApply),
    (hasLambdaArgument none line, .lambdaArgument),
    (line.contains openBrace, .record),
    (startsWith line foreignKeyword, .foreignImport),
    (containsText line dotComposeText.toList, .dotCompose),
    (words.contains derivingWord, .derivingClause),
    (containsText line unitParenthesesText.toList, .unitParentheses)]
  (found.filter (·.1)).map (·.2)

def formsIn (text : String) (found : List Literal) : List (Nat × Form) :=
  let numbered := (codeLines text).foldl
    (fun (state : Nat × List (Nat × Form)) line =>
      (state.1 + 1, state.2 ++ (formsOn line).map fun form => (state.1, form)))
    (firstLine, [])
  let raw := (found.filter fun literal => literal.text.startsWith tripleQuote).map
    fun literal => (literal.line, Form.rawString)
  numbered.2 ++ raw

structure Source where
  path : String
  name : String
  imports : List (Nat × String)
  foreignAt : List Nat
  literals : List Literal
  openImports : List (Nat × String)
  forms : List (Nat × Form)

def moduleAfter (characters : List Char) (keyword : String) : String :=
  charactersToString
    (((characters.drop keyword.length).dropWhile (· == space)).takeWhile isNameCharacter)

def namesImport (characters : List Char) : Bool :=
  startsWith characters importListOpen || startsWith characters importAlias

def importIsExplicit (line next : List Char) : Bool :=
  let afterName :=
    (((line.drop importKeyword.length).dropWhile (· == space)).dropWhile isNameCharacter).dropWhile
      (· == space)
  if afterName.isEmpty then namesImport (next.dropWhile (· == space)) else namesImport afterName

def withoutByteOrderMark (text : String) : String :=
  match text.toList with
  | first :: rest => if first == byteOrderMark then charactersToString rest else text
  | [] => text

def parse (path original : String) : Source := Id.run do
  let text := withoutByteOrderMark original
  let mut name := noModuleName
  let mut imports : List (Nat × String) := []
  let mut foreignAt : List Nat := []
  let mut openImports : List (Nat × String) := []
  let mut lineNumber := 0
  let lines := (text.splitOn lineBreak).map fun line => line.toList.filter (· != carriageReturn)
  for (characters, next) in lines.zip (lines.drop 1 ++ [[]]) do
    lineNumber := lineNumber + 1
    if name.isEmpty && startsWith characters moduleKeyword then
      name := moduleAfter characters moduleKeyword
    else if startsWith characters importKeyword then
      let imported := moduleAfter characters importKeyword
      imports := imports ++ [(lineNumber, imported)]
      unless importIsExplicit characters next do
        openImports := openImports ++ [(lineNumber, imported)]
    else if startsWith characters foreignKeyword then
      foreignAt := foreignAt ++ [lineNumber]
  let found := literals text
  return { path, name, imports, foreignAt, literals := found, openImports, forms := formsIn text found }

structure Violation where
  path : String
  line : Nat
  message : String

def Violation.render (violation : Violation) : String :=
  renderViolation violation.path violation.line violation.message

def isHaskellPath (path : String) : Bool := path.endsWith (extensionSeparator ++ haskellExtension)

def formViolations (source : Source) (set : RuleSet) : List Violation :=
  source.forms.filterMap fun (lineNumber, form) =>
    if permits set form then none
    else some ⟨source.path, lineNumber, messageForm source.name (ruleSetName set) (formName form)⟩

def checkSource (source : Source) : List Violation :=
  if isHaskellPath source.path then formViolations source .hsonly else
  if source.name.isEmpty then [⟨source.path, firstLine, messageNoHeader⟩] else
  match (if ownName source.name then classifyOwn source.name else none) with
  | none => [⟨source.path, firstLine, messageNoLayer source.name⟩]
  | some layer =>
    let imports : List Violation := source.imports.filterMap fun (lineNumber, imported) =>
      match target imported with
      | none => some ⟨source.path, lineNumber, messageUnplacedImport source.name imported⟩
      | some found =>
        if allowed layer found then none
        else some ⟨source.path, lineNumber,
          messageForbiddenImport source.name (layerName layer) imported (targetName found)⟩
    let ffi : List Violation :=
      if layer == .app then
        source.foreignAt.map fun lineNumber =>
          ⟨source.path, lineNumber, messageForeign source.name (layerName layer)⟩
      else []
    let magic : List Violation :=
      if isConstantsModule source.name then []
      else source.literals.map fun literal =>
        ⟨source.path, literal.line, messageLiteral source.name literal.text⟩
    let unnamed : List Violation :=
      source.openImports.map fun (lineNumber, imported) =>
        ⟨source.path, lineNumber, messageOpenImport source.name imported⟩
    let syntaxRules := formViolations source (if layer.isPure then .hspurs else .psonly)
    imports ++ unnamed ++ ffi ++ magic ++ syntaxRules

def checkAll (sources : List Source) : List Violation := sources.flatMap checkSource

def scanDirectory (directory : System.FilePath) : IO (List Source) := do
  let files ← directory.walkDir
  let purs := files.toList.filter fun file =>
    file.extension == some sourceExtension || file.extension == some haskellExtension
  purs.mapM fun file => do
    let text ← IO.FS.readFile file
    pure (parse file.toString text)

end Steams
