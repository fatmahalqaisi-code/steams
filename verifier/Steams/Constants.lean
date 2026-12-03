import Steams.Layers

namespace Steams.Constants

def ownRoot : String := "Steams"
def appModule : String := "Steams.App"
def constantsModule : String := "Steams.Constants"
def modelModule : String := "Steams.Pure.Model"
def viewModelModule : String := "Steams.Pure.ViewModel"
def viewModule : String := "Steams.Pure.View"
def modelIOModule : String := "Steams.IO.Model"
def viewModelIOModule : String := "Steams.IO.ViewModel"
def viewIOModule : String := "Steams.IO.View"
def moduleSeparator : String := "."

inductive LibraryRoot where
  | argonaut
  | prelude | data | foreignObject
  deriving DecidableEq, Repr

def LibraryRoot.name : LibraryRoot → String
  | .argonaut => "Data.Argonaut"
  | .prelude => "Prelude"
  | .data => "Data"
  | .foreignObject => "Foreign.Object"

def LibraryRoot.lib : LibraryRoot → Lib
  | .argonaut => .codec
  | .prelude | .data | .foreignObject => .pure

def upTo {Item : Type} (fromIndex : Nat → Item) (toIndex : Item → Nat) (last : Item) : List Item :=
  (List.range (toIndex last + 1)).map fromIndex

def LibraryRoot.all : List LibraryRoot :=
  upTo LibraryRoot.ofNat LibraryRoot.ctorIdx .foreignObject

theorem LibraryRoot.in_all (root : LibraryRoot) : root ∈ LibraryRoot.all := by
  cases root <;> decide

inductive AllowedNumber where
  | zero | one
  deriving DecidableEq, Repr

def AllowedNumber.name : AllowedNumber → String
  | .zero => "0"
  | .one => "1"

def AllowedNumber.all : List AllowedNumber :=
  upTo AllowedNumber.ofNat AllowedNumber.ctorIdx .one

theorem AllowedNumber.in_all (number : AllowedNumber) : number ∈ AllowedNumber.all := by
  cases number <;> decide

def isAllowedNumber (token : String) : Bool := AllowedNumber.all.any (·.name == token)

def unknownLibrary : Lib := .effect

def moduleKeyword : String := "module "
def importKeyword : String := "import "
def foreignKeyword : String := "foreign import"
def importListOpen : String := "("
def importAlias : String := "as "
def lineComment : String := "--"
def blockCommentOpen : String := "{-"
def blockCommentClose : String := "-}"
def tripleQuote : String := "\"\"\""
def quote : Char := '"'
def apostrophe : Char := '\''
def backslash : Char := '\\'
def underscore : Char := '_'
def dot : Char := '.'
def space : Char := ' '
def newline : Char := '\n'
def carriageReturn : Char := '\r'
def byteOrderMark : Char := '\uFEFF'
def lineBreak : String := "\n"
def sourceExtension : String := "purs"
def haskellExtension : String := "hs"
def extensionSeparator : String := "."
def anonymousCaseText : String := "case _ of"
def caseKeyword : String := "case "
def ofKeyword : String := " of"
def deriveKeyword : String := "derive "
def unitWord : String := "unit"
def tupleWord : String := "Tuple"
def derivingWord : String := "deriving"
def reverseApplyOperator : String := "#"
def reverseMapOperator : String := "<#>"
def dotComposeText : String := " . "
def unitParenthesesText : String := "()"
def operatorCharacters : String := "!#$%&*+./<=>?@\\^|-~:"
def openParenthesis : Char := '('
def closeParenthesis : Char := ')'
def openBracket : Char := '['
def closeBracket : Char := ']'
def openBrace : Char := '{'
def closeBrace : Char := '}'
def comma : Char := ','
def literalStandIn : Char := 'x'
def firstLine : Nat := 1
def noModuleName : String := ""

def selfTestFlag : String := "--self-test"
def defaultSourceDirectory : String := "../src"
def exitSuccess : UInt32 := 0
def exitFailed : UInt32 := 1
def exitUsage : UInt32 := 2

def layerName : Layer → String
  | .constants => "constants"
  | .model => "pure model"
  | .viewModel => "pure viewmodel"
  | .view => "pure view"
  | .modelIO => "io model"
  | .viewModelIO => "io viewmodel"
  | .viewIO => "io view"
  | .app => "app"

def targetName : Target → String
  | .layer layer => layerName layer
  | .lib .pure => "pure library"
  | .lib .codec => "codec library"
  | .lib .effect => "effect library"

def ruleSetName : RuleSet → String
  | .hspurs => "hspurs"
  | .psonly => "psonly"
  | .hsonly => "hsonly"

def formName : Form → String
  | .anonymousCase => "case _ of"
  | .fieldSection => "_.field"
  | .underscoreSection => "a section with _ like (_ + 1)"
  | .multipleCase => "case a, b of"
  | .deriveInstance => "derive instance"
  | .unitValue => "unit"
  | .tupleType => "Tuple"
  | .reverseApply => "# or <#>"
  | .lambdaArgument => "a lambda argument without ( ) or $"
  | .rawString => "a \"\"\" raw string"
  | .record => "a record { }"
  | .foreignImport => "foreign import"
  | .dotCompose => ". composition"
  | .derivingClause => "deriving"
  | .unitParentheses => "()"

def messageForm (moduleName set form : String) : String :=
  s!"{moduleName} uses {form}, which {set} files may not use"

def usage : String := s!"usage: steams-verify [<purescript src directory> | {selfTestFlag}]"

def messageNoHeader : String := "no module header"

def messageNoLayer (moduleName : String) : String :=
  s!"{moduleName} is in no layer: the modules are {appModule}, {constantsModule}, {modelModule}, {viewModelModule}, {viewModule}, {modelIOModule}, {viewModelIOModule} and {viewIOModule}"

def messageUnplacedImport (moduleName imported : String) : String :=
  s!"{moduleName} imports {imported}, which is in no layer"

def messageForbiddenImport (moduleName layer imported target : String) : String :=
  s!"{moduleName} ({layer}) may not import {imported} ({target})"

def messageOpenImport (moduleName imported : String) : String :=
  s!"{moduleName} imports everything from {imported}: list the names, as in import {imported} (name), or use import {imported} as Name"

def messageForeign (moduleName layer : String) : String :=
  s!"{moduleName} ({layer}) may not use foreign import: only IO modules run JavaScript"

def messageLiteral (moduleName literal : String) : String :=
  s!"{moduleName} has the literal {literal}: name it in {constantsModule}"

def renderViolation (path : String) (line : Nat) (message : String) : String :=
  s!"{path}:{line}: {message}"

def messageNotDirectory (directory : String) : String := s!"{directory} is not a directory\n{usage}"
def messageNoSources (directory : String) : String :=
  s!"no .{sourceExtension} files under {directory}"

def messageSummary (total pure io app : Nat) : String :=
  s!"{total} modules: {pure} pure, {io} io, {app} app"

def messageHolds : String := "architecture holds"
def messageViolationCount (count : Nat) : String := s!"{count} violation(s)"

def messageFixturePassed (path : String) (count : Nat) : String := s!"ok    {path}: {count} violation(s)"
def messageFixtureFailed (path : String) (expected found : Nat) : String :=
  s!"FAIL  {path}: expected {expected}, found {found}"
def messageFixtureDetail (violation : String) : String := s!"        {violation}"
def messageSelfTestPassed : String := "self-test passed"
def messageSelfTestFailed (count : Nat) : String := s!"self-test failed: {count} fixture(s)"

end Steams.Constants
