import Steams.Protocol

namespace Steams.Fixtures

def sources : List (String × String × Nat) := [
  ("good/View.purs",
    "module Steams.Pure.View where\nimport Prelude (map)\nimport Steams.Constants as Constants\n" ++
    "import Steams.Pure.ViewModel (Screen, Intent(..))\n", 0),
  ("bad/View.purs",
    "module Steams.Pure.View where\nimport Steams.Pure.Model (Event)\nimport Halogen as Halogen\n" ++
    "import Effect (Effect)\n", 3),
  ("bad/ViewPage.purs",
    "module Steams.Pure.View where\nimport Steams.IO.View (Node)\n", 1),
  ("good/ViewModel.purs",
    "module Steams.Pure.ViewModel where\nimport Prelude (map)\nimport Data.Map as Map\n" ++
    "import Steams.Pure.Model\n  (Command)\n", 0),
  ("bad/ViewModel.purs",
    "module Steams.Pure.ViewModel where\nimport Effect.Aff (Aff)\nimport Data.Argonaut.Core (Json)\n" ++
    "import Steams.Pure.View (Html)\nforeign import now :: Number\n", 4),
  ("good/Model.purs",
    "module Steams.Pure.Model where\nimport Data.Argonaut.Decode (decodeJson)\nimport Steams.Constants as Constants\n", 0),
  ("bad/Model.purs",
    "module Steams.Pure.Model where\nimport Effect (Effect)\nimport Steams.IO.Model (read)\n" ++
    "import Steams.Pure.ViewModel (State)\nforeign import now :: Number\n", 4),
  ("good/ModelIO.purs",
    "module Steams.IO.Model where\nimport Prelude (pure)\nimport Effect.Aff (Aff)\nimport Effect.Ref as Ref\n" ++
    "import Data.Argonaut.Core (Json)\nimport Steams.Pure.Model (Input(..))\n" ++
    "foreign import open :: String -> Effect Unit\n", 0),
  ("bad/ModelIO.purs",
    "module Steams.IO.Model where\nimport Steams.Pure.ViewModel (Screen)\n" ++
    "import Steams.Pure.View (Html)\nimport Steams.IO.ViewModel (readEvent)\n", 3),
  ("good/ViewModelIO.purs",
    "module Steams.IO.ViewModel where\nimport Effect.Aff (launchAff_)\n" ++
    "import Steams.Pure.Model (Command)\nimport Steams.Pure.ViewModel (Input(..))\n", 0),
  ("bad/ViewModelIO.purs",
    "module Steams.IO.ViewModel where\nimport Steams.IO.Model (read)\nimport Steams.Pure.View (Html)\n", 2),
  ("good/ViewIO.purs",
    "module Steams.IO.View where\nimport Effect (Effect)\nimport Steams.Pure.View (Patch)\n" ++
    "foreign import body :: Effect Node\n", 0),
  ("bad/ViewIO.purs",
    "module Steams.IO.View where\nimport Steams.Pure.ViewModel (State)\nimport Steams.Pure.Model (Event)\n", 2),
  ("good/App.purs",
    "module Steams.App where\nimport Steams.IO.Model as ModelIO\nimport Steams.Pure.ViewModel as ViewModel\n", 0),
  ("good/Constants.purs",
    "module Steams.Constants where\nsend = \"Send\"\nwait = 1200.0\n", 0),
  ("bad/ConstantsRawString.purs",
    "module Steams.Constants where\nraw = \"\"\"a\nb\"\"\"\n", 1),
  ("bad/HspursPureScriptForms.purs",
    "module Steams.Pure.Model where\nimport Prelude (map)\nkeep = case _ of\nrev = map _.rev\n" ++
    "next = (_ + 1)\nboth = case a, b of\nderive instance eqOpId :: Eq OpId\nnothing = pure unit\n" ++
    "pair = Tuple a b\nflipped = x # f\nloop = for_ xs \\x -> x\nstate = { draft: a }\n", 10),
  ("bad/HspursHaskellForms.purs",
    "module Steams.Pure.View where\nview = decide . encode\ndata Tag = Main deriving Eq\nnothing = ()\n", 3),
  ("good/Hspurs.purs",
    "module Steams.Pure.ViewModel where\nimport Prelude (map, (<<<))\ndata UTuple a b = UTuple a b\n" ++
    "next = map ((+) 1) <<< decide\nnothing = pure mempty\nloop = for_ xs (\\x -> x)\n" ++
    "later = for_ xs $ \\x -> x\nkeep (Failed _) = true\n", 0),
  ("good/Psonly.purs",
    "module Steams.IO.View where\nimport Effect (Effect)\ncommit = { path: a }\n" ++
    "foreign import body :: Effect Node\n", 0),
  ("bad/Psonly.purs",
    "module Steams.IO.ViewModel where\ncommit = case _ of\nread = pure unit\n", 2),
  ("bad/AppForeign.purs",
    "module Steams.App where\nforeign import now :: Number\n", 1),
  ("good/Server.hs",
    "module Server where\nimport Data.List (sortOn)\ndata Tag = Main deriving Eq\n" ++
    "state = State { draft = a }\nrun = decide . encode\nnothing = pure ()\n" ++
    "foreign import ccall sin :: Double -> Double\n", 0),
  ("bad/Server.hs",
    "module Server where\nnext = case _ of\nloop = for_ xs \\x -> x\npair = Tuple a b\n", 3),
  ("bad/Constants.purs",
    "module Steams.Constants where\nimport Steams.Pure.Model (Message)\n", 1),
  ("bad/ExtraFile.purs", "module Steams.Pure.Model.Api where\n", 1),
  ("bad/Stray.purs", "module Steams.Util where\nimport Prelude\n", 1),
  ("bad/ViewText.purs",
    "module Steams.Pure.View where\nimport Steams.Constants as Constants\nroot = Text \"Send\"\n", 1),
  ("bad/ModelDelay.purs",
    "module Steams.IO.Model where\nwait = 1200.0 -- \"commented\"\n{- 42 {- \"nested\" -} -}\n" ++
    "first = 0\nnext = n + 1\nempty = \"\"\nname' = x1\nquoted = 'q'\n", 3),
  ("good/ByteOrderMark.purs",
    "\uFEFFmodule Steams.Pure.View where\nimport Prelude (map)\nimport Steams.Pure.ViewModel (Screen)\n", 0),
  ("bad/OpenImport.purs",
    "module Steams.Pure.View where\nimport Prelude\nimport Steams.Pure.ViewModel\n  (Screen)\n" ++
    "import Steams.Constants\n  as Constants\nimport Data.Maybe hiding (Maybe)\n", 2)]

open Steams.Protocol

def run (inputs : List App.Input) : App := inputs.foldl (fun state input => (App.decide input state).2) (App.initial 1)

def lines (inputs : List App.Input) : List Line := (encodeScreen (run inputs).model (run inputs).viewModel).lines

def typed (text : Text) : List App.Input := [.inr (.fromView (.type text)), .inr (.fromView .send)]

def message (id rev : Nat) (text : Text) : Message := ⟨id, 1, 2, text, rev⟩

example : lines (typed [5]) = [⟨selfAuthor, [5], .updating⟩] := by decide
example : lines [.inr (.fromView .send)] = [] := by decide
example : ((App.decide (.inr (.fromView .send)) (App.initial 1)).1.filter Sum.isLeft) = [] := by decide
example : (App.decide (.inr (.fromView .send)) (run [.inr (.fromView (.type [5]))])).1 =
    [.inl ⟨0, 1, [5]⟩, .inr ⟨1, [⟨selfAuthor, [5], .updating⟩], blank, false⟩] := by decide
example : lines (typed [5] ++ [.inl [.accepted 0 (message 1 1 [7])]]) = [⟨2, [7], .settled⟩] := by decide
example : lines (typed [5] ++ [.inl [.refused 0 3]]) = [] := by decide
example : (run (typed [5] ++ [.inl [.refused 0 3]])).viewModel.draft = [5] := by decide
example : (run (typed [5] ++ [.inr (.fromView (.type [6])), .inl [.refused 0 3]])).viewModel.draft = [5, 0, 6] := by
  decide
example : lines (typed [5] ++ [.inl [.pushed (message 9 1 [4])]]) =
    [⟨2, [4], .settled⟩, ⟨selfAuthor, [5], .updating⟩] := by decide
example : lines (typed [5] ++ [.inl [.accepted 0 (message 1 2 [7]), .accepted 0 (message 1 2 [7])]]) =
    [⟨2, [7], .settled⟩] := by decide
example : (App.decide (.inl [.accepted 0 (message 1 1 [7]), .pushed (message 2 2 [8])]) (run (typed [5]))).1 =
    [.inr ⟨1, [⟨2, [7], .settled⟩, ⟨2, [8], .settled⟩], blank, false⟩] := by decide
example : lines [.inl [.pushed (message 1 5 [9]), .pushed (message 1 3 [4])]] = [⟨2, [9], .settled⟩] := by decide
example : lines [.inl [.pushed (message 1 2 [8])], .inl [.pushed (message 2 1 [6])]] =
    [⟨2, [6], .settled⟩, ⟨2, [8], .settled⟩] := by decide
example : lines [.inl [.pushed ⟨1, 2, 2, [8], 1⟩]] = [] := by decide
example : (App.decide (.inl []) (run [.inl []])).1 = [] := by decide

end Steams.Fixtures
