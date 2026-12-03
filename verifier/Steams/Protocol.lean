namespace Steams.Protocol

abbrev OpId := Nat
abbrev ChatId := Nat
abbrev Author := Nat
abbrev Text := List Nat
abbrev Rev := Nat
abbrev Reason := Nat

def blank : Text := []
def gap : Text := [0]
def selfAuthor : Author := 0

structure Message where
  id : Nat
  chat : ChatId
  author : Author
  text : Text
  rev : Rev
  deriving DecidableEq, Repr

def keep (message : Message) : List Message → List Message
  | [] => [message]
  | existing :: rest =>
    if existing.id = message.id then
      (if existing.rev ≥ message.rev then existing else message) :: rest
    else existing :: keep message rest

theorem keep_idempotent (message : Message) (messages : List Message) :
    keep message (keep message messages) = keep message messages := by
  induction messages with
  | nil => simp [keep]
  | cons existing rest inductionHypothesis =>
    by_cases same : existing.id = message.id
    · by_cases older : existing.rev ≥ message.rev
      · simp [keep, same, older]
      · simp [keep, same, older]
    · simp [keep, same, inductionHypothesis]

theorem keep_finds_newest (message : Message) (messages : List Message) :
    ∃ found, (keep message messages).find? (fun other => other.id == message.id) = some found ∧
      message.rev ≤ found.rev := by
  induction messages with
  | nil => exact ⟨message, by simp [keep], Nat.le_refl _⟩
  | cons existing rest inductionHypothesis =>
    by_cases same : existing.id = message.id
    · by_cases older : existing.rev ≥ message.rev
      · exact ⟨existing, by simp [keep, same, older], older⟩
      · exact ⟨message, by simp [keep, same, older], Nat.le_refl _⟩
    · obtain ⟨found, isFound, newer⟩ := inductionHypothesis
      exact ⟨found, by simp [keep, same, isFound], newer⟩

structure Request where
  op : OpId
  chat : ChatId
  text : Text
  deriving DecidableEq, Repr

inductive Reply where
  | accepted (op : OpId) (message : Message)
  | refused (op : OpId) (reason : Reason)
  | pushed (message : Message)
  deriving DecidableEq, Repr

structure Model where
  store : List Message

namespace Model

def initial : Model := ⟨[]⟩

def decide : Reply → Model → Model
  | .accepted _ message, model => ⟨keep message model.store⟩
  | .refused _ _, model => model
  | .pushed message, model => ⟨keep message model.store⟩

end Model

inductive Intent where
  | type (text : Text)
  | send
  deriving DecidableEq, Repr

structure Pending where
  op : OpId
  chat : ChatId
  text : Text
  deriving DecidableEq, Repr

structure ViewModel where
  pending : List Pending
  nextOp : OpId
  chat : ChatId
  draft : Text

namespace ViewModel

inductive Input where
  | fromView (intent : Intent)
  | fromModel (reply : Reply)
  deriving DecidableEq, Repr

def initial (chat : ChatId) : ViewModel := ⟨[], 0, chat, blank⟩

def forget (op : OpId) (pending : List Pending) : List Pending := pending.filter (fun proposal => proposal.op != op)

def restore (text draft : Text) : Text := if draft = blank then text else text ++ gap ++ draft

def decide : Input → ViewModel → List Request × ViewModel
  | .fromView (.type text), state => ([], { state with draft := text })
  | .fromView .send, state =>
    if state.draft = blank then ([], state)
    else
      ([⟨state.nextOp, state.chat, state.draft⟩],
       { state with pending := state.pending ++ [⟨state.nextOp, state.chat, state.draft⟩],
                    nextOp := state.nextOp + 1,
                    draft := blank })
  | .fromModel (.accepted op _), state => ([], { state with pending := forget op state.pending })
  | .fromModel (.refused op _), state =>
    match state.pending.find? (fun proposal => proposal.op == op) with
    | some proposal => ([], { state with pending := forget op state.pending, draft := restore proposal.text state.draft })
    | none => ([], state)
  | .fromModel (.pushed _), state => ([], state)

end ViewModel

inductive Sync where
  | settled
  | updating
  deriving DecidableEq, Repr

structure Line where
  author : Author
  text : Text
  sync : Sync
  deriving DecidableEq, Repr

structure Screen where
  chat : ChatId
  lines : List Line
  draft : Text
  canSend : Bool
  deriving DecidableEq, Repr

def insertByRev (message : Message) : List Message → List Message
  | [] => [message]
  | first :: rest =>
    if message.rev ≤ first.rev then message :: first :: rest else first :: insertByRev message rest

def sortByRev : List Message → List Message
  | [] => []
  | message :: rest => insertByRev message (sortByRev rest)

def settled (message : Message) : Line := ⟨message.author, message.text, .settled⟩

def proposed (proposal : Pending) : Line := ⟨selfAuthor, proposal.text, .updating⟩

def encodeScreen (model : Model) (state : ViewModel) : Screen :=
  ⟨state.chat,
   (sortByRev (model.store.filter (fun message => message.chat == state.chat))).map settled ++
     (state.pending.filter (fun proposal => proposal.chat == state.chat)).map proposed,
   state.draft,
   state.draft != blank⟩

structure App where
  model : Model
  viewModel : ViewModel
  screen : Option Screen

namespace App

abbrev Input := Sum (List Reply) ViewModel.Input

abbrev Effect := Sum Request Screen

def initial (chat : ChatId) : App := ⟨Model.initial, ViewModel.initial chat, none⟩

def pulse (result : List Request × ViewModel) (reply : Reply) : List Request × ViewModel :=
  let next := ViewModel.decide (.fromModel reply) result.2
  (result.1 ++ next.1, next.2)

def render (requests : List Request) (state : App) : List Effect × App :=
  let screen := encodeScreen state.model state.viewModel
  (requests.map .inl ++ (if state.screen = some screen then [] else [.inr screen]), { state with screen := some screen })

def decide : Input → App → List Effect × App
  | .inl replies, state =>
    let result := replies.foldl pulse ([], state.viewModel)
    render result.1 ⟨replies.foldl (fun model reply => Model.decide reply model) state.model, result.2, state.screen⟩
  | .inr input, state =>
    let result := ViewModel.decide input state.viewModel
    render result.1 { state with viewModel := result.2 }

end App

theorem user_intent_preserves_app_state (intent : Intent) (state : App) :
    (App.decide (.inr (.fromView intent)) state).2.model = state.model := rfl

theorem empty_pulse_is_identity (state : App)
    (shown : state.screen = some (encodeScreen state.model state.viewModel)) :
    App.decide (.inl []) state = ([], state) := by
  cases state with
  | mk model viewModel screen =>
    simp only at shown
    subst shown
    simp [App.decide, App.render]

theorem confirmation_resolves_pending (state : App) (op : OpId) (message : Message) :
    (App.decide (.inl [.accepted op message]) state).2.model.store = keep message state.model.store ∧
    ∀ proposal ∈ (App.decide (.inl [.accepted op message]) state).2.viewModel.pending, proposal.op ≠ op := by
  refine ⟨rfl, ?_⟩
  intro proposal isMember
  simp [App.decide, App.render, App.pulse, ViewModel.decide, ViewModel.forget] at isMember
  exact isMember.2

theorem rejection_preserves_confirmed_state (state : App) (op : OpId) (reason : Reason) :
    (App.decide (.inl [.refused op reason]) state).2.model = state.model ∧
    ∀ proposal ∈ (App.decide (.inl [.refused op reason]) state).2.viewModel.pending, proposal.op ≠ op := by
  refine ⟨rfl, ?_⟩
  intro proposal isMember same
  simp only [App.decide, App.render, App.pulse, List.foldl, ViewModel.decide] at isMember
  split at isMember
  · simp [ViewModel.forget] at isMember
    exact isMember.2 same
  · rename_i notFound
    exact List.find?_eq_none.mp notFound proposal isMember (by simp [same])

theorem restore_keeps_both (text draft : Text) :
    text <+: ViewModel.restore text draft ∧ draft <:+ ViewModel.restore text draft := by
  unfold ViewModel.restore
  split
  · rename_i isBlank
    subst isBlank
    exact ⟨List.prefix_refl _, List.nil_suffix⟩
  · exact ⟨(List.prefix_append text gap).trans (List.prefix_append _ draft), List.suffix_append _ _⟩

theorem rejection_restores_text (state : App) (op : OpId) (reason : Reason) (proposal : Pending)
    (found : state.viewModel.pending.find? (fun other => other.op == op) = some proposal) :
    (App.decide (.inl [.refused op reason]) state).2.viewModel.draft =
      ViewModel.restore proposal.text state.viewModel.draft := by
  simp [App.decide, App.render, App.pulse, ViewModel.decide, found]

theorem remote_update_preserves_ui_state (state : App) (message : Message) :
    (App.decide (.inl [.pushed message]) state).2.viewModel = state.viewModel := rfl

theorem blank_sends_nothing (state : ViewModel) (isBlank : state.draft = blank) :
    ViewModel.decide (.fromView .send) state = ([], state) := by
  simp [ViewModel.decide, isBlank]

theorem send_submits_and_shows_updating (model : Model) (state : ViewModel) (notBlank : state.draft ≠ blank) :
    (ViewModel.decide (.fromView .send) state).1 = [⟨state.nextOp, state.chat, state.draft⟩] ∧
    proposed ⟨state.nextOp, state.chat, state.draft⟩ ∈
      (encodeScreen model (ViewModel.decide (.fromView .send) state).2).lines ∧
    (ViewModel.decide (.fromView .send) state).2.draft = blank := by
  simp [ViewModel.decide, notBlank, encodeScreen]

theorem others_stay_pending (state : ViewModel) (op : OpId) (message : Message) (proposal : Pending)
    (isMember : proposal ∈ state.pending) (differentOp : proposal.op ≠ op) :
    proposal ∈ (ViewModel.decide (.fromModel (.accepted op message)) state).2.pending := by
  simp [ViewModel.decide, ViewModel.forget, isMember, differentOp]

theorem mem_insertByRev (message item : Message) (messages : List Message) :
    item ∈ insertByRev message messages ↔ item = message ∨ item ∈ messages := by
  induction messages with
  | nil => simp [insertByRev]
  | cons first rest inductionHypothesis =>
    unfold insertByRev
    split <;> simp [inductionHypothesis, or_left_comm]

theorem mem_sortByRev (item : Message) (messages : List Message) :
    item ∈ sortByRev messages ↔ item ∈ messages := by
  induction messages with
  | nil => simp [sortByRev]
  | cons message rest inductionHypothesis => simp [sortByRev, mem_insertByRev, inductionHypothesis]

theorem settled_is_confirmed (model : Model) (state : ViewModel) (line : Line)
    (shown : line ∈ (encodeScreen model state).lines) (isSettled : line.sync = .settled) :
    ∃ message ∈ model.store, message.chat = state.chat ∧ line = settled message := by
  simp only [encodeScreen, List.mem_append, List.mem_map, List.mem_filter, mem_sortByRev] at shown
  rcases shown with ⟨message, ⟨isMember, sameChat⟩, rfl⟩ | ⟨proposal, _, rfl⟩
  · exact ⟨message, isMember, by simpa using sameChat, rfl⟩
  · simp [proposed] at isSettled

def Fresh (state : ViewModel) : Prop := ∀ proposal ∈ state.pending, proposal.op < state.nextOp

theorem fresh_initial (chat : ChatId) : Fresh (ViewModel.initial chat) := by
  simp [Fresh, ViewModel.initial]

theorem fresh_decide (input : ViewModel.Input) (state : ViewModel) (fresh : Fresh state) :
    Fresh (ViewModel.decide input state).2 := by
  unfold Fresh at fresh ⊢
  cases input with
  | fromView intent =>
    cases intent with
    | type text => exact fresh
    | send =>
      by_cases isBlank : state.draft = blank
      · simpa [ViewModel.decide, isBlank] using fresh
      · intro proposal isMember
        simp [ViewModel.decide, isBlank] at isMember ⊢
        rcases isMember with isMember | isNew
        · exact Nat.lt_succ_of_lt (fresh proposal isMember)
        · simp [isNew]
  | fromModel reply =>
    cases reply with
    | accepted op message =>
      intro proposal isMember
      simp only [ViewModel.decide, ViewModel.forget, List.mem_filter] at isMember
      exact fresh proposal isMember.1
    | refused op reason =>
      simp only [ViewModel.decide]
      split
      · intro proposal isMember
        simp only [ViewModel.forget, List.mem_filter] at isMember
        exact fresh proposal isMember.1
      · exact fresh
    | pushed message => exact fresh

theorem fresh_pulse (replies : List Reply) (result : List Request × ViewModel) (fresh : Fresh result.2) :
    Fresh (replies.foldl App.pulse result).2 := by
  induction replies generalizing result with
  | nil => exact fresh
  | cons reply rest inductionHypothesis => exact inductionHypothesis _ (fresh_decide _ _ fresh)

theorem fresh_app (input : App.Input) (state : App) (fresh : Fresh state.viewModel) :
    Fresh (App.decide input state).2.viewModel := by
  cases input with
  | inl replies => exact fresh_pulse replies ([], state.viewModel) fresh
  | inr input => exact fresh_decide input state.viewModel fresh

theorem forget_forgets (op : OpId) (pending : List Pending) :
    (ViewModel.forget op pending).find? (fun proposal => proposal.op == op) = none := by
  simp [ViewModel.forget, List.find?_eq_none]

theorem replay_harmless (reply : Reply) (state : App) :
    (App.decide (.inl [reply, reply]) state).2 = (App.decide (.inl [reply]) state).2 := by
  cases reply with
  | accepted op message =>
    simp [App.decide, App.render, App.pulse, Model.decide, ViewModel.decide, ViewModel.forget, keep_idempotent,
      List.filter_filter]
  | refused op reason =>
    cases found : state.viewModel.pending.find? (fun proposal => proposal.op == op) with
    | none => simp [App.decide, App.render, App.pulse, Model.decide, ViewModel.decide, found]
    | some proposal =>
      simp [App.decide, App.render, App.pulse, Model.decide, ViewModel.decide, found, forget_forgets]
  | pushed message => simp [App.decide, App.render, App.pulse, Model.decide, ViewModel.decide, keep_idempotent]

theorem requests_are_not_renders (requests : List Request) :
    (requests.map (Sum.inl : Request → App.Effect)).filter Sum.isRight = [] := by
  induction requests with
  | nil => rfl
  | cons request rest inductionHypothesis => exact inductionHypothesis

theorem renders_once (input : App.Input) (state : App) :
    ((App.decide input state).1.filter Sum.isRight).length ≤ 1 := by
  cases input <;> simp only [App.decide, App.render] <;> split <;>
    simp [List.filter_append, List.filter_cons, requests_are_not_renders]

theorem renders_final_screen (input : App.Input) (state : App) :
    (App.decide input state).2.screen =
      some (encodeScreen (App.decide input state).2.model (App.decide input state).2.viewModel) := by
  cases input <;> rfl

end Steams.Protocol
