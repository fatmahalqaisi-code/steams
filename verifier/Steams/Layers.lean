namespace Steams

inductive Layer where
  | constants
  | model
  | viewModel
  | view
  | modelIO
  | viewModelIO
  | viewIO
  | app
  deriving DecidableEq, Repr

def Layer.isPure : Layer → Bool
  | .constants | .model | .viewModel | .view => true
  | _ => false

def Layer.isIO : Layer → Bool
  | .modelIO | .viewModelIO | .viewIO => true
  | _ => false

inductive Lib where
  | pure
  | codec
  | effect
  deriving DecidableEq, Repr

inductive Target where
  | layer (layer : Layer)
  | lib (library : Lib)
  deriving DecidableEq, Repr

def allowed : Layer → Target → Bool
  | .app,         _                    => true
  | .constants,   .lib .pure           => true
  | _,            .layer .constants    => true
  | .model,       .layer .model        => true
  | .model,       .lib .pure           => true
  | .model,       .lib .codec          => true
  | .viewModel,   .layer .model        => true
  | .viewModel,   .layer .viewModel    => true
  | .viewModel,   .lib .pure           => true
  | .view,        .layer .viewModel    => true
  | .view,        .layer .view         => true
  | .view,        .lib .pure           => true
  | .modelIO,     .layer .model        => true
  | .modelIO,     .layer .modelIO      => true
  | .modelIO,     .lib .pure           => true
  | .modelIO,     .lib .codec          => true
  | .modelIO,     .lib .effect         => true
  | .viewModelIO, .layer .model        => true
  | .viewModelIO, .layer .viewModel    => true
  | .viewModelIO, .layer .viewModelIO  => true
  | .viewModelIO, .lib .pure           => true
  | .viewModelIO, .lib .effect         => true
  | .viewIO,      .layer .view         => true
  | .viewIO,      .layer .viewIO       => true
  | .viewIO,      .lib .pure           => true
  | .viewIO,      .lib .effect         => true
  | _,            _                    => false

inductive Reaches : Layer → Target → Prop where
  | step {source : Layer} {target : Target} : allowed source target = true → Reaches source target
  | trans {source via : Layer} {target : Target} :
      allowed source (.layer via) = true → Reaches via target → Reaches source target

theorem reach_closed (inSide : Layer → Bool) (isSafe : Target → Bool)
    (stepsStaySafe : ∀ source target, (!inSide source || !allowed source target || isSafe target) = true)
    (sideIsClosed : ∀ source via, (!inSide source || !allowed source (.layer via) || inSide via) = true) :
    ∀ {source : Layer} {target : Target}, Reaches source target → inSide source = true →
      isSafe target = true := by
  intro source target reaches
  induction reaches with
  | @step source target allowedTarget =>
    intro sourceInSide
    simpa [sourceInSide, allowedTarget] using stepsStaySafe source target
  | @trans source via target allowedLayer _ inductionHypothesis =>
    intro sourceInSide
    exact inductionHypothesis (by simpa [sourceInSide, allowedLayer] using sideIsClosed source via)

macro "by_table" : tactic =>
  `(tactic| (intro source target; cases source <;> cases target <;> rename_i inner <;> cases inner <;> decide))

macro "by_layers" : tactic =>
  `(tactic| (intro source via; cases source <;> cases via <;> decide))

def pureSafe : Target → Bool
  | .layer layer => layer.isPure
  | .lib .pure | .lib .codec => true
  | .lib .effect => false

theorem pure_reaches_only_pure_code {source : Layer} {target : Target}
    (reaches : Reaches source target) (sourceIsPure : source.isPure = true) :
    pureSafe target = true :=
  reach_closed Layer.isPure pureSafe (by by_table) (by by_layers) reaches sourceIsPure

theorem pure_never_reaches_io {source : Layer} (sourceIsPure : source.isPure = true) :
    ¬ Reaches source (.lib .effect) ∧ ¬ Reaches source (.layer .modelIO) ∧
    ¬ Reaches source (.layer .viewModelIO) ∧ ¬ Reaches source (.layer .viewIO) ∧
    ¬ Reaches source (.layer .app) :=
  ⟨fun reaches => absurd (pure_reaches_only_pure_code reaches sourceIsPure) (by decide),
   fun reaches => absurd (pure_reaches_only_pure_code reaches sourceIsPure) (by decide),
   fun reaches => absurd (pure_reaches_only_pure_code reaches sourceIsPure) (by decide),
   fun reaches => absurd (pure_reaches_only_pure_code reaches sourceIsPure) (by decide),
   fun reaches => absurd (pure_reaches_only_pure_code reaches sourceIsPure) (by decide)⟩

def modelSide : Layer → Bool
  | .modelIO | .model | .constants => true
  | _ => false

def modelSafe : Target → Bool
  | .layer layer => modelSide layer
  | .lib _ => true

theorem model_reaches_only_model {target : Target} (reaches : Reaches .modelIO target) :
    modelSafe target = true :=
  reach_closed modelSide modelSafe (by by_table) (by by_layers) reaches rfl

theorem model_never_reaches_viewModel_or_view :
    ¬ Reaches .modelIO (.layer .viewModel) ∧ ¬ Reaches .modelIO (.layer .viewModelIO) ∧
    ¬ Reaches .modelIO (.layer .view) ∧ ¬ Reaches .modelIO (.layer .viewIO) :=
  ⟨fun reaches => absurd (model_reaches_only_model reaches) (by decide),
   fun reaches => absurd (model_reaches_only_model reaches) (by decide),
   fun reaches => absurd (model_reaches_only_model reaches) (by decide),
   fun reaches => absurd (model_reaches_only_model reaches) (by decide)⟩

def viewModelSide : Layer → Bool
  | .viewModelIO | .viewModel | .model | .constants => true
  | _ => false

def viewModelSafe : Target → Bool
  | .layer layer => viewModelSide layer
  | .lib _ => true

theorem viewModel_reaches_no_view {target : Target} (reaches : Reaches .viewModelIO target) :
    viewModelSafe target = true :=
  reach_closed viewModelSide viewModelSafe (by by_table) (by by_layers) reaches rfl

theorem viewModel_never_reaches_view_or_model_io :
    ¬ Reaches .viewModelIO (.layer .view) ∧ ¬ Reaches .viewModelIO (.layer .viewIO) ∧
    ¬ Reaches .viewModelIO (.layer .modelIO) :=
  ⟨fun reaches => absurd (viewModel_reaches_no_view reaches) (by decide),
   fun reaches => absurd (viewModel_reaches_no_view reaches) (by decide),
   fun reaches => absurd (viewModel_reaches_no_view reaches) (by decide)⟩

theorem view_imports_no_model :
    allowed .view (.layer .model) = false ∧ allowed .viewIO (.layer .model) = false ∧
    allowed .viewIO (.layer .viewModel) = false ∧ allowed .viewIO (.layer .modelIO) = false := by
  decide

theorem constants_is_data {target : Target} (reaches : Reaches .constants target) :
    target = .layer .constants ∨ target = .lib .pure := by
  have safe := reach_closed (fun layer => layer == .constants)
    (fun target => target == .layer .constants || target == .lib .pure)
    (by by_table) (by by_layers) reaches (by decide)
  revert safe
  cases target with
  | layer layer => cases layer <;> decide
  | lib library => cases library <;> decide

inductive RuleSet where
  | hspurs
  | psonly
  | hsonly
  deriving DecidableEq, Repr

inductive Form where
  | anonymousCase
  | fieldSection
  | underscoreSection
  | multipleCase
  | deriveInstance
  | unitValue
  | tupleType
  | reverseApply
  | lambdaArgument
  | rawString
  | record
  | foreignImport
  | dotCompose
  | derivingClause
  | unitParentheses
  deriving DecidableEq, Repr

def permits : RuleSet → Form → Bool
  | .psonly, .record          => true
  | .psonly, .foreignImport   => true
  | .hsonly, .record          => true
  | .hsonly, .foreignImport   => true
  | .hsonly, .dotCompose      => true
  | .hsonly, .derivingClause  => true
  | .hsonly, .unitParentheses => true
  | _,       _                => false

theorem hspurs_permits_nothing (form : Form) : permits .hspurs form = false := by
  cases form <;> rfl

theorem hspurs_fits_psonly_and_hsonly (form : Form) (permitted : permits .hspurs form = true) :
    permits .psonly form = true ∧ permits .hsonly form = true := by
  revert permitted
  cases form <;> decide

theorem psonly_permits_only_records_and_foreign_import (form : Form)
    (permitted : permits .psonly form = true) : form = .record ∨ form = .foreignImport := by
  revert permitted
  cases form <;> decide

theorem hsonly_permits_no_purescript_form (form : Form) (permitted : permits .hsonly form = true) :
    form = .record ∨ form = .foreignImport ∨ form = .dotCompose ∨ form = .derivingClause ∨
      form = .unitParentheses := by
  revert permitted
  cases form <;> decide

theorem only_app_imports_app (layer : Layer) (importsApp : allowed layer (.layer .app) = true) :
    layer = .app := by
  cases layer <;> first | rfl | exact absurd importsApp (by decide)

end Steams
