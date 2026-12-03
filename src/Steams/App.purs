module Steams.App (main) where

import Prelude (Unit, bind, discard, flip, map, (<>), (<<<))

import Data.Either (Either(..))
import Data.Foldable (foldl, for_)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Aff (launchAff_)
import Effect.Ref as Ref
import Steams.IO.Model as ModelIO
import Steams.IO.View as ViewIO
import Steams.IO.ViewModel as ViewModelIO
import Steams.Pure.Model as Model
import Steams.Pure.View as View
import Steams.Pure.ViewModel as ViewModel

data State = State Model.State ViewModel.State (Maybe (View.Html ViewModel.Intent))

main :: Effect Unit
main = do
  transport <- ModelIO.fixtures
  container <- ViewIO.commitContainer
  state <- Ref.new (State Model.initial ViewModel.initial Nothing)
  let
    handle :: Either (Array Model.Reply) ViewModel.Input -> Effect Unit
    handle input = do
      current <- Ref.read state
      case decide input current of
        Model.UTuple effects next -> do
          Ref.write next state
          for_ effects commit

    commit :: Either Model.Request (View.Patch ViewModel.Intent) -> Effect Unit
    commit (Left outgoing) = launchAff_ (ModelIO.commit transport outgoing)
    commit (Right patch) = ViewIO.commit (ViewModelIO.readIntent (handle <<< Right)) container patch
  ModelIO.read transport (handle <<< Left)
  handle (Left [])
  where
  decide :: Either (Array Model.Reply) ViewModel.Input -> State -> Model.UTuple (Array (Either Model.Request (View.Patch ViewModel.Intent))) State
  decide (Left replies) (State model viewModel previous) = case foldl pulse (Model.UTuple [] viewModel) replies of
    Model.UTuple requests next -> render requests (State (foldl (flip Model.decide) model replies) next previous)
  decide (Right input) (State model viewModel previous) = case ViewModel.decide input viewModel of
    Model.UTuple requests next -> render requests (State model next previous)

  pulse :: Model.UTuple (Array Model.Request) ViewModel.State -> Model.Reply -> Model.UTuple (Array Model.Request) ViewModel.State
  pulse (Model.UTuple requests current) reply = case ViewModel.decide (ViewModel.FromModel reply) current of
    Model.UTuple more next -> Model.UTuple (requests <> more) next

  render :: Array Model.Request -> State -> Model.UTuple (Array (Either Model.Request (View.Patch ViewModel.Intent))) State
  render requests (State model viewModel previous) =
    let
      html = View.decide (ViewModel.encodeScreen model viewModel)
    in
      Model.UTuple (map Left requests <> map Right (View.encodePatches previous html)) (State model viewModel (Just html))
