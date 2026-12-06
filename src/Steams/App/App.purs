module Steams.App.App (main) where

import Prelude (Unit, bind, discard, flip, map, (<>), (<<<))

import Data.Either (Either(..))
import Data.Foldable (foldl, for_)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Aff (launchAff_)
import Effect.Ref as Ref
import Steams.MVVM.Model.IOModel as IOModel
import Steams.MVVM.View.IOView as IOView
import Steams.MVVM.ViewModel.IOViewModel as IOViewModel
import Steams.MVVM.Model.PureModel as PureModel
import Steams.MVVM.View.PureView as PureView
import Steams.MVVM.ViewModel.PureViewModel as PureViewModel

data State = State PureModel.State PureViewModel.State (Maybe (PureView.Html PureViewModel.Intent))

main :: Effect Unit
main = do
  transport <- IOModel.fixtures
  container <- IOView.commitContainer
  state <- Ref.new (State PureModel.initial PureViewModel.initial Nothing)
  let
    handle :: Either (Array PureModel.Reply) PureViewModel.Input -> Effect Unit
    handle input = do
      current <- Ref.read state
      case decide input current of
        PureModel.UTuple effects next -> do
          Ref.write next state
          for_ effects commit

    commit :: Either PureModel.Request (PureView.Patch PureViewModel.Intent) -> Effect Unit
    commit (Left outgoing) = launchAff_ (IOModel.commit transport outgoing)
    commit (Right patch) = IOView.commit (IOViewModel.readIntent (handle <<< Right)) container patch
  _ <- IOModel.read transport (handle <<< Left)
  handle (Left [])
  where
  decide :: Either (Array PureModel.Reply) PureViewModel.Input -> State -> PureModel.UTuple (Array (Either PureModel.Request (PureView.Patch PureViewModel.Intent))) State
  decide (Left replies) (State model viewModel previous) = case foldl pulse (PureModel.UTuple [] viewModel) replies of
    PureModel.UTuple requests next -> render requests (State (foldl (flip PureModel.decide) model replies) next previous)
  decide (Right input) (State model viewModel previous) = case PureViewModel.decide input viewModel of
    PureModel.UTuple requests next -> render requests (State model next previous)

  pulse :: PureModel.UTuple (Array PureModel.Request) PureViewModel.State -> PureModel.Reply -> PureModel.UTuple (Array PureModel.Request) PureViewModel.State
  pulse (PureModel.UTuple requests current) reply = case PureViewModel.decide (PureViewModel.FromModel reply) current of
    PureModel.UTuple more next -> PureModel.UTuple (requests <> more) next

  render :: Array PureModel.Request -> State -> PureModel.UTuple (Array (Either PureModel.Request (PureView.Patch PureViewModel.Intent))) State
  render requests (State model viewModel previous) =
    let
      html = PureView.decide (PureViewModel.encodeScreen model viewModel)
    in
      PureModel.UTuple (map Left requests <> map Right (PureView.encodePatches previous html)) (State model viewModel (Just html))
