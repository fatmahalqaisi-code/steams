module Steams.MVVM.ViewModel.IOViewModel (readIntent) where

import Prelude (Unit)

import Effect (Effect)
import Steams.MVVM.ViewModel.PureViewModel (Input(..), Intent)

readIntent :: (Input -> Effect Unit) -> Intent -> Effect Unit
readIntent handle intent = handle (FromView intent)
