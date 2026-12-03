module Steams.IO.ViewModel (readIntent) where

import Prelude (Unit)

import Effect (Effect)
import Steams.Pure.ViewModel (Input(..), Intent)

readIntent :: (Input -> Effect Unit) -> Intent -> Effect Unit
readIntent handle intent = handle (FromView intent)
