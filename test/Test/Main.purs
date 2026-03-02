module Test.Main where

import Prelude

import Effect (Effect)
import Effect.Aff (launchAff_)
import Test.Spec.Reporter (consoleReporter)
import Test.Spec.Runner (runSpec)
import Test.ClientOm as ClientOm
import Test.SchemaQ as SchemaQ

main :: Effect Unit
main = launchAff_ $ runSpec [ consoleReporter ] do
  ClientOm.spec
  SchemaQ.spec
