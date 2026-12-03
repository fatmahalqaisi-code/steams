import Lake
open Lake DSL

package «steams-verifier»

@[default_target]
lean_lib Steams

@[default_target]
lean_exe «steams-verify» where
  root := `Main
