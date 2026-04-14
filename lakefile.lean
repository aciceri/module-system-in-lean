import Lake
open Lake DSL

package leanix where
  moreLinkArgs := #[]

lean_lib NixAst where
  roots := #[`NixAst]

lean_lib ModuleSystem where
  roots := #[`ModuleSystem]

@[default_target]
lean_exe leanix where
  root := `Main
