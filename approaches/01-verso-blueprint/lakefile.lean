import Lake
open Lake DSL

require VersoBlueprint from git "https://github.com/leanprover/verso-blueprint"@"v4.37.0"
package ReturnPolicy where
  precompileModules := false
  leanOptions := #[⟨`experimental.module, true⟩, ⟨`weak.verso.blueprint.project, "ReturnPolicy"⟩]

@[default_target]
lean_lib ReturnPolicy where
