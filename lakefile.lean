import Lake
open Lake DSL

package "typescript" where
  version := v!"0.1.0"
  leanOptions := #[
    ⟨`pp.unicode.fun, true⟩,
    ⟨`autoImplicit, false⟩
  ]

require alloy from git "https://github.com/tydeu/lean4-alloy.git"

module_data alloy.c.o.export : System.FilePath
module_data alloy.c.o.noexport : System.FilePath

@[default_target]
lean_lib «TypeScript» where
  precompileModules := true
  nativeFacets := fun shouldExport =>
    if shouldExport then
      #[Module.oExportFacet, `module.alloy.c.o.export]
    else
      #[Module.oNoExportFacet, `module.alloy.c.o.noexport]
