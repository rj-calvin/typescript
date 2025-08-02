/-
TypeScript shim infrastructure - adapted from Alloy.C.Shim
Manages TypeScript code generation and module environment extension.
-/
import Lean.Elab.Command
import Alloy.Util.Shim
import Alloy.Util.Extension
import TypeScript.Grammar

open Lean Alloy

namespace TypeScript

/-! ## Shim Extension -/

initialize shimExt : ModuleEnvExtension Shim ←
  registerModuleEnvExtension (pure {})

/-- Returns the TypeScript shim associated with the current module. -/
@[inline] def getLocalShim (env : Environment) : Shim :=
  shimExt.getState env

/-- Returns the TypeScript shim associated with the named module (or an empty one if none). -/
def getModuleShim (env : Environment) (mod : Name) : Shim :=
  shimExt.find? env mod |>.getD {}

/--
`#print_ts_shim [<mod>]` outputs the TypeScript shim of the specified module or the
current TypeScript shim of the current module if none is specified. Useful for debugging.
-/
elab outTk:"#print_ts_shim" mod?:(ppSpace ident)? : command => do
  match mod? with
  | none => logInfoAt outTk <| toString <| getLocalShim (← getEnv)
  | some mod => logInfoAt outTk <| toString <| getModuleShim (← getEnv) mod.getId
