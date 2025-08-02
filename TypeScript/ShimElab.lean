/-
TypeScript shim elaboration - adapted from Alloy.C.ShimElab
Handles syntax-to-elaboration transformation for TypeScript embedded code.
-/
import Alloy.Util.ShimElab
import TypeScript.Shim

open Lean Lsp Elab Command Alloy

register_option TypeScript.shimDiagnostics : Bool := {
  defValue := true
  descr := "Should TypeScript fetch shim language server diagnostics?"
}

register_option TypeScript.shimDiagnostics.serverOnly : Bool := {
  defValue := true
  descr :=
    "Should TypeScript fetch shim diagnostics only if the shim language server " ++
    "is already started (e.g., when editing the file in an interactive context)?"
}

register_option TypeScript.shimDiagnostics.timeout : Nat := {
  defValue := 1000
  descr :=
    "Max time TypeScript should delay command elaboration " ++
    "to wait for shim diagnostics"
}

namespace TypeScript

/-! ## Shim Elaboration -/

/-- Elaborate some shim code at the end of the TypeScript shim. -/
@[inline] def elabShimSyntax (stx : Syntax) : ShimElabM ShimSyntax := do
  elabShimSyntaxCore shimExt stx

/-- Reprint a command and add it verbatim to the module's TypeScript shim. -/
def addCommandToShim {m : Type → Type} [Monad m] [MonadEnv m] [MonadError m] (cmd : Syntax) : m Unit := do
  let env ← getEnv
  let shim := shimExt.getState env
  if let some shim := shim.pushCmd? cmd then
    setEnv <| shimExt.setState env shim
  else
    throwError s!"command '{cmd.getKind}' could not reprinted and add raw to the TypeScript shim"

/-- Extract shim diagnostics from `tsserver` and log them as Lean messages. -/
def logDiagnosticsAfter (iniPos : String.Pos) : CommandElabM Unit := do
  let opts ← getOptions
  unless TypeScript.shimDiagnostics.get opts do
    return
  -- TODO: Implement TypeScript language server integration
  -- For now, we skip diagnostic collection until we implement TSServer integration
  return

/--
Elaborate a TypeScript command. The steps are as follows:
1. Unpack null nodes and expand macros.
2. Attempt to find and apply a standard Lean `command` elaborator.
3. Otherwise, visit each node of the syntax, expanding macros along the way.
4. For each node, attempt to find and apply a TypeScript elaborator for its kind.
If successful, elaborate the node into a `ShimSyntax` and then add it to the shim.
6. For nodes lacking any elaborator or raw tokens, attempt to reprint
the syntax (via `Alloy.reprint`) and add it verbatim to the shim.
7. After elaborating the commands, check the shim with `tsserver` and log any
diagnostics within the new code (if `TypeScript.shimDiagnostics` is set to `true`).
-/
def elabShimCommand (stmt : Syntax) : CommandElabM Unit := do
  let iniPos := getLocalShim (← getEnv) |>.text.source.endPos
  elabEachCommand stmt fun stmt => do
    let elabFns := commandElabAttribute.getEntries (← getEnv) stmt.getKind
    let result ← elabSyntaxUsing? stmt elabFns
    unless result.isSome do
      let stx ← elabShimSyntax stmt
      modifyEnv (shimExt.modifyState · (·.addCmd stx))
  logDiagnosticsAfter iniPos

/-
A section of TypeScript code to elaborate.
See `elabShimCommand` for details on the elaboration process.
-/
scoped elab (name := sectionCmd)
"typescript " &"section" ppLine cmds:topLevelCmd* ppLine &"end" : command => do
  cmds.forM elabShimCommand

/-! ## Extra Utilities -/

/-- Always elaborate an ending (optional) semicolon to a literal semicolon. -/
@[shim_elab endSemi] def elabEndSemi : ShimElab := fun stx => do
  modifyEnv (shimExt.modifyState · (·.addCodeSnippet ";"))
  return stx
