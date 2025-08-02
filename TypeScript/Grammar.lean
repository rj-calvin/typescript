/-
TypeScript Grammar Definition
-/
import Alloy.Util.Parser

/-!
# The TypeScript Grammar

This module contains a Lean DSL that encodes TypeScript/TSX syntax.
-/

open Lean Parser Alloy

register_option TypeScript.optSemicolon : Bool := {
  defValue := false
  descr := "Should semicolons be optional in TypeScript code?"
}

namespace TypeScript

/-!
## Syntax Categories

Forward declare syntax categories for TypeScript constructs.
These are organized hierarchically to enable proper parsing and elaboration.
-/

-- Type system
declare_syntax_cat tsType (behavior := both)
declare_syntax_cat tsTypeParameter (behavior := both)
declare_syntax_cat tsTypeArgument (behavior := both)

-- Expression system
declare_syntax_cat tsExpr (behavior := both)
declare_syntax_cat tsLiteralType (behavior := both)
declare_syntax_cat tsTemplatePart (behavior := both)

-- Object and array patterns
declare_syntax_cat tsObjectMember (behavior := both)
declare_syntax_cat tsArrayElement (behavior := both)
declare_syntax_cat tsProperty (behavior := both)

-- Statement system
declare_syntax_cat tsStmt (behavior := both)
declare_syntax_cat tsBlock (behavior := both)
declare_syntax_cat tsCaseClause (behavior := both)
declare_syntax_cat tsCatchClause (behavior := both)

-- Declaration system
declare_syntax_cat tsDecl (behavior := both)
declare_syntax_cat tsInterfaceMember (behavior := both)
declare_syntax_cat tsClassMember (behavior := both)
declare_syntax_cat tsEnumMember (behavior := both)

-- Import/Export system
declare_syntax_cat tsImportClause (behavior := both)
declare_syntax_cat tsExportClause (behavior := both)
declare_syntax_cat tsModuleSpecifier (behavior := both)

-- JSX/TSX system
declare_syntax_cat tsxElement (behavior := both)
declare_syntax_cat tsxAttribute (behavior := both)
declare_syntax_cat tsxChild (behavior := both)

-- Function and method signatures
declare_syntax_cat tsParameter (behavior := both)
declare_syntax_cat tsSignature (behavior := both)

-- Utility categories
declare_syntax_cat tsModifier (behavior := both)
declare_syntax_cat tsBinding (behavior := both)
declare_syntax_cat tsDecorator (behavior := both)

-- Top-level program syntax
declare_syntax_cat tsModuleMember (behavior := both)
declare_syntax_cat tsModule (behavior := both)

/-!
## Identifier Confusion

Lean parses identifiers greedily and allows identifiers to contain `'?'`. This creates
ambiguity with the ES6 optional chaining operator.
-/

/-- Examples: `x` `y` -/
def identLabel : Parser :=
  identSatisfy ["label"] fun
    | .str .anonymous s => !s.contains '?'
    | _ => false

/-- Examples: `x` `y?` -/
def identParameter : Parser :=
  identSatisfy ["parameter"] fun
    | .str .anonymous s =>
      let c? := s.toList.count '?'
      c? <= 1 && (c? == 0 || s.endsWith "?")
    | _ => false

/-- Example: `x.y.z` -/
def identNoConfusion : Parser :=
  identSatisfy ["identifier"] fun n =>
    let isValid := n.components.map fun
      | .str _ s => !s.contains '?'
      | _ => false
    isValid.all id

/-- Examples: `x.y.z` `x?.y.z` `x?.y?.z` -/
def identChaining : Parser :=
  identSatisfy ["chaining identifier"] fun n =>
    let components := n.components
    let isValid := components.mapIdx fun
      | i, .str _ s =>
        if i == n.components.length - 1 then
          !s.contains '?'
        else
          let c? := s.toList.count '?'
          c? <= 1 && (c? == 0 || s.endsWith "?")
      | _, _ => false
    isValid.all id

/-!
## Semicolon Handling

TypeScript supports optional semicolons with specific rules for automatic semicolon insertion (ASI).
-/

def endSemi : Parser := leading_parser
  withFn (p := optional (symbol ";")) fun p c s =>
    if optSemicolon.get c.options then p c s else symbolFn ";" c s

/-!
## Comments

TypeScript supports c-style comments. Copied from Alloy.C.Grammar.
-/

variable (pushMissingOnError : Bool) in
private partial def finishCommentBlock (nesting : Nat) : ParserFn := fun c s =>
  let input := c.input
  let i     := s.pos
  if h : input.atEnd i then eoi s
  else
    let curr := input.get' i h
    let i    := input.next' i h
    if curr == '*' then
      if h : input.atEnd i then eoi s
      else
        let curr := input.get' i h
        if curr == '/' then -- "-/" end of comment
          if nesting == 1 then s.next' input i h
          else finishCommentBlock (nesting-1) c (s.next' input i h)
        else
          finishCommentBlock nesting c (s.setPos i)
    else if curr == '/' then
      if h : input.atEnd i then eoi s
      else
        let curr := input.get' i h
        if curr == '-' then finishCommentBlock (nesting+1) c (s.next' input i h)
        else finishCommentBlock nesting c (s.setPos i)
    else finishCommentBlock nesting c (s.setPos i)
where
  eoi s := s.mkUnexpectedError (pushMissing := pushMissingOnError) "unterminated comment"

private def blockCommentBody :=
  raw (finishCommentBlock (pushMissingOnError := true) 1) (trailingWs := true)

syntax lineComment := "//" line
syntax blockComment := "/*" blockCommentBody

attribute [tsStmt_parser, tsDecl_parser, tsExpr_parser]
  lineComment blockComment

syntax atomic(lineComment) tsStmt : tsStmt
syntax atomic(blockComment) tsStmt : tsStmt
syntax tsStmt lineComment : tsStmt
syntax tsStmt blockComment : tsStmt

syntax atomic(lineComment) tsDecl : tsDecl
syntax atomic(blockComment) tsDecl : tsDecl
syntax tsDecl lineComment : tsDecl
syntax tsDecl blockComment : tsDecl

syntax atomic(lineComment) tsExpr : tsExpr
syntax atomic(blockComment) tsExpr : tsExpr
syntax tsExpr lineComment : tsExpr
syntax tsExpr blockComment : tsExpr

/-!
## Type System

The TypeScript type system is rich and complex, supporting primitive types, object types,
union and intersection types, generic types, conditional types, and more.
-/

-- Primitive types
syntax:max (name := typePrimAny) "any" : tsType
syntax:max (name := typePrimUnknown) "unknown" : tsType
syntax:max (name := typePrimNever) "never" : tsType
syntax:max (name := typePrimVoid) "void" : tsType
syntax:max (name := typePrimUndefined) "undefined" : tsType
syntax:max (name := typePrimNull) "null" : tsType
syntax:max (name := typePrimBoolean) "boolean" : tsType
syntax:max (name := typePrimNumber) "number" : tsType
syntax:max (name := typePrimBigint) "bigint" : tsType
syntax:max (name := typePrimString) "string" : tsType
syntax:max (name := typePrimSymbol) "symbol" : tsType
syntax:max (name := typePrimObject) "object" : tsType

-- Literal types
syntax (name := litTypeNum) num : tsLiteralType
syntax (name := litTypeStr) str : tsLiteralType
syntax (name := litTypeTrue) "true" : tsLiteralType
syntax (name := litTypeFalse) "false" : tsLiteralType
syntax:max (name := typeLiteral) tsLiteralType : tsType

-- Type reference
syntax:max (name := typeIdent) identNoConfusion : tsType

-- Parenthesized type
syntax:max (name := typeParen) "(" tsType ")" : tsType

-- Array type (postfix)
syntax:900 (name := typeArray) tsType:900 "[" "]" : tsType

-- Generic type application
syntax:800 (name := typeGeneric) tsType:800 "<" tsType,+ ">" : tsType

-- Tuple types
syntax:max (name := typeTuple) "[" tsType,*,? "]" : tsType
syntax:max (name := typeTupleRest) "[" tsType,+ ", " "..." tsType "]" : tsType

-- Function type
syntax:100 (name := typeFunction) "(" tsParameter,*,? ")" " => " tsType : tsType

-- Constructor type
syntax:100 (name := typeConstructor) "new " "(" tsParameter,*,? ")" " => " tsType : tsType

-- Object type
syntax:max (name := typeObject) "{" tsProperty,*,? "}" : tsType

-- Union type (right associative)
syntax:50 (name := typeUnion) tsType:51 " | " tsType:50 : tsType

-- Intersection type (right associative, higher precedence than union)
syntax:60 (name := typeIntersection) tsType:61 " & " tsType:60 : tsType

-- Conditional type
syntax:40 (name := typeConditional) tsType:41 " extends " tsType:41 " ? " tsType:40 " : " tsType:40 : tsType

-- Indexed access type
syntax:700 (name := typeIndexed) tsType:700 "[" tsType "]" : tsType

-- Type query
syntax:max (name := typeQuery) "typeof " tsExpr:500 : tsType
syntax:max (name := typeKeyof) "keyof " tsType:500 : tsType

-- Template literal type
syntax:max (name := typeTemplate) &"`" tsTemplatePart* &"`" : tsType

-- Type parameters
syntax (name := typeParam) identNoConfusion (" extends " tsType)? (" = " tsType)? : tsTypeParameter

-- Type arguments
syntax (name := typeArg) tsType : tsTypeArgument

-- Properties in object types
syntax (name := propSignature) (identParameter <|> str <|> ("[" tsExpr "]")) (noWs "?")? ": " tsType : tsProperty
syntax (name := propMethodSig) identParameter "(" tsParameter,*,? ")" ": " tsType : tsProperty  -- Method signature
syntax (name := propConstructorSig) "new" "(" tsParameter,*,? ")" ": " tsType : tsProperty       -- Constructor signature
syntax (name := propCallSig) "(" tsParameter,*,? ")" ": " tsType : tsProperty             -- Call signature

-- Template parts
syntax (name := templateStr) str : tsTemplatePart
syntax (name := templateExpr) "${" tsExpr "}" : tsTemplatePart

/-!
## Expression System

TypeScript expressions follow JavaScript precedence rules with additional TypeScript-specific
constructs like type assertions and non-null assertions.
-/

-- Literals
syntax:max (name := exprThis) "this" : tsExpr
syntax:max (name := exprSuper) "super" : tsExpr
syntax:max (name := exprNum) num : tsExpr
syntax:max (name := exprScientific) scientific : tsExpr
syntax:max (name := exprStr) str : tsExpr
syntax:max (name := exprTrue) &"true" : tsExpr
syntax:max (name := exprFalse) &"false" : tsExpr
syntax:max (name := exprNull) "null" : tsExpr
syntax:max (name := exprUndefined) "undefined" : tsExpr

-- Binary and octal literals
syntax:max (name := exprBinary) (&"0b" <|> &"0B") (&"0" <|> &"1")+ : tsExpr
syntax:max (name := exprOctal) (&"0o" <|> &"0O") (&"0" <|> &"1" <|> &"2" <|> &"3" <|> &"4" <|> &"5" <|> &"6" <|> &"7")+ : tsExpr

/-- Parse regular expression body (between the slashes). -/
private partial def regexBodyFn : ParserFn := fun c s =>
  let input := c.input
  let i := s.pos
  let rec go (pos : String.Pos) (escaped : Bool) : String.Pos × Bool :=
    if h : input.atEnd pos then (pos, false) -- unterminated
    else
      let curr := input.get' pos h
      let nextPos := input.next' pos h
      if escaped then
        go nextPos false -- next char is not special after escape
      else if curr == '\\' then
        go nextPos true -- next char is escaped
      else if curr == '/' then
        (pos, true) -- found unescaped end slash
      else
        go nextPos false
  let (endPos, terminated) := go i false
  if terminated then
    s.setPos endPos
  else
    s.mkUnexpectedError "unterminated regular expression"

private def regexBody := raw regexBodyFn (trailingWs := false)

-- Regular expressions
syntax:max (name := exprRegex) &"/" regexBody &"/" (&"g" <|> &"i" <|> &"m" <|> &"s" <|> &"u" <|> &"y")* : tsExpr

-- Template literals
syntax:max (name := exprTemplate) atomic(&"`" tsTemplatePart* &"`") : tsExpr
syntax:max (name := exprTaggedTemplate) identLabel noWs atomic(&"`" tsTemplatePart* &"`") : tsExpr  -- Tagged template

-- Identifiers
syntax:max (name := exprIdent) identChaining : tsExpr

-- Array literals
syntax:max (name := exprArray) "[" tsArrayElement,*,? "]" : tsExpr

-- Object literals
syntax:max (name := exprObject) "{" tsObjectMember,*,? "}" : tsExpr

-- Parenthesized expression
syntax:max (name := exprParen) "(" tsExpr ")" : tsExpr

-- Function expressions
syntax:max (name := exprFunction)
  "function " (identLabel)? "(" tsParameter,*,? ")" (": " tsType)? ppSpace tsBlock : tsExpr

syntax:max (name := exprAsyncFunction)
  "async " "function " (identLabel)? "(" tsParameter,*,? ")" (": " tsType)? ppSpace tsBlock : tsExpr

-- Generator function expressions
syntax:max (name := exprGeneratorFunction)
  "function" "* " (identLabel)? "(" tsParameter,*,? ")" (": " tsType)? ppSpace tsBlock : tsExpr

syntax:max (name := exprAsyncGeneratorFunction)
  "async " "function" "* " (identLabel)? "(" tsParameter,*,? ")" (": " tsType)? ppSpace tsBlock : tsExpr

-- Arrow functions
syntax:150 (name := exprArrowSingle) atomic(lookahead(tsParameter " => ") tsParameter) " => " (tsExpr <|> tsBlock) : tsExpr
syntax:150 (name := exprArrowParen) "(" tsParameter,*,? ")" " => " (tsExpr <|> tsBlock) : tsExpr
syntax:150 (name := exprAsyncArrowSingle) "async " tsParameter " => " (tsExpr <|> tsBlock) : tsExpr
syntax:150 (name := exprAsyncArrowParen) "async " "(" tsParameter,*,? ")" " => " (tsExpr <|> tsBlock) : tsExpr

-- Class expressions
syntax:max (name := exprClass)
  &"class " (identLabel)? ("<" tsTypeParameter,+ ">")? (&" extends " tsType)? (" implements " tsType,+)? ppSpace "{" tsClassMember* "}" : tsExpr

-- Member access (left associative)
syntax:1000 (name := exprMemberDot) tsExpr:1000 "." identChaining : tsExpr
syntax:1000 (name := exprMemberBracket) tsExpr:1000 "[" tsExpr "]" : tsExpr

-- Super property access
syntax:1000 (name := exprSuperDot) "super" "." identChaining : tsExpr
syntax:1000 (name := exprSuperBracket) "super" "[" tsExpr "]" : tsExpr

-- Meta properties
syntax:max (name := exprNewTarget) "new" "." "target" : tsExpr

-- Optional chaining
syntax:1000 (name := exprOptionalDot) tsExpr:1000 atomic("?.") identChaining : tsExpr
syntax:1000 (name := exprOptionalBracket) tsExpr:1000 atomic("?." "[") tsExpr "]" : tsExpr
syntax:1000 (name := exprOptionalCall) tsExpr:1000 atomic("?." "(") tsExpr,*,? ")" : tsExpr

-- Function calls
syntax:1000 (name := exprCall) tsExpr:1000 "(" tsExpr,*,? ")" : tsExpr
syntax:1000 (name := exprGenericCall) tsExpr:1000 "<" tsType,+ ">" "(" tsExpr,*,? ")" : tsExpr

-- Postfix operators
syntax:1000 (name := exprPostIncrement) tsExpr:1000 "++" : tsExpr
syntax:1000 (name := exprPostDecrement) tsExpr:1000 "--" : tsExpr
syntax:1000 (name := exprNonNullAssertion) tsExpr:1000 "!" : tsExpr  -- Non-null assertion

-- Prefix operators
syntax:500 (name := exprPreIncrement) "++" tsExpr:500 : tsExpr
syntax:500 (name := exprPreDecrement) "--" tsExpr:500 : tsExpr
syntax:500 (name := exprUnaryPlus) "+" tsExpr:500 : tsExpr
syntax:500 (name := exprUnaryMinus) "-" tsExpr:500 : tsExpr
syntax:500 (name := exprLogicalNot) "!" tsExpr:500 : tsExpr
syntax:500 (name := exprBitwiseNot) "~" tsExpr:500 : tsExpr
syntax:500 (name := exprTypeof) "typeof " tsExpr:500 : tsExpr
syntax:500 (name := exprVoid) "void " tsExpr:500 : tsExpr
syntax:500 (name := exprDelete) "delete " tsExpr:500 : tsExpr
syntax:500 (name := exprAwait) "await " tsExpr:500 : tsExpr

-- Yield expressions (right associative, low precedence)
syntax:25 (name := exprYieldEmpty) "yield " : tsExpr
syntax:25 (name := exprYield) "yield " tsExpr:26 : tsExpr
syntax:25 (name := exprYieldDelegate) "yield" "* " tsExpr:26 : tsExpr

-- Exponentiation (right associative)
syntax:400 (name := exprPower) tsExpr:401 " ** " tsExpr:400 : tsExpr

-- Multiplicative operators (left associative)
syntax:300 (name := exprMultiply) tsExpr:300 " * " tsExpr:301 : tsExpr
syntax:300 (name := exprDivide) tsExpr:300 " / " tsExpr:301 : tsExpr
syntax:300 (name := exprModulo) tsExpr:300 " % " tsExpr:301 : tsExpr

-- Additive operators (left associative)
syntax:250 (name := exprAdd) tsExpr:250 " + " tsExpr:251 : tsExpr
syntax:250 (name := exprSubtract) tsExpr:250 " - " tsExpr:251 : tsExpr

-- Shift operators (left associative)
syntax:200 (name := exprShiftLeft) tsExpr:200 " << " tsExpr:201 : tsExpr
syntax:200 (name := exprShiftRight) tsExpr:200 " >> " tsExpr:201 : tsExpr
syntax:200 (name := exprShiftRightUnsigned) tsExpr:200 " >>> " tsExpr:201 : tsExpr

-- Relational operators (left associative)
syntax:180 (name := exprLessThan) tsExpr:180 " < " tsExpr:181 : tsExpr
syntax:180 (name := exprGreaterThan) tsExpr:180 " > " tsExpr:181 : tsExpr
syntax:180 (name := exprLessThanOrEqual) tsExpr:180 " <= " tsExpr:181 : tsExpr
syntax:180 (name := exprGreaterThanOrEqual) tsExpr:180 " >= " tsExpr:181 : tsExpr
syntax:180 (name := exprInstanceof) tsExpr:180 " instanceof " tsExpr:181 : tsExpr
syntax:180 (name := exprIn) tsExpr:180 " in " tsExpr:181 : tsExpr

-- Equality operators (left associative)
syntax:160 (name := exprEqual) tsExpr:160 " == " tsExpr:161 : tsExpr
syntax:160 (name := exprNotEqual) tsExpr:160 " != " tsExpr:161 : tsExpr
syntax:160 (name := exprStrictEqual) tsExpr:160 " === " tsExpr:161 : tsExpr
syntax:160 (name := exprStrictNotEqual) tsExpr:160 " !== " tsExpr:161 : tsExpr

-- Bitwise operators (left associative)
syntax:140 (name := exprBitwiseAnd) tsExpr:140 " & " tsExpr:141 : tsExpr
syntax:120 (name := exprBitwiseXor) tsExpr:120 " ^ " tsExpr:121 : tsExpr
syntax:100 (name := exprBitwiseOr) tsExpr:100 " | " tsExpr:101 : tsExpr

-- Logical operators (left associative)
syntax:80 (name := exprLogicalAnd) tsExpr:80 " && " tsExpr:81 : tsExpr
syntax:60 (name := exprLogicalOr) tsExpr:60 " || " tsExpr:61 : tsExpr
syntax:60 (name := exprNullishCoalescing) tsExpr:60 " ?? " tsExpr:61 : tsExpr

-- Conditional operator (right associative)
syntax:40 (name := exprConditional) tsExpr:41 " ? " tsExpr:40 " : " tsExpr:40 : tsExpr

-- Assignment operators (right associative)
syntax:20 (name := exprAssign) tsExpr:500 " = " tsExpr:20 : tsExpr
syntax:20 (name := exprAssignAdd) tsExpr:500 " += " tsExpr:20 : tsExpr
syntax:20 (name := exprAssignSubtract) tsExpr:500 " -= " tsExpr:20 : tsExpr
syntax:20 (name := exprAssignMultiply) tsExpr:500 " *= " tsExpr:20 : tsExpr
syntax:20 (name := exprAssignDivide) tsExpr:500 " /= " tsExpr:20 : tsExpr
syntax:20 (name := exprAssignModulo) tsExpr:500 " %= " tsExpr:20 : tsExpr
syntax:20 (name := exprAssignPower) tsExpr:500 " **= " tsExpr:20 : tsExpr
syntax:20 (name := exprAssignShiftLeft) tsExpr:500 " <<= " tsExpr:20 : tsExpr
syntax:20 (name := exprAssignShiftRight) tsExpr:500 " >>= " tsExpr:20 : tsExpr
syntax:20 (name := exprAssignShiftRightUnsigned) tsExpr:500 " >>>= " tsExpr:20 : tsExpr
syntax:20 (name := exprAssignBitwiseAnd) tsExpr:500 " &= " tsExpr:20 : tsExpr
syntax:20 (name := exprAssignBitwiseXor) tsExpr:500 " ^= " tsExpr:20 : tsExpr
syntax:20 (name := exprAssignBitwiseOr) tsExpr:500 " |= " tsExpr:20 : tsExpr
syntax:20 (name := exprAssignLogicalAnd) tsExpr:500 " &&= " tsExpr:20 : tsExpr
syntax:20 (name := exprAssignLogicalOr) tsExpr:500 " ||= " tsExpr:20 : tsExpr
syntax:20 (name := exprAssignNullishCoalescing) tsExpr:500 " ??= " tsExpr:20 : tsExpr

-- Type assertions
syntax:30 (name := exprAsAssertion) tsExpr:30 " as " tsType : tsExpr
syntax:30 (name := exprAngleAssertion) atomic("<" tsType ">") tsExpr:30 : tsExpr

-- Comma operator (lowest precedence)
syntax:10 (name := exprComma) tsExpr:10 ", " tsExpr:11 : tsExpr

-- Array elements (for array literals)
syntax (name := arrayElementValue) tsExpr : tsArrayElement
syntax (name := arrayElementSpread) "..." tsExpr : tsArrayElement

-- Object members (for object literals)
syntax (name := objMemberProperty) (identParameter <|> (str "?"?) <|> ("[" tsExpr "]" "?"?)) ": " tsExpr : tsObjectMember
syntax (name := objMemberSpread) "..." tsExpr : tsObjectMember
syntax (name := objMemberShorthand) identLabel : tsObjectMember  -- Shorthand property

syntax (name := objMemberMethod)
  identLabel "(" tsParameter,*,? ")" (": " tsType)? ppSpace tsBlock : tsObjectMember  -- Method

syntax (name := objMemberGetter)
  &"get " (identLabel <|> str) "(" ")" (": " tsType)? ppSpace tsBlock : tsObjectMember     -- Getter

syntax (name := objMemberSetter)
  &"set " (identLabel <|> str) "(" tsParameter ")" (": " tsType)? ppSpace tsBlock : tsObjectMember  -- Setter

syntax (name := objMemberAsyncMethod)
  "async " identLabel "(" tsParameter,*,? ")" (": " tsType)? ppSpace tsBlock : tsObjectMember  -- Async method

syntax (name := objMemberGeneratorMethod)
  "*" identLabel "(" tsParameter,*,? ")" (": " tsType)? ppSpace tsBlock : tsObjectMember  -- Generator method

syntax (name := objMemberAsyncGeneratorMethod)
  "async" "* " identLabel "(" tsParameter,*,? ")" (": " tsType)? ppSpace tsBlock : tsObjectMember  -- Async generator method

-- Parameters
syntax (name := parameterNormal) identParameter (": " tsType)? (" = " tsExpr)? : tsParameter
syntax (name := parameterRest) "..." identLabel (": " tsType)? : tsParameter

/-!
## Statement System

TypeScript statements include all JavaScript statements plus TypeScript-specific constructs
like type annotations and accessibility modifiers.
-/

-- Expression statement
syntax (name := stmtExpr) tsExpr endSemi : tsStmt

-- Variable declarations
syntax (name := bindingVar) &"var " identLabel (": " tsType)? (" = " tsExpr)? : tsBinding
syntax (name := bindingLet) &"let " identLabel (": " tsType)? (" = " tsExpr)? : tsBinding
syntax (name := bindingConst) &"const " identLabel (": " tsType)? (" = " tsExpr)? : tsBinding

syntax (name := stmtVarDecl) tsBinding (", " tsBinding)* endSemi : tsStmt

-- Block statement
syntax (name := blockStmt) "{" tsStmt* "}" : tsBlock
syntax (name := stmtBlock) tsBlock : tsStmt

-- If statement
syntax (name := stmtIf) &"if " "(" tsExpr ")" tsStmt (&" else " tsStmt)? : tsStmt

-- Switch statement
syntax (name := stmtSwitch) "switch " "(" tsExpr ") " "{" tsCaseClause* "}" : tsStmt

-- Case clauses
syntax (name := caseClause) &"case " tsExpr ": " tsStmt* : tsCaseClause
syntax (name := defaultClause) &"default" ": " tsStmt* : tsCaseClause

-- Iteration statements
syntax (name := stmtWhile) &"while " "(" tsExpr ")" ppSpace tsStmt : tsStmt
syntax (name := stmtDoWhile) &"do " tsStmt &"while " "(" tsExpr ")" endSemi : tsStmt

syntax (name := stmtFor)
  &"for " "(" (tsBinding <|> tsExpr)? ";" (tsExpr)? ";" (tsExpr)? ")" ppSpace tsStmt : tsStmt

syntax (name := stmtForIn)
  &"for " "(" ("var " <|> "let " <|> "const ") identLabel (": " tsType)? &" in " tsExpr ")" ppSpace tsStmt : tsStmt

syntax (name := stmtForOf)
  &"for " "(" ("var " <|> "let " <|> "const ") identLabel (": " tsType)? " of " tsExpr ")" ppSpace tsStmt : tsStmt

syntax (name := stmtForAwaitOf)
  &"for " "await " "(" ("var " <|> "let " <|> "const ") identLabel (": " tsType)? " of " tsExpr ")" ppSpace tsStmt : tsStmt

-- Jump statements
syntax (name := stmtBreak) &"break" (ppSpace identLabel)? endSemi : tsStmt
syntax (name := stmtContinue) &"continue" (ppSpace identLabel)? endSemi : tsStmt
syntax (name := stmtReturn) &"return" (ppSpace tsExpr)? endSemi : tsStmt
syntax (name := stmtThrow) &"throw " tsExpr endSemi : tsStmt

-- Try statement
syntax (name := stmtTry) &"try " tsBlock (tsCatchClause)? (&" finally " tsBlock)? : tsStmt

-- Catch clause
syntax (name := catchClause) &"catch " ("(" identLabel (": " tsType)? ")")? ppSpace tsBlock : tsCatchClause

-- Labeled statement
syntax (name := stmtLabeled) atomic(identLabel ": ") tsStmt : tsStmt

-- With statement (discouraged but valid)
syntax (name := stmtWith) &"with " "(" tsExpr ")" ppSpace tsStmt : tsStmt

-- Debugger statement
syntax (name := stmtDebugger) "debugger" endSemi : tsStmt

-- Empty statement
syntax (name := stmtEmpty) ";" : tsStmt

/-!
## Declaration System

TypeScript declarations include functions, classes, interfaces, enums, type aliases,
and namespace/module declarations with full TypeScript-specific features.
-/

-- Modifiers
syntax (name := modPublic) "public" : tsModifier
syntax (name := modPrivate) &"private" : tsModifier
syntax (name := modProtected) &"protected" : tsModifier
syntax (name := modStatic) "static" : tsModifier
syntax (name := modReadonly) "readonly" : tsModifier
syntax (name := modAbstract) "abstract" : tsModifier
syntax (name := modAsync) "async" : tsModifier
syntax (name := modExport) &"export" : tsModifier
syntax (name := modDeclare) "declare" : tsModifier
syntax (name := modConst) &"const" : tsModifier

-- Decorators
syntax (name := decorator) "@" tsExpr : tsDecorator

-- Function declarations
syntax (name := declFunction)
  (tsDecorator ppSpace)* (tsModifier ppSpace)*
  "function " identLabel ("<" tsTypeParameter,+ ">")? "(" tsParameter,*,? ")" (": " tsType)?
  (ppSpace tsBlock <|> endSemi) : tsDecl

-- Generator function declarations
syntax (name := declGeneratorFunction)
  (tsDecorator ppSpace)* (tsModifier ppSpace)*
  "function" "* " identLabel ("<" tsTypeParameter,+ ">")? "(" tsParameter,*,? ")" (": " tsType)?
  (ppSpace tsBlock <|> endSemi) : tsDecl

-- Class declarations
syntax (name := declClass)
  (tsDecorator ppSpace)* (tsModifier ppSpace)*
  &"class " identLabel ("<" tsTypeParameter,+ ">")? (&" extends " tsType)? (" implements " tsType,+)? ppSpace
  "{" tsClassMember* "}" : tsDecl

-- Interface declarations
syntax (name := declInterface)
  (tsModifier ppSpace)*
  &"interface " identLabel ("<" tsTypeParameter,+ ">")? (&" extends " tsType,+)? ppSpace
  "{" tsInterfaceMember* "}" : tsDecl

-- Type alias declarations
syntax (name := declTypeAlias) (tsModifier ppSpace)*
  &"type " identLabel ("<" tsTypeParameter,+ ">")? " = " tsType endSemi : tsDecl

-- Enum declarations
syntax (name := declEnum)
  (tsModifier ppSpace)*
  (&"const ")? "enum " identLabel ppSpace "{" tsEnumMember,*,? "}" : tsDecl

-- Namespace/module declarations
syntax (name := declNamespace)
  (tsModifier ppSpace)*
  &"namespace " identNoConfusion ppSpace "{" tsModuleMember* "}" : tsDecl

syntax (name := declModule)
  (tsModifier ppSpace)*
  &"module " identNoConfusion ppSpace "{" tsModuleMember* "}" : tsDecl

-- Variable declarations (top-level)
syntax (name := declVariable) (tsModifier ppSpace)* tsBinding (", " tsBinding)* endSemi : tsDecl

-- Class members
syntax (name := classMemberProperty)
  (tsDecorator ppSpace)* (tsModifier ppSpace)*
  identLabel (noWs "?")? (": " tsType)? (" = " tsExpr)? endSemi : tsClassMember  -- Property

syntax (name := classMemberMethod)
  (tsDecorator ppSpace)* (tsModifier ppSpace)*
  identLabel ("<" tsTypeParameter,+ ">")? "(" tsParameter,*,? ")" (": " tsType)?
  (ppSpace tsBlock <|> endSemi) : tsClassMember  -- Method

syntax (name := classMemberConstructor)
  (tsDecorator ppSpace)* (tsModifier ppSpace)*
  &"constructor " "(" tsParameter,*,? ")" ppSpace tsBlock : tsClassMember  -- Constructor

syntax (name := classMemberGetter)
  (tsDecorator ppSpace)* (tsModifier ppSpace)*
  &"get " identLabel "(" ")" (": " tsType)? ppSpace tsBlock : tsClassMember  -- Getter

syntax (name := classMemberSetter)
  (tsDecorator ppSpace)* (tsModifier ppSpace)*
  &"set " identLabel "(" tsParameter ")" ppSpace tsBlock : tsClassMember  -- Setter

syntax (name := classMemberGeneratorMethod)
  (tsDecorator ppSpace)* (tsModifier ppSpace)*
  "*" identLabel ("<" tsTypeParameter,+ ">")? "(" tsParameter,*,? ")" (": " tsType)? ppSpace tsBlock : tsClassMember  -- Generator method

syntax (name := classMemberIndexSignature)
  "[" identLabel ": " (&"string" <|> &"number" <|> &"symbol") "]" ": " tsType endSemi : tsClassMember  -- Index signature

-- Interface members
syntax (name := interfaceMemberProperty)
  identParameter ": " tsType endSemi : tsInterfaceMember  -- Property signature

syntax (name := interfaceMemberMethod)
  identLabel ("<" tsTypeParameter,+ ">")? "(" tsParameter,*,? ")" ": " tsType endSemi : tsInterfaceMember  -- Method signature

syntax (name := interfaceMemberConstructor)
  "new" "(" tsParameter,*,? ")" ": " tsType endSemi : tsInterfaceMember  -- Constructor signature

syntax (name := interfaceMemberCall)
  "(" tsParameter,*,? ")" ": " tsType endSemi : tsInterfaceMember  -- Call signature

syntax (name := interfaceMemberIndex)
  "[" identLabel ": " (&"string" <|> &"number" <|> &"symbol") "]" ": " tsType endSemi : tsInterfaceMember  -- Index signature

-- Enum members
syntax (name := enumMember) identLabel (" = " tsExpr)? : tsEnumMember

/-!
## Import/Export System

TypeScript module system supporting ES6+ import/export syntax with TypeScript-specific
extensions for type-only imports and exports.
-/

-- Module specifiers
syntax (name := moduleSpecifier) str : tsModuleSpecifier

-- Import clauses
syntax (name := importDefault) identLabel : tsImportClause  -- Default import
syntax (name := importNamed) "{" identLabel,+ "}" : tsImportClause  -- Named imports
syntax (name := importNamedAlias) "{" (identLabel " as " identLabel),+ "}" : tsImportClause  -- Named imports with aliases
syntax (name := importNamespace) "* " "as " identLabel : tsImportClause  -- Namespace import
syntax (name := importDefaultNamed) identLabel ", " "{" identLabel,+ "}" : tsImportClause  -- Default + named
syntax (name := importDefaultNamespace) identLabel ", " "*" " as " identLabel : tsImportClause  -- Default + namespace

-- Export clauses
syntax (name := exportNamed) "{" identLabel,+ "}" : tsExportClause  -- Named exports
syntax (name := exportNamedAlias) "{" (identLabel " as " identLabel),+ "}" : tsExportClause  -- Named exports with aliases
syntax (name := exportAll) "*" : tsExportClause  -- Re-export all
syntax (name := exportAllAs) "* " "as " identLabel : tsExportClause  -- Re-export as namespace

-- Import statements
syntax (name := stmtImport) &"import " tsImportClause &" from " tsModuleSpecifier endSemi : tsStmt
syntax (name := stmtImportType) &"import " (&"type ")? tsImportClause " from " tsModuleSpecifier endSemi : tsStmt  -- Type-only import
syntax (name := stmtImportSideEffect) &"import " tsModuleSpecifier endSemi : tsStmt  -- Side-effect import
syntax (name := stmtImportTypeNamed) &"import " &"type " "{" identLabel,+ "}" &" from " tsModuleSpecifier endSemi : tsStmt  -- Type-only named import

-- Export statements
syntax (name := stmtExportDecl) &"export " tsDecl : tsStmt  -- Export declaration
syntax (name := stmtExportList) &"export " (&"type ")? tsExportClause (&" from " tsModuleSpecifier)? endSemi : tsStmt  -- Export list
syntax (name := stmtExportDefault) &"export " &"default " (atomic(tsExpr endSemi) <|> tsDecl) : tsStmt  -- Default export
syntax (name := stmtExportAssign) &"export " "= " tsExpr endSemi : tsStmt  -- Export assignment (CommonJS style)

-- Dynamic imports (expression)
syntax:1000 (name := exprDynamicImport) &"import" "(" tsExpr ")" : tsExpr

/-!
## JSX/TSX Support

Complete JSX/TSX syntax support for React and other JSX-based frameworks.
TSX elements can appear anywhere expressions are allowed.
-/

-- TSX attributes
syntax (name := tsxAttrValue) identLabel "=" (str <|> ("{" tsExpr "}")) : tsxAttribute  -- Attribute with value
syntax (name := tsxAttrBoolean) identLabel : tsxAttribute  -- Boolean attribute
syntax (name := tsxAttrSpread) "{" "..." tsExpr "}" : tsxAttribute  -- Spread attribute

-- TSX children
syntax (name := tsxChildElement) tsxElement : tsxChild
syntax (name := tsxChildExpr) "{" tsExpr "}" : tsxChild  -- TSX expression
syntax (name := tsxChildText) str : tsxChild  -- Text content

-- TSX elements
syntax (name := tsxFragment)
  atomic("<>") tsxChild* "</>" : tsxElement  -- Fragment

syntax (name := tsxSelfClosing)
  atomic("<" identNoConfusion) tsxAttribute* "/>" : tsxElement  -- Self-closing element

syntax (name := tsxElement)
  atomic("<" identNoConfusion) tsxAttribute* ">" tsxChild* "</" identNoConfusion ">" : tsxElement  -- Element with children

-- TSX as expressions
syntax:lead (name := exprTsx) tsxElement : tsExpr

/-!
## Top-Level Module Syntax

A TypeScript module consists of import statements, declarations, and export statements.
This provides the top-level syntax for complete TypeScript files.
-/

-- Module members (can be any declaration or statement)
syntax (name := moduleMemberDecl) tsDecl : tsModuleMember
syntax (name := moduleMemberStmt) tsStmt : tsModuleMember

syntax topLevelCmd := tsModuleMember

-- A sequence of module-level statements
syntax (name := topLevel) topLevelCmd* : tsModule

end TypeScript
