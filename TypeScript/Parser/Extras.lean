/-
TypeScript Parser Utilities
-/
import Lean.Parser

/-!
# TypeScript Parser Utilities

Common parser utilities and combinators for TypeScript syntax.
-/

open Lean Parser PrettyPrinter Formatter Parenthesizer

namespace TypeScript

def identSatsifyFn (expected : List String) (p : Name → Bool) : ParserFn := fun ctx st =>
  let startPos := st.pos
  let initStackSz := st.stackSize
  let st := tokenFn expected ctx st
  if st.hasError then st
  else if st.stxStack.size > 0 then
    match st.stxStack.back with
    | .ident _ _ n _ =>
      if p n then st else st.mkErrorsAt expected startPos initStackSz
    | _ => st.mkErrorsAt expected startPos initStackSz
  else
    st.mkErrorsAt expected startPos initStackSz

def identSatsifyNoAntiquot (expected : List String) (p : Name → Bool) : Parser where
  fn := identSatsifyFn expected p
  info := mkAtomicInfo "ident"

@[combinator_formatter identSatsifyNoAntiquot]
def identSatsifyNoAntiquot.formatter := Formatter.identNoAntiquot.formatter

@[combinator_parenthesizer identSatsifyNoAntiquot]
def identSatsifyNoAntiquot.parenthesizer := Parenthesizer.identNoAntiquot.parenthesizer

@[run_parser_attribute_hooks]
def identSatisfy (expected : List String) (p : Name → Bool) : Parser :=
  withAntiquot (mkAntiquot "ident" identKind) <| identSatsifyNoAntiquot expected p

/-- Parse a line of text (for comments). -/
partial def lineFn : ParserFn := fun c s =>
  let input := c.input
  let i := s.pos
  let rec go (pos : String.Pos) : String.Pos :=
    if h : input.atEnd pos then pos
    else
      let curr := input.get' pos h
      if curr == '\n' then pos
      else go (input.next' pos h)
  let endPos := go i
  s.setPos endPos

/-- Parse block comment body. -/
partial def blockCommentBodyFn : ParserFn := fun c s =>
  let input := c.input
  let i := s.pos
  if h : input.atEnd i then s.mkUnexpectedError "unterminated comment"
  else
    let curr := input.get' i h
    let i := input.next' i h
    if curr == '*' then
      if h' : input.atEnd i then s.mkUnexpectedError "unterminated comment"
      else
        let next := input.get' i h'
        if next == '/' then
          s.next' input i h'
        else
          blockCommentBodyFn c (s.setPos i)
    else
      blockCommentBodyFn c (s.setPos i)

def raw (fn : ParserFn) (trailingWs := false) : Parser where
  fn := rawFn fn trailingWs

@[combinator_formatter raw] def raw.formatter := visitAtom Name.anonymous
@[combinator_parenthesizer raw] def raw.parenthesizer := visitToken

def withAntiquot (p' p : Parser) (acceptLhs := false) : Parser where
  fn := withAntiquotFn p'.fn p.fn acceptLhs
  info := orelseInfo p'.info p.info

@[combinator_formatter withAntiquot]
def withAntiquot.formatter := Formatter.withAntiquot.formatter

@[combinator_parenthesizer withAntiquot]
def withAntiquot.parenthesizer := Parenthesizer.withAntiquot.parenthesizer

@[inherit_doc lineFn]
def lineNoAntiquot :=
  raw lineFn true

@[run_parser_attribute_hooks, inherit_doc lineFn]
def line : Parser :=
  withAntiquot (mkAntiquot "line" decl_name% (isPseudoKind := true)) lineNoAntiquot true

@[inherit_doc blockCommentBodyFn]
def blockCommentBodyNoAntiquot :=
  raw blockCommentBodyFn true

@[run_parser_attribute_hooks, inherit_doc blockCommentBodyFn]
def blockCommentBody : Parser :=
  withAntiquot (mkAntiquot "blockCommentBody" decl_name% (isPseudoKind := true)) blockCommentBodyNoAntiquot true

end TypeScript
