import Lean

/-! # Nix AST types and `[nix| ... |]` macro

This module defines the Nix expression AST and a macro that calls `rnix-json`
at compile time to parse Nix code into the AST.
-/

namespace Nix

mutual
inductive Expr where
  | int : Int → Expr
  | float : Float → Expr
  | string : String → Expr
  | stringInterp : List (String ⊕ Expr) → Expr
  | bool : Bool → Expr
  | null : Expr
  | var : String → Expr
  | path : String → Expr
  | list : List Expr → Expr
  | attrset : List Binding → Expr
  | recAttrset : List Binding → Expr
  | select : Expr → List String → Option Expr → Expr
  | apply : Expr → Expr → Expr
  | lambda : Param → Expr → Expr
  | letIn : List Binding → Expr → Expr
  | ifThenElse : Expr → Expr → Expr → Expr
  | withExpr : Expr → Expr → Expr
  | assert : Expr → Expr → Expr
  | binOp : String → Expr → Expr → Expr
  | unaryOp : String → Expr → Expr
  | hasAttr : Expr → List String → Expr
  | error : Expr

inductive Binding where
  | attr : List String → Expr → Binding
  | inheritB : Option Expr → List String → Binding

inductive Param where
  | ident : String → Param
  | pattern : List String → Bool → Option String → Param
end

deriving instance Inhabited for Expr
deriving instance Inhabited for Binding
deriving instance Inhabited for Param

mutual
partial def exprToString : Expr → String
  | .int n => s!"(int {n})"
  | .float n => s!"(float {n})"
  | .string s => s!"(string \"{s}\")"
  | .stringInterp _ => "(stringInterp ...)"
  | .bool b => s!"(bool {b})"
  | .null => "null"
  | .var s => s!"(var \"{s}\")"
  | .path s => s!"(path \"{s}\")"
  | .list l => s!"(list [{", ".intercalate (l.map exprToString)}])"
  | .attrset bs => s!"(attrset [{", ".intercalate (bs.map bindingToString)}])"
  | .recAttrset bs => s!"(rec_attrset [{", ".intercalate (bs.map bindingToString)}])"
  | .select e p _ => s!"(select {exprToString e} {p})"
  | .apply f a => s!"(apply {exprToString f} {exprToString a})"
  | .lambda p b => s!"(lambda {paramToString p} {exprToString b})"
  | .letIn bs b => s!"(let [{", ".intercalate (bs.map bindingToString)}] {exprToString b})"
  | .ifThenElse c t e => s!"(if {exprToString c} {exprToString t} {exprToString e})"
  | .withExpr n b => s!"(with {exprToString n} {exprToString b})"
  | .assert c b => s!"(assert {exprToString c} {exprToString b})"
  | .binOp op l r => s!"({op} {exprToString l} {exprToString r})"
  | .unaryOp op e => s!"({op} {exprToString e})"
  | .hasAttr e p => s!"(hasAttr {exprToString e} {p})"
  | .error => "error"

partial def bindingToString : Binding → String
  | .attr p v => s!"({p} = {exprToString v})"
  | .inheritB from_ names => s!"(inherit {match from_ with | none => "" | some e => s!"({exprToString e}) "}{names})"

partial def paramToString : Param → String
  | .ident s => s
  | .pattern args e at_ =>
    let argsStr := ", ".intercalate args
    let ellipsis := if e then ", ..." else ""
    let atStr := match at_ with | none => "" | some n => " @ " ++ n
    "{" ++ argsStr ++ ellipsis ++ atStr ++ "}"
end

instance : ToString Expr where toString := exprToString
instance : Repr Expr where reprPrec e _ := exprToString e

end Nix

-- JSON → Nix.Expr conversion

namespace Nix
open Lean in

mutual
partial def jsonToExpr (j : Json) : Except String Expr := do
  let type ← j.getObjValAs? String "type"
  match type with
  | "int" =>
    let v ← j.getObjValAs? Int "value"
    return .int v
  | "float" =>
    let v ← j.getObjValAs? Float "value"
    return .float v
  | "string" =>
    let v ← j.getObjValAs? String "value"
    return .string v
  | "string_interpolation" | "indent_string" =>
    let parts ← j.getObjValAs? (Array Json) "parts"
    let parts ← parts.toList.mapM fun p => do
      let ptype ← p.getObjValAs? String "type"
      match ptype with
      | "str_literal" =>
        let v ← p.getObjValAs? String "value"
        return Sum.inl v
      | "interpolation" =>
        let expr ← p.getObjVal? "expr"
        let e ← jsonToExpr expr
        return Sum.inr e
      | other => throw s!"unknown string part type: {other}"
    match parts with
    | [Sum.inl s] => return .string s
    | _ => return .stringInterp parts
  | "literal" =>
    let text ← j.getObjValAs? String "text"
    return .string text
  | "var" =>
    let name ← j.getObjValAs? String "name"
    match name with
    | "true" => return .bool true
    | "false" => return .bool false
    | "null" => return .null
    | n => return .var n
  | "path" =>
    let v ← j.getObjValAs? String "value"
    return .path v
  | "list" =>
    let elems ← j.getObjValAs? (Array Json) "elements"
    let elems ← elems.toList.mapM jsonToExpr
    return .list elems
  | "attrset" =>
    let bindings ← j.getObjValAs? (Array Json) "bindings"
    let bindings ← bindings.toList.mapM jsonToBinding
    return .attrset bindings
  | "rec_attrset" =>
    let bindings ← j.getObjValAs? (Array Json) "bindings"
    let bindings ← bindings.toList.mapM jsonToBinding
    return .recAttrset bindings
  | "select" =>
    let expr ← j.getObjVal? "expr" >>= jsonToExpr
    let pathJson ← j.getObjValAs? (Array Json) "path"
    let pathStrs ← pathJson.toList.mapM fun p =>
      match p.getStr? with
      | .ok s => pure s
      | .error _ => throw "expected string in select path"
    let dflt ← match j.getObjVal? "default" with
      | .ok (.null) => pure none
      | .ok v => some <$> jsonToExpr v
      | .error _ => pure none
    return .select expr pathStrs dflt
  | "apply" =>
    let func ← j.getObjVal? "function" >>= jsonToExpr
    let arg ← j.getObjVal? "argument" >>= jsonToExpr
    return .apply func arg
  | "lambda" =>
    let param ← j.getObjVal? "param" >>= jsonToParam
    let body ← j.getObjVal? "body" >>= jsonToExpr
    return .lambda param body
  | "let_in" =>
    let bindings ← j.getObjValAs? (Array Json) "bindings"
    let bindings ← bindings.toList.mapM jsonToBinding
    let body ← j.getObjVal? "body" >>= jsonToExpr
    return .letIn bindings body
  | "if_then_else" =>
    let cond ← j.getObjVal? "condition" >>= jsonToExpr
    let thenE ← j.getObjVal? "then" >>= jsonToExpr
    let elseE ← j.getObjVal? "else" >>= jsonToExpr
    return .ifThenElse cond thenE elseE
  | "with" =>
    let nsJson ← j.getObjVal? "namespace"
    let nsExpr ← jsonToExpr nsJson
    let body ← j.getObjVal? "body" >>= jsonToExpr
    return .withExpr nsExpr body
  | "assert" =>
    let cond ← j.getObjVal? "condition" >>= jsonToExpr
    let body ← j.getObjVal? "body" >>= jsonToExpr
    return .assert cond body
  | "binop" =>
    let op ← j.getObjValAs? String "op"
    let lhs ← j.getObjVal? "lhs" >>= jsonToExpr
    let rhs ← j.getObjVal? "rhs" >>= jsonToExpr
    return .binOp op lhs rhs
  | "unaryop" =>
    let op ← j.getObjValAs? String "op"
    let operand ← j.getObjVal? "operand" >>= jsonToExpr
    return .unaryOp op operand
  | "has_attr" =>
    let expr ← j.getObjVal? "expr" >>= jsonToExpr
    let pathJson ← j.getObjValAs? (Array Json) "path"
    let pathStrs ← pathJson.toList.mapM fun p =>
      match p.getStr? with
      | .ok s => pure s
      | .error _ => throw "expected string in has_attr path"
    return .hasAttr expr pathStrs
  | "legacy_let" =>
    let bindings ← j.getObjValAs? (Array Json) "bindings"
    let bindings ← bindings.toList.mapM jsonToBinding
    return .letIn bindings .null
  | "error" => return .error
  | other => throw s!"unknown expr type: {other}"

partial def jsonToBinding (j : Json) : Except String Binding := do
  let type ← j.getObjValAs? String "type"
  match type with
  | "binding" =>
    let pathJson ← j.getObjValAs? (Array Json) "path"
    let pathStrs ← pathJson.toList.mapM fun p =>
      match p.getStr? with
      | .ok s => pure s
      | .error _ => throw "expected string in binding path"
    let value ← j.getObjVal? "value" >>= jsonToExpr
    return .attr pathStrs value
  | "inherit" =>
    let fromExpr ← match j.getObjVal? "from" with
      | .ok (.null) => pure none
      | .ok v => some <$> jsonToExpr v
      | .error _ => pure none
    let names ← j.getObjValAs? (Array String) "names"
    return .inheritB fromExpr names.toList
  | other => throw s!"unknown binding type: {other}"

partial def jsonToParam (j : Json) : Except String Param := do
  let type ← j.getObjValAs? String "type"
  match type with
  | "ident" =>
    let name ← j.getObjValAs? String "name"
    return .ident name
  | "pattern" =>
    let args ← j.getObjValAs? (Array String) "args"
    let ellipsis ← j.getObjValAs? Bool "ellipsis"
    let atName ← match j.getObjVal? "at" with
      | .ok (.null) => pure none
      | .ok (.str s) => pure (some s)
      | _ => pure none
    return .pattern args.toList ellipsis atName
  | other => throw s!"unknown param type: {other}"
end

end Nix

-- Compile-time macro

open Lean Elab Term in

mutual
private partial def exprToSyntax (e : Nix.Expr) : TermElabM (TSyntax `term) := do
  match e with
  | .int n =>
    let nLit := Syntax.mkNumLit (toString n.natAbs)
    if n ≥ 0 then `(Nix.Expr.int $nLit)
    else `(Nix.Expr.int (-$nLit))
  | .float _ => `(Nix.Expr.float 0.0)
  | .string s => `(Nix.Expr.string $(quote s))
  | .stringInterp parts => do
    let partsSyn ← parts.mapM fun p =>
      match p with
      | .inl s => `(Sum.inl $(quote s))
      | .inr e => do let e ← exprToSyntax e; `(Sum.inr $e)
    let arr := partsSyn.toArray
    `(Nix.Expr.stringInterp [$[$arr],*])
  | .bool b => `(Nix.Expr.bool $(quote b))
  | .null => `(Nix.Expr.null)
  | .var name => `(Nix.Expr.var $(quote name))
  | .path p => `(Nix.Expr.path $(quote p))
  | .list elems => do
    let syns ← elems.mapM exprToSyntax
    let arr := syns.toArray
    `(Nix.Expr.list [$[$arr],*])
  | .attrset bindings => do
    let syns ← bindings.mapM bindingToSyntax
    let arr := syns.toArray
    `(Nix.Expr.attrset [$[$arr],*])
  | .recAttrset bindings => do
    let syns ← bindings.mapM bindingToSyntax
    let arr := syns.toArray
    `(Nix.Expr.recAttrset [$[$arr],*])
  | .select expr path dflt => do
    let eSyn ← exprToSyntax expr
    let pathArr := (path.map quote).toArray
    match dflt with
    | none => `(Nix.Expr.select $eSyn [$[$pathArr],*] none)
    | some d => do let dSyn ← exprToSyntax d; `(Nix.Expr.select $eSyn [$[$pathArr],*] (some $dSyn))
  | .apply f a => do
    let fSyn ← exprToSyntax f
    let aSyn ← exprToSyntax a
    `(Nix.Expr.apply $fSyn $aSyn)
  | .lambda param body => do
    let pSyn ← paramToSyntax param
    let bSyn ← exprToSyntax body
    `(Nix.Expr.lambda $pSyn $bSyn)
  | .letIn bindings body => do
    let syns ← bindings.mapM bindingToSyntax
    let arr := syns.toArray
    let bodySyn ← exprToSyntax body
    `(Nix.Expr.letIn [$[$arr],*] $bodySyn)
  | .ifThenElse c t e => do
    let cSyn ← exprToSyntax c
    let tSyn ← exprToSyntax t
    let eSyn ← exprToSyntax e
    `(Nix.Expr.ifThenElse $cSyn $tSyn $eSyn)
  | .withExpr ns body => do
    let nsSyn ← exprToSyntax ns
    let bSyn ← exprToSyntax body
    `(Nix.Expr.withExpr $nsSyn $bSyn)
  | .assert c body => do
    let cSyn ← exprToSyntax c
    let bSyn ← exprToSyntax body
    `(Nix.Expr.assert $cSyn $bSyn)
  | .binOp op l r => do
    let lSyn ← exprToSyntax l
    let rSyn ← exprToSyntax r
    `(Nix.Expr.binOp $(quote op) $lSyn $rSyn)
  | .unaryOp op e => do
    let eSyn ← exprToSyntax e
    `(Nix.Expr.unaryOp $(quote op) $eSyn)
  | .hasAttr expr path => do
    let eSyn ← exprToSyntax expr
    let pathArr := (path.map quote).toArray
    `(Nix.Expr.hasAttr $eSyn [$[$pathArr],*])
  | .error => `(Nix.Expr.error)

private partial def bindingToSyntax (b : Nix.Binding) : TermElabM (TSyntax `term) := do
  match b with
  | .attr path value => do
    let pathArr := (path.map quote).toArray
    let vSyn ← exprToSyntax value
    `(Nix.Binding.attr [$[$pathArr],*] $vSyn)
  | .inheritB fromExpr names => do
    let namesArr := (names.map quote).toArray
    match fromExpr with
    | none => `(Nix.Binding.inheritB none [$[$namesArr],*])
    | some f => do let fSyn ← exprToSyntax f; `(Nix.Binding.inheritB (some $fSyn) [$[$namesArr],*])

private partial def paramToSyntax (p : Nix.Param) : TermElabM (TSyntax `term) := do
  match p with
  | .ident name => `(Nix.Param.ident $(quote name))
  | .pattern args ellipsis atName => do
    let argsArr := (args.map quote).toArray
    match atName with
    | none => `(Nix.Param.pattern [$[$argsArr],*] $(quote ellipsis) none)
    | some n => `(Nix.Param.pattern [$[$argsArr],*] $(quote ellipsis) (some $(quote n)))
end

open Lean Elab Term in
private def parseNixCode (code : String) : TermElabM (TSyntax `term) := do
  let result ← IO.Process.output { cmd := "rnix-json" } (input? := some code)
  if result.exitCode != 0 then
    throwError "rnix-json failed: {result.stderr}"
  match Lean.Json.parse result.stdout with
  | .error e => throwError "JSON parse error: {e}"
  | .ok json =>
    match Nix.jsonToExpr json with
    | .error e => throwError "AST conversion error: {e}"
    | .ok expr => exprToSyntax expr

syntax (name := nixQuot) "[nix|" str "|]" : term

open Lean Elab Term in
@[term_elab nixQuot]
def elabNix : TermElab := fun stx _expectedType? => do
  let code := stx[1].isStrLit?.getD ""
  let syn ← parseNixCode code
  elabTerm syn _expectedType?

syntax (name := nixFile) "[nix_file|" str "|]" : term

open Lean Elab Term in
@[term_elab nixFile]
def elabNixFile : TermElab := fun stx _expectedType? => do
  let path := stx[1].isStrLit?.getD ""
  let code ← IO.FS.readFile path
  let syn ← parseNixCode code
  elabTerm syn _expectedType?
