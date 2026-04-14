use rnix::ast::{self, HasEntry, Expr};
use rnix::SyntaxKind;
use rowan::ast::AstNode;
use serde_json::{json, Value};
use std::io::Read;

fn expr_to_json(expr: ast::Expr) -> Value {
    match expr {
        Expr::Literal(lit) => {
            if let Some(tok) = lit.syntax().first_token() {
                match tok.kind() {
                    SyntaxKind::TOKEN_INTEGER => json!({"type": "int", "value": tok.text().parse::<i64>().unwrap_or(0)}),
                    SyntaxKind::TOKEN_FLOAT => json!({"type": "float", "value": tok.text().parse::<f64>().unwrap_or(0.0)}),
                    _ => json!({"type": "literal", "text": tok.text().to_string()}),
                }
            } else {
                json!({"type": "literal", "text": ""})
            }
        }
        Expr::Str(s) => {
            let parts: Vec<Value> = s.parts().map(|p| interp_part_to_json(p)).collect();
            if parts.len() == 1 {
                if let Some(obj) = parts[0].as_object() {
                    if obj.get("type").and_then(|t| t.as_str()) == Some("str_literal") {
                        return json!({"type": "string", "value": obj["value"]});
                    }
                }
            }
            json!({"type": "string_interpolation", "parts": parts})
        }
        Expr::Path(p) => {
            json!({"type": "path", "value": p.syntax().text().to_string().trim().to_string()})
        }
        Expr::Ident(id) => {
            json!({"type": "var", "name": id.to_string()})
        }
        Expr::List(l) => {
            let items: Vec<Value> = l.items().map(expr_to_json).collect();
            json!({"type": "list", "elements": items})
        }
        Expr::AttrSet(a) => {
            let rec = a.rec_token().is_some();
            let entries: Vec<Value> = a.entries().map(entry_to_json).collect();
            if rec {
                json!({"type": "rec_attrset", "bindings": entries})
            } else {
                json!({"type": "attrset", "bindings": entries})
            }
        }
        Expr::Select(s) => {
            let e = s.expr().map(expr_to_json);
            let attrpath = s.attrpath().map(attrpath_to_json);
            let default = s.default_expr().map(expr_to_json);
            json!({"type": "select", "expr": e, "path": attrpath, "default": default})
        }
        Expr::Apply(a) => {
            let func = a.lambda().map(expr_to_json);
            let arg = a.argument().map(expr_to_json);
            json!({"type": "apply", "function": func, "argument": arg})
        }
        Expr::Lambda(l) => {
            let body = l.body().map(expr_to_json);
            let param = l.param().map(param_to_json);
            json!({"type": "lambda", "param": param, "body": body})
        }
        Expr::LetIn(l) => {
            let body = l.body().map(expr_to_json);
            let bindings: Vec<Value> = l.entries().map(entry_to_json).collect();
            json!({"type": "let_in", "bindings": bindings, "body": body})
        }
        Expr::IfElse(i) => {
            let cond = i.condition().map(expr_to_json);
            let then_body = i.body().map(expr_to_json);
            let else_body = i.else_body().map(expr_to_json);
            json!({"type": "if_then_else", "condition": cond, "then": then_body, "else": else_body})
        }
        Expr::With(w) => {
            let namespace = w.namespace().map(expr_to_json);
            let body = w.body().map(expr_to_json);
            json!({"type": "with", "namespace": namespace, "body": body})
        }
        Expr::Assert(a) => {
            let cond = a.condition().map(expr_to_json);
            let body = a.body().map(expr_to_json);
            json!({"type": "assert", "condition": cond, "body": body})
        }
        Expr::BinOp(b) => {
            let lhs = b.lhs().map(expr_to_json);
            let rhs = b.rhs().map(expr_to_json);
            let op = b.operator().map(|op| format!("{:?}", op)).unwrap_or_default();
            json!({"type": "binop", "op": op, "lhs": lhs, "rhs": rhs})
        }
        Expr::UnaryOp(u) => {
            let operand = u.expr().map(expr_to_json);
            let op = u.operator().map(|op| format!("{:?}", op)).unwrap_or_default();
            json!({"type": "unaryop", "op": op, "operand": operand})
        }
        Expr::HasAttr(h) => {
            let e = h.expr().map(expr_to_json);
            let attrpath = h.attrpath().map(attrpath_to_json);
            json!({"type": "has_attr", "expr": e, "path": attrpath})
        }
        Expr::Paren(p) => {
            if let Some(inner) = p.expr() {
                expr_to_json(inner)
            } else {
                json!(null)
            }
        }
        Expr::Root(r) => {
            if let Some(inner) = r.expr() {
                expr_to_json(inner)
            } else {
                json!(null)
            }
        }
        Expr::LegacyLet(l) => {
            let bindings: Vec<Value> = l.entries().map(entry_to_json).collect();
            json!({"type": "legacy_let", "bindings": bindings})
        }
        Expr::Error(_) => json!({"type": "error"}),
    }
}

fn interp_part_to_json(part: ast::InterpolPart<ast::StrContent>) -> Value {
    match part {
        ast::InterpolPart::Literal(s) => {
            use rnix::ast::AstToken;
            json!({"type": "str_literal", "value": s.syntax().text().to_string()})
        }
        ast::InterpolPart::Interpolation(interp) => {
            let e = interp.expr().map(expr_to_json);
            json!({"type": "interpolation", "expr": e})
        }
    }
}

fn entry_to_json(entry: ast::Entry) -> Value {
    match entry {
        ast::Entry::AttrpathValue(av) => {
            let path = av.attrpath().map(attrpath_to_json);
            let value = av.value().map(expr_to_json);
            json!({"type": "binding", "path": path, "value": value})
        }
        ast::Entry::Inherit(inh) => {
            let from = inh.from().and_then(|f| f.expr()).map(expr_to_json);
            let names: Vec<String> = inh.attrs().map(|a| a.to_string()).collect();
            json!({"type": "inherit", "from": from, "names": names})
        }
    }
}

fn attrpath_to_json(ap: ast::Attrpath) -> Value {
    let parts: Vec<Value> = ap.attrs().map(|attr| {
        match attr {
            ast::Attr::Ident(id) => json!(id.to_string()),
            ast::Attr::Str(s) => {
                use rnix::ast::AstToken;
                let text: String = s.parts().filter_map(|part| match part {
                    ast::InterpolPart::Literal(l) => Some(l.syntax().text().to_string()),
                    _ => None,
                }).collect();
                json!(text)
            }
            ast::Attr::Dynamic(d) => {
                let e = d.expr().map(expr_to_json);
                json!({"dynamic": e})
            }
        }
    }).collect();
    json!(parts)
}

fn param_to_json(param: ast::Param) -> Value {
    match param {
        ast::Param::IdentParam(ip) => {
            json!({"type": "ident", "name": ip.ident().map(|i| i.to_string())})
        }
        ast::Param::Pattern(pat) => {
            let entries: Vec<String> = pat.pat_entries()
                .filter_map(|e| e.ident().map(|i| i.to_string()))
                .collect();
            let ellipsis = pat.ellipsis_token().is_some();
            let at = pat.pat_bind().and_then(|b| b.ident()).map(|i| i.to_string());
            json!({"type": "pattern", "args": entries, "ellipsis": ellipsis, "at": at})
        }
    }
}

fn main() {
    let mut input = String::new();

    let args: Vec<String> = std::env::args().collect();
    if args.len() > 1 {
        input = std::fs::read_to_string(&args[1]).unwrap_or_else(|e| {
            eprintln!("Error reading file {}: {}", args[1], e);
            std::process::exit(1);
        });
    } else {
        std::io::stdin()
            .read_to_string(&mut input)
            .expect("Failed to read stdin");
    }

    let parse = rnix::Root::parse(&input);

    let errors: Vec<String> = parse.errors().iter().map(|e| format!("{}", e)).collect();
    if !errors.is_empty() {
        eprintln!("Parse errors:");
        for e in &errors {
            eprintln!("  {}", e);
        }
        std::process::exit(1);
    }

    let root = ast::Root::cast(parse.syntax()).unwrap();
    let root_expr = ast::Expr::Root(root);
    let json = expr_to_json(root_expr);
    println!("{}", serde_json::to_string_pretty(&json).unwrap());
}
