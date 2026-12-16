use std::fmt::Write;

use lutra_bin::ir;
use lutra_compiler::pr;

use crate::rust::Context;
use crate::rust::types;

/// Writes a trait for implementing functions of a module natively,
/// and an adapter that exposes an implementation as `lutra_runner::ExternalModule`.
#[rustfmt::skip::macros(writeln)]
#[rustfmt::skip::macros(write)]
pub fn write_functions(
    w: &mut impl Write,
    functions: &[(&String, ir::TyFunction)],
    ctx: &mut Context,
) -> Result<(), std::fmt::Error> {
    if functions.is_empty() {
        return Ok(());
    }
    let lutra_bin = ctx.options.lutra_bin_path.clone();
    let lutra_runner = ctx.options.lutra_runner_path.clone();

    // trait
    writeln!(w, "/// Native implementation of functions of this module.")?;
    writeln!(w, "///")?;
    writeln!(w, "/// Wrap an implementation in [Module] to register it into a runner.")?;
    writeln!(w, "///")?;
    writeln!(w, "/// Returning an error causes a panic, which reports only the error message.")?;
    writeln!(w, "pub trait Functions {{")?;
    for (name, func) in functions {
        let param_names = param_names(name, func, ctx);

        writeln!(w)?;
        writeln!(w, "    fn {name}(")?;
        writeln!(w, "        &self,")?;
        for (param, param_name) in func.params.iter().zip(&param_names) {
            write!(w, "        {param_name}: ")?;
            types::write_ty_ref(w, param, false, ctx)?;
            writeln!(w, ",")?;
        }
        write!(w, "    ) -> Result<")?;
        types::write_ty_ref(w, &func.body, false, ctx)?;
        writeln!(w, ", {lutra_runner}::BoxError>;")?;
    }
    writeln!(w, "}}\n")?;

    // adapter
    writeln!(w, "/// Adapts an implementation of [Functions] to a [{lutra_runner}::ExternalModule].")?;
    writeln!(w, "pub struct Module<T>(pub T);\n")?;

    writeln!(w, "impl<T: Functions + Send + Sync + 'static> {lutra_runner}::ExternalModule for Module<T> {{")?;
    writeln!(w, "    fn path(&self) -> &str {{")?;
    writeln!(w, "        {:?}", external_module_path(functions[0].0, ctx))?;
    writeln!(w, "    }}\n")?;
    writeln!(w, "    fn into_functions(self) -> {lutra_bin}::vec::Vec<{lutra_runner}::ExternalFunction> {{")?;
    writeln!(w, "        #[allow(unused_imports)]")?;
    writeln!(w, "        use {lutra_bin}::{{Decode, Encode}};")?;
    writeln!(w)?;
    writeln!(w, "        let imp = ::std::sync::Arc::new(self.0);")?;
    writeln!(w, "        {lutra_bin}::vec::Vec::from([")?;
    for (name, func) in functions {
        let args: Vec<_> = (0..func.params.len()).map(|i| format!("arg{i}")).collect();

        writeln!(w, "            {{")?;
        writeln!(w, "                let imp = imp.clone();")?;
        writeln!(w, "                {lutra_runner}::ExternalFunction {{")?;
        writeln!(w, "                    name: \"{name}\".into(),")?;
        write!(w, "                    param_head_bits: {lutra_bin}::vec::Vec::from([")?;
        for param in &func.params {
            write!(w, "<")?;
            types::write_ty_ref(w, param, false, ctx)?;
            write!(w, " as {lutra_bin}::Encode>::HEAD_BITS, ")?;
        }
        writeln!(w, "]),")?;
        writeln!(w, "                    func: {lutra_bin}::boxed::Box::new(move |args| {{")?;
        writeln!(w, "                        let [{}] = args else {{", args.join(", "))?;
        writeln!(w, "                            return Err({lutra_bin}::Error::InvalidData.into());")?;
        writeln!(w, "                        }};")?;
        for (arg, param) in args.iter().zip(&func.params) {
            write!(w, "                        let {arg} = <")?;
            types::write_ty_ref(w, param, false, ctx)?;
            writeln!(w, " as {lutra_bin}::Decode>::decode({arg})?;")?;
        }
        writeln!(w, "                        let res = imp.{name}({}).map_err({lutra_runner}::proto::Error::execution)?;", args.join(", "))?;
        writeln!(w, "                        Ok(res.encode())")?;
        writeln!(w, "                    }}),")?;
        writeln!(w, "                }}")?;
        writeln!(w, "            }},")?;
    }
    writeln!(w, "        ])")?;
    writeln!(w, "    }}")?;
    writeln!(w, "}}\n")?;

    Ok(())
}

/// Path of the current module, as seen by runners.
/// Follows the rules for external function ids (see `@std::external_root`).
fn external_module_path(func_name: &str, ctx: &Context) -> String {
    let mut fq_path = pr::Path::new(&ctx.current_rust_mod);
    fq_path.push(func_name.to_string());

    let id = ctx.project.root_module.get_external_id(&fq_path);
    let prefix = id.strip_suffix(func_name).unwrap_or_default();
    prefix.strip_suffix("::").unwrap_or(prefix).to_string()
}

/// Names of function params, as declared in the source.
/// Falls back to `arg{index}` when a name is not available or not usable in Rust.
fn param_names(name: &str, func: &ir::TyFunction, ctx: &Context) -> Vec<String> {
    let mut fq_path = pr::Path::new(&ctx.current_rust_mod);
    fq_path.push(name.to_string());

    let def = ctx.project.root_module.get(&fq_path);
    let declared: Vec<Option<&str>> = match def.map(|d| &d.kind) {
        Some(pr::DefKind::External(ty)) => match &ty.kind {
            pr::TyKind::Func(f) => f.params.iter().map(|p| p.label.as_deref()).collect(),
            _ => vec![],
        },
        Some(pr::DefKind::Expr(expr)) => match &expr.value.kind {
            pr::ExprKind::Func(f) => f.params.iter().map(|p| Some(p.name.as_str())).collect(),
            _ => vec![],
        },
        _ => vec![],
    };

    (0..func.params.len())
        .map(|i| match declared.get(i).copied().flatten() {
            Some(n) if is_usable_ident(n) => n.to_string(),
            _ => format!("arg{i}"),
        })
        .collect()
}

fn is_usable_ident(name: &str) -> bool {
    const RUST_KEYWORDS: &[&str] = &[
        "as", "async", "await", "break", "const", "continue", "crate", "dyn", "else", "enum",
        "extern", "false", "fn", "for", "gen", "if", "impl", "in", "let", "loop", "match", "mod",
        "move", "mut", "pub", "ref", "return", "self", "Self", "static", "struct", "super",
        "trait", "true", "type", "unsafe", "use", "where", "while", "abstract", "become", "box",
        "do", "final", "macro", "override", "priv", "typeof", "unsized", "virtual", "yield", "try",
    ];
    let mut chars = name.chars();
    let starts_ok = chars
        .next()
        .is_some_and(|c| c.is_ascii_alphabetic() || c == '_');
    starts_ok
        && chars.all(|c| c.is_ascii_alphanumeric() || c == '_')
        && !RUST_KEYWORDS.contains(&name)
}
