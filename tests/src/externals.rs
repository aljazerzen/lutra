use lutra_compiler as lc;
use lutra_compiler::ProgramRepr as Repr;

#[track_caller]
fn _compile(source: &str, repr: lc::ProgramRepr) -> Result<(), String> {
    _compile_with(source, repr, vec![])
}

#[track_caller]
fn _compile_with(
    source: &str,
    repr: lc::ProgramRepr,
    externals: Vec<&'static str>,
) -> Result<(), String> {
    crate::init_logger();

    let source_tree = lc::SourceTree::single("".into(), source.to_string());
    let project = lc::check(source_tree, Default::default()).map_err(|e| format!("{e}"))?;
    let params = lc::CompileParams::new("main", repr).with_externals(externals);
    lc::compile(&project, &params)
        .map(|_| ())
        .map_err(|e| format!("{e}"))
}

#[test]
fn sql_code_compiles_for_sql_pg() {
    let source = r#"
        func main(): [{id: Int32, title: Text}] -> std::sql::from("movies")
    "#;
    _compile(source, Repr::SqlPg).unwrap();
}

#[test]
fn sql_code_compiles_for_sql_duckdb() {
    let source = r#"
        func main(): [{id: Int32, title: Text}] -> std::sql::from("movies")
    "#;
    _compile(source, Repr::SqlDuckdb).unwrap();
}

#[test]
fn sql_code_rejected_for_bytecode() {
    let source = r#"
        func main(): [{id: Int32, title: Text}] -> std::sql::from("movies")
    "#;
    let err = _compile(source, Repr::BytecodeLt).unwrap_err();
    assert!(
        err.contains("std::sql"),
        "expected error about std::sql, got: {err}"
    );
}

#[test]
fn fs_code_compiles_for_bytecode() {
    let source = r#"
        func main(): [{a: Int32}] -> std::fs::read_parquet("test.parquet")
    "#;
    _compile_with(source, Repr::BytecodeLt, vec!["std::fs"]).unwrap();
}

#[test]
fn fs_code_rejected_for_sql_pg() {
    let source = r#"
        func main(): [{a: Int32}] -> std::fs::read_parquet("test.parquet")
    "#;
    let err = _compile(source, Repr::SqlPg).unwrap_err();
    assert!(
        err.contains("std::fs"),
        "expected error about std::fs, got: {err}"
    );
}

#[test]
fn fs_code_compiles_for_duckdb() {
    let source = r#"
        func main(): [{a: Int32}] -> std::fs::read_parquet("test.parquet")
    "#;
    _compile(source, Repr::SqlDuckdb).unwrap();
}

#[test]
fn no_externals_compiles_everywhere() {
    let source = r#"
        func main(): Int32 -> 42
    "#;
    _compile(source, Repr::BytecodeLt).unwrap();
    _compile(source, Repr::SqlPg).unwrap();
    _compile(source, Repr::SqlDuckdb).unwrap();
}

#[test]
fn externals_compiles_no_where() {
    let source = r#"
        func main(): Int32
    "#;
    _compile(source, Repr::BytecodeLt).unwrap_err();
    _compile(source, Repr::SqlPg).unwrap_err();
    _compile(source, Repr::SqlDuckdb).unwrap_err();
}

#[test]
fn transitive_requirement() {
    let source = r#"
        func read_movies(): [{id: Int32, title: Text}] -> std::sql::from("movies")
        func main(): [{id: Int32, title: Text}] -> read_movies()
    "#;
    // should succeed for SQL
    _compile(source, Repr::SqlPg).unwrap();
    // should fail for bytecode
    let err = _compile(source, Repr::BytecodeLt).unwrap_err();
    assert!(
        err.contains("std::sql"),
        "expected std::sql error, got: {err}"
    );
}

#[test]
fn core_std_requires_declaration() {
    let source = r#"
        func main(x: Int64): Int64 -> x + 1
    "#;
    let source_tree = lc::SourceTree::single("".into(), source.to_string());
    let project = lc::check(source_tree, Default::default()).unwrap();

    // runner that does not declare std::ops
    let params = lc::CompileParams::from_externals("main", &["repr:bytecode-lt"]).unwrap();
    let err = lc::compile(&project, &params).unwrap_err().to_string();
    assert!(
        err.contains("std::ops::add"),
        "expected std::ops error, got: {err}"
    );

    // runner that declares std::ops
    let params =
        lc::CompileParams::from_externals("main", &["repr:bytecode-lt", "std::ops"]).unwrap();
    lc::compile(&project, &params).unwrap();
}

#[track_caller]
fn _compile_call(source: &str, program: &str, externals: &[&str]) -> Result<String, String> {
    crate::init_logger();

    let source_tree = lc::SourceTree::single("".into(), source.to_string());
    let project = lc::check(source_tree, Default::default()).map_err(|e| format!("{e}"))?;

    let mut runner_externals = vec!["repr:call"];
    runner_externals.extend(externals);
    let params = lc::CompileParams::from_externals(program, &runner_externals)?;

    let (program, _ty) = lc::compile(&project, &params).map_err(|e| format!("{e}"))?;
    Ok(program.into_call().unwrap().id)
}

#[test]
fn call_ref_to_external() {
    let source = r#"
        module rpc {
          external func add(a: Int64, b: Int64): Int64
          external func version(): Text
        }
    "#;
    let id = _compile_call(source, "rpc::add", &["rpc"]).unwrap();
    assert_eq!(id, "rpc::add");

    let id = _compile_call(source, "rpc::version", &["rpc::version"]).unwrap();
    assert_eq!(id, "rpc::version");
}

#[test]
fn call_external_not_provided() {
    let source = r#"
        module rpc {
          external func add(a: Int64, b: Int64): Int64
        }
    "#;
    let err = _compile_call(source, "rpc::add", &["rpc::sub"]).unwrap_err();
    assert!(err.contains("rpc::add"), "got: {err}");
}

#[test]
fn call_rejects_non_ref() {
    let source = r#"
        module rpc {
          external func add(a: Int64, b: Int64): Int64
        }
        func add_one(x: Int64) -> rpc::add(x, 1)
    "#;
    let expected = "supports only a reference to an external function";

    // a call to an external
    let err = _compile_call(source, "rpc::add(1, 2)", &["rpc"]).unwrap_err();
    assert!(err.contains(expected), "got: {err}");

    // a non-external function wrapping an external
    let err = _compile_call(source, "add_one", &["rpc"]).unwrap_err();
    assert!(err.contains(expected), "got: {err}");

    // a constant
    let err = _compile_call(source, "false", &["rpc"]).unwrap_err();
    assert!(err.contains(expected), "got: {err}");
}

#[test]
fn call_std_requires_declaration() {
    let source = "";

    // std is not implicitly provided by call runners
    let err = _compile_call(source, "std::text::length", &[]).unwrap_err();
    assert!(err.contains("std::text::length"), "got: {err}");

    let id = _compile_call(source, "std::text::length", &["std::text"]).unwrap();
    assert_eq!(id, "std::text::length");
}

#[test]
fn call_external_root() {
    let source = r#"
        @std::external_root
        module cap {
          module linear {
            external func issues_list(): [Int64]
          }
        }
    "#;
    let id = _compile_call(source, "cap::linear::issues_list", &["linear"]).unwrap();
    assert_eq!(id, "linear::issues_list");

    // the full path is not provided
    let err = _compile_call(source, "cap::linear::issues_list", &["cap"]).unwrap_err();
    assert!(err.contains("linear::issues_list"), "got: {err}");
}

#[test]
fn call_external_root_self_annotation() {
    let source = r#"
        module deeply {
          module nested {
            module linear {
              @!std::external_root

              external func issues_list(): [Int64]
            }
          }
        }
    "#;
    let id = _compile_call(
        source,
        "deeply::nested::linear::issues_list",
        &["issues_list"],
    );
    assert_eq!(id.unwrap(), "issues_list");
}

#[test]
fn call_external_root_nearest_ancestor() {
    let source = r#"
        @std::external_root
        module outer {
          external func a(): Int64

          @std::external_root
          module inner {
            module m {
              external func b(): Int64
            }
          }
        }
    "#;
    let id = _compile_call(source, "outer::a", &["a"]).unwrap();
    assert_eq!(id, "a");

    let id = _compile_call(source, "outer::inner::m::b", &["m"]).unwrap();
    assert_eq!(id, "m::b");
}

#[test]
fn external_root_in_function_body() {
    let source = r#"
        @std::external_root
        module cap {
          module linear {
            external func count(): Int64
          }
        }
        func main(): Int64 -> cap::linear::count()
    "#;
    let err = _compile_with(source, Repr::BytecodeLt, vec!["std", "cap"]).unwrap_err();
    assert!(err.contains("`linear::count`"), "got: {err}");

    _compile_with(source, Repr::BytecodeLt, vec!["std", "linear"]).unwrap();
}
