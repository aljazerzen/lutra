use std::sync::Mutex;

use lutra_bin::{Decode, Encode};
use lutra_runner::{BoxError, RunSync, proto};

use crate::lutra::{cap, tasks};

#[test]
fn interpreter() {
    let comments = std::sync::Arc::new(Mutex::new(Vec::new()));
    let imp = TasksImpl::new(comments.clone());
    let mut runner =
        lutra_interpreter::InterpreterRunner::default().with_module(tasks::Module(imp));

    let externals = runner.get_externals_sync().unwrap();
    assert!(externals.iter().any(|e| e == "tasks"));
    assert!(externals.iter().any(|e| e == "std::ops"));

    // multiple params, complex result
    let output = _run(
        &mut runner,
        &externals,
        r#"func () -> tasks::issues_list(2, "bug")"#,
        &[],
    );
    let issues = Vec::<tasks::Issue>::decode(&output.unwrap()).unwrap();
    assert_eq!(_issue_ids(&issues), [3]);

    // result used by the program
    let output = _run(
        &mut runner,
        &externals,
        r#"func (x: Int64) -> tasks::issue_count() * x"#,
        &2_i64.encode(),
    );
    assert_eq!(i64::decode(&output.unwrap()).unwrap(), 6);

    // enum result, state
    let program = r#"func (issue: Int64) -> tasks::comment_create(issue, "hello")"#;
    let output = _run(&mut runner, &externals, program, &3_i64.encode());
    let res = tasks::CommentResult::decode(&output.unwrap()).unwrap();
    assert!(matches!(res, tasks::CommentResult::Created));
    assert_eq!(*comments.lock().unwrap(), [(3, "hello".to_string())]);

    // expected failures are part of the result
    let output = _run(&mut runner, &externals, program, &42_i64.encode());
    let res = tasks::CommentResult::decode(&output.unwrap()).unwrap();
    assert!(matches!(res, tasks::CommentResult::Missing));

    // errors are panics
    let program = r#"func () -> tasks::issues_list(1, "")"#;
    let err = _run(&mut runner, &externals, program, &[]).unwrap_err();
    assert_eq!(err.display, "label must not be empty");
    assert_eq!(
        err.code.as_deref(),
        Some(lutra_runner::error_codes::EXECUTION_ERROR)
    );
}

#[test]
fn call_runner() {
    let comments = std::sync::Arc::new(Mutex::new(Vec::new()));
    let imp = TasksImpl::new(comments.clone());
    let mut runner = lutra_runner::CallRunner::new().with_module(tasks::Module(imp));

    let externals = runner.get_externals_sync().unwrap();
    assert_eq!(
        externals,
        [
            "repr:call",
            "tasks::comment_create",
            "tasks::issue_count",
            "tasks::issues_list",
        ]
    );

    // multiple params are packed into a tuple
    let output = _run(
        &mut runner,
        &externals,
        "tasks::issues_list",
        &_encode_pair(&1_i64, &"bug".to_string()),
    );
    let issues = Vec::<tasks::Issue>::decode(&output.unwrap()).unwrap();
    assert_eq!(_issue_ids(&issues), [1, 3]);

    // no params
    let output = _run(&mut runner, &externals, "tasks::issue_count", &[]);
    assert_eq!(i64::decode(&output.unwrap()).unwrap(), 3);

    // enum result, state
    let input = _encode_pair(&1_i64, &"first".to_string());
    let output = _run(&mut runner, &externals, "tasks::comment_create", &input);
    let res = tasks::CommentResult::decode(&output.unwrap()).unwrap();
    assert!(matches!(res, tasks::CommentResult::Created));
    assert_eq!(*comments.lock().unwrap(), [(1, "first".to_string())]);

    // errors are panics
    let input = _encode_pair(&1_i64, &String::new());
    let err = _run(&mut runner, &externals, "tasks::issues_list", &input).unwrap_err();
    assert_eq!(err.display, "label must not be empty");
    assert_eq!(
        err.code.as_deref(),
        Some(lutra_runner::error_codes::EXECUTION_ERROR)
    );

    // malformed input is a protocol error
    let err = _run(&mut runner, &externals, "tasks::issues_list", &[1, 2]).unwrap_err();
    assert_eq!(
        err.code.as_deref(),
        Some(lutra_runner::error_codes::DECODE_ERROR)
    );
}

#[test]
fn external_root() {
    // `cap` is an external root, so `cap::code::star_count` has id `code::star_count`
    let mut interpreter =
        lutra_interpreter::InterpreterRunner::default().with_module(cap::code::Module(Code));
    let externals = interpreter.get_externals_sync().unwrap();
    assert!(externals.iter().any(|e| e == "code"));

    let program = r#"func () -> cap::code::star_count("lutra")"#;
    let output = _run(&mut interpreter, &externals, program, &[]);
    assert_eq!(i64::decode(&output.unwrap()).unwrap(), 5);

    let mut call_runner = lutra_runner::CallRunner::new().with_module(cap::code::Module(Code));
    let externals = call_runner.get_externals_sync().unwrap();
    assert_eq!(externals, ["repr:call", "code::star_count"]);

    let input = "lutra".to_string().encode();
    let output = _run(
        &mut call_runner,
        &externals,
        "cap::code::star_count",
        &input,
    );
    assert_eq!(i64::decode(&output.unwrap()).unwrap(), 5);
}

struct Code;

impl cap::code::Functions for Code {
    fn star_count(&self, repo: String) -> Result<i64, BoxError> {
        Ok(repo.len() as i64)
    }
}

/// A stateful implementation of the `tasks` module.
struct TasksImpl {
    issues: Vec<tasks::Issue>,
    comments: std::sync::Arc<Mutex<Vec<(i64, String)>>>,
}

impl TasksImpl {
    fn new(comments: std::sync::Arc<Mutex<Vec<(i64, String)>>>) -> Self {
        let issue = |id: i64, title: &str, labels: &[&str]| tasks::Issue {
            id,
            title: title.into(),
            labels: labels.iter().map(|l| l.to_string()).collect(),
        };
        let issues = vec![
            issue(1, "crash on start", &["bug"]),
            issue(2, "add dark mode", &["feature"]),
            issue(3, "wrong total", &["bug", "billing"]),
        ];
        Self { issues, comments }
    }
}

impl tasks::Functions for TasksImpl {
    fn issues_list(&self, min_id: i64, label: String) -> Result<Vec<tasks::Issue>, BoxError> {
        if label.is_empty() {
            return Err("label must not be empty".into());
        }
        let issues = self
            .issues
            .iter()
            .filter(|i| i.id >= min_id && i.labels.contains(&label));
        Ok(issues.cloned().collect())
    }

    fn comment_create(&self, issue: i64, body: String) -> Result<tasks::CommentResult, BoxError> {
        if !self.issues.iter().any(|i| i.id == issue) {
            return Ok(tasks::CommentResult::Missing);
        }
        self.comments.lock().unwrap().push((issue, body));
        Ok(tasks::CommentResult::Created)
    }

    fn issue_count(&self) -> Result<i64, BoxError> {
        Ok(self.issues.len() as i64)
    }
}

fn _run(
    runner: &mut impl RunSync,
    externals: &[String],
    program: &str,
    input: &[u8],
) -> Result<Vec<u8>, proto::Error> {
    let source = lutra_compiler::discover(lutra_compiler::DiscoverParams {
        project: Some("lutra".into()),
    })
    .unwrap();
    let project = lutra_compiler::check(source, Default::default()).unwrap();

    let params = lutra_compiler::CompileParams::from_externals(program, externals).unwrap();
    let (program, _) = lutra_compiler::compile(&project, &params).unwrap_or_else(|e| panic!("{e}"));

    let handle = runner.prepare_sync(program)?;
    let output = runner.execute_sync(handle, input);
    runner.release_sync(handle)?;
    output
}

fn _encode_pair<A: Encode, B: Encode>(a: &A, b: &B) -> Vec<u8> {
    let mut buf = lutra_bin::bytes::BytesMut::new();
    let a_head = a.encode_head(&mut buf);
    let b_head = b.encode_head(&mut buf);
    a.encode_body(a_head, &mut buf);
    b.encode_body(b_head, &mut buf);
    buf.to_vec()
}

fn _issue_ids(issues: &[tasks::Issue]) -> Vec<i64> {
    issues.iter().map(|i| i.id).collect()
}
