use lutra_bin::br;
use lutra_compiler::ProgramRepr;
use lutra_runner::{AsyncRunner, Run, binary, proto};

#[tokio::test(flavor = "current_thread")]
async fn main() {
    crate::init_logger();

    let (io_client, io_server) = tokio::io::duplex(1000);

    let runner = lutra_interpreter::InterpreterRunner::default();
    let runner = AsyncRunner::new(runner);

    let client = binary::tokio::Client::new(io_client);
    let mut server = binary::tokio::Server::new(io_server, &runner);

    // prepare a program
    let source = lutra_compiler::SourceTree::empty();
    let project = lutra_compiler::check(source, Default::default()).unwrap();
    let source = "func (x: Int64) -> 3 * x + 2";
    let (program, ty) = lutra_compiler::compile(
        &project,
        &lutra_compiler::CompileParams::new(source, ProgramRepr::BytecodeLt),
    )
    .unwrap();

    let c = async {
        let handle = client.prepare(program).await.unwrap();

        let res = client.execute(handle, &[1, 0, 0, 0, 0, 0, 0, 0]).await;
        assert_eq!("5", res_to_string(res, &ty.output));

        let res = client.execute(handle, &[5, 0, 0, 0, 0, 0, 0, 0]).await;
        assert_eq!("17", res_to_string(res, &ty.output));

        client.shutdown().await.unwrap();
    };

    tokio::join!(c, server.run()).1.unwrap();
}

fn res_to_string(res: Result<Vec<u8>, proto::Error>, output_ty: &br::Ty) -> String {
    let res = res.unwrap();
    lutra_bin::print_source(&res, output_ty, &[]).unwrap()
}

#[tokio::test(flavor = "current_thread")]
async fn call_runner() {
    use lutra_bin::{Decode, Encode};

    crate::init_logger();

    let (io_client, io_server) = tokio::io::duplex(1000);

    // a server that implements external functions natively
    let runner = lutra_runner::CallRunner::new()
        .with_function("rpc::add", |input| {
            // multiple params are packed into a tuple `{Int64, Int64}`
            let a = i64::decode(&input[0..8]).map_err(proto::Error::from)?;
            let b = i64::decode(&input[8..16]).map_err(proto::Error::from)?;
            Ok((a + b).encode())
        })
        .with_function("rpc::negate", |input| {
            let a = i64::decode(input).map_err(proto::Error::from)?;
            Ok((-a).encode())
        });
    let runner = AsyncRunner::new(runner);

    let client = binary::tokio::Client::new(io_client);
    let mut server = binary::tokio::Server::new(io_server, &runner);

    let source = r#"
        module rpc {
          external func add(a: Int64, b: Int64): Int64
          external func negate(a: Int64): Int64
          external func unknown(): Int64
        }
    "#;
    let source = lutra_compiler::SourceTree::single("".into(), source.into());
    let project = lutra_compiler::check(source, Default::default()).unwrap();

    let c = async {
        let externals = client.get_externals().await.unwrap();
        assert_eq!(externals, ["repr:call", "rpc::add", "rpc::negate"]);

        let compile = |program: &str| {
            let params =
                lutra_compiler::CompileParams::from_externals(program, &externals).unwrap();
            lutra_compiler::compile(&project, &params)
        };

        // add
        let (program, ty) = compile("rpc::add").unwrap();
        let handle = client.prepare(program).await.unwrap();
        let res = client
            .execute(handle, &[3_i64.encode(), 4_i64.encode()].concat())
            .await;
        assert_eq!("7", res_to_string(res, &ty.output));
        client.release(handle).await.unwrap();

        // negate
        let (program, ty) = compile("rpc::negate").unwrap();
        let handle = client.prepare(program).await.unwrap();
        let res = client.execute(handle, &5_i64.encode()).await;
        assert_eq!("-5", res_to_string(res, &ty.output));
        client.release(handle).await.unwrap();

        // not provided by the runner
        compile("rpc::unknown").unwrap_err();

        // the runner rejects other reprs
        let (program, _) = lutra_compiler::compile(
            &project,
            &lutra_compiler::CompileParams::new("func () -> true", ProgramRepr::BytecodeLt),
        )
        .unwrap();
        client.prepare(program).await.unwrap_err();

        client.shutdown().await.unwrap();
    };

    tokio::join!(c, server.run()).1.unwrap();
}
