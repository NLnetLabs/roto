use std::process::ExitCode;

use roto::Runtime;

fn main() -> ExitCode {
    #[cfg(feature = "logger")]
    env_logger::init();

    let code = roto::load::Source(
        r#"
            fn main() {
                print("hello from inline Roto code!");
            }
        "#,
    );

    let mut runtime = Runtime::new();
    runtime.add_io_functions();

    let result = runtime.compile(code);
    let mut pkg = match result {
        Ok(pkg) => pkg,
        Err(e) => {
            eprint!("{e}");
            return ExitCode::FAILURE;
        }
    };

    let func = pkg.get_function::<fn()>("main").unwrap();

    func.call();

    ExitCode::SUCCESS
}
