mod data;
mod interpreter;
mod intrinsics;
mod writer;

pub use data::Data;
pub use interpreter::{Cell, EvalError, Interpreter, IntrinsicFunction, evaluate};
pub use writer::{ArrayWriter, EnumWriter, TupleWriter};

pub use lutra_runner::{Run, RunSync};

use std::collections::{BTreeMap, HashMap};
use std::sync::Arc;

use lutra_runner::{ExternalFunction, ExternalModule, proto};

/// Runner that interprets bytecode programs.
///
/// By default, it provides builtin modules (see [Modules::builtin]).
#[derive(Default)]
pub struct InterpreterRunner {
    modules: Modules,
    file_system: Option<std::path::PathBuf>,

    next_program_id: u32,
    programs: std::collections::HashMap<u32, lutra_bin::br::Program>,
}

/// A module of intrinsic functions: implementations of external functions
/// with direct access to the interpreter. The standard library is
/// implemented with intrinsics.
///
/// Prefer [lutra_runner::ExternalModule] (and [InterpreterRunner::with_module]),
/// unless the functions need direct access to the interpreter,
/// lazy evaluation of function arguments, or static args.
pub trait IntrinsicModule: Send + Sync {
    /// Finds the implementation of a function by its name within the module.
    fn lookup(&self, name: &str) -> Option<IntrinsicFunction>;
}

/// Modules that implement external functions, keyed by their module path
/// (e.g. `std::text`).
#[derive(Clone)]
pub struct Modules {
    modules: BTreeMap<String, Arc<dyn IntrinsicModule>>,
}

impl InterpreterRunner {
    /// Registers a module under its [ExternalModule::path].
    ///
    /// Replaces any module that is already registered under the same path,
    /// including builtin modules.
    pub fn with_module(mut self, module: impl ExternalModule) -> Self {
        self.modules.insert(module);
        self
    }

    /// Registers a module that uses the low-level interpreter API
    /// under a module path (e.g. `my_app::http`).
    /// It implements external functions with ids `{prefix}::{name}`.
    pub fn with_intrinsic_module(
        mut self,
        prefix: impl Into<String>,
        module: impl IntrinsicModule + 'static,
    ) -> Self {
        self.modules.insert_intrinsic(prefix, module);
        self
    }

    /// Replaces all modules, including builtin modules.
    pub fn with_modules(mut self, modules: Modules) -> Self {
        self.modules = modules;
        self
    }

    pub fn with_file_system(mut self, file_system: Option<std::path::PathBuf>) -> Self {
        self.file_system = file_system;
        self
    }
}

impl lutra_runner::RunSync for InterpreterRunner {
    fn prepare_sync(&mut self, program: lutra_bin::rr::Program) -> Result<u32, proto::Error> {
        let program = program
            .into_bytecode_lt()
            .map_err(|_| proto::Error::unsupported_program_repr())?;

        let program_id = self.next_program_id;
        self.next_program_id += 1;
        self.programs.insert(program_id, program);
        Ok(program_id)
    }

    fn execute_sync(
        &mut self,
        program_id: u32,
        input: &[u8],
    ) -> Result<std::vec::Vec<u8>, proto::Error> {
        let program = (self.programs.get(&program_id))
            .ok_or_else(|| proto::Error::program_not_found(program_id))?;

        evaluate(
            program,
            input.to_vec(),
            &self.modules,
            self.file_system.clone(),
        )
        .map_err(proto::Error::execution)
    }

    fn release_sync(&mut self, program_id: u32) -> Result<(), proto::Error> {
        self.programs.remove(&program_id);
        Ok(())
    }

    fn pull_schema_sync(&mut self) -> Result<std::string::String, proto::Error> {
        let Some(fs) = &self.file_system else {
            return Ok(String::new());
        };

        // TODO: error
        Ok(lutra_arrow::pull_schema(fs).unwrap())
    }

    fn get_externals_sync(&mut self) -> Result<std::vec::Vec<String>, proto::Error> {
        let mut externals = vec!["repr:bytecode-lt".to_string()];
        externals.extend(self.modules.prefixes().map(str::to_string));
        Ok(externals)
    }
}

impl Modules {
    /// No modules, not even builtin ones.
    pub fn empty() -> Self {
        Self {
            modules: BTreeMap::new(),
        }
    }

    /// Builtin modules: `std::*` and `interpreter`.
    pub fn builtin() -> Self {
        let mut modules = Self::empty();
        for (prefix, module) in intrinsics::builtin_modules() {
            modules.modules.insert(prefix.to_string(), module);
        }
        modules
    }

    /// Registers a module under its [ExternalModule::path],
    /// replacing any existing module under the same path.
    pub fn insert(&mut self, module: impl ExternalModule) {
        let prefix = module.path().to_string();
        self.insert_intrinsic(prefix, ExternalModuleAdapter::new(module));
    }

    /// Registers a module. See [Modules::insert].
    pub fn with(mut self, module: impl ExternalModule) -> Self {
        self.insert(module);
        self
    }

    /// Registers a module that uses the low-level interpreter API,
    /// replacing any existing module under the same path.
    pub fn insert_intrinsic(
        &mut self,
        prefix: impl Into<String>,
        module: impl IntrinsicModule + 'static,
    ) {
        self.modules.insert(prefix.into(), Arc::new(module));
    }

    /// Paths of registered modules.
    pub fn prefixes(&self) -> impl Iterator<Item = &str> {
        self.modules.keys().map(String::as_str)
    }

    /// Finds the implementation of an external function by its id.
    pub fn lookup(&self, external_id: &str) -> Option<IntrinsicFunction> {
        let (prefix, name) = external_id.rsplit_once("::").unwrap_or(("", external_id));
        self.modules.get(prefix)?.lookup(name)
    }
}

/// Adapts a [ExternalModule] to a [IntrinsicModule].
struct ExternalModuleAdapter {
    functions: HashMap<String, Arc<ExternalFunction>>,
}

impl ExternalModuleAdapter {
    fn new(module: impl ExternalModule) -> Self {
        let functions = (module.into_functions().into_iter())
            .map(|f| (f.name.clone(), Arc::new(f)))
            .collect();
        Self { functions }
    }
}

impl IntrinsicModule for ExternalModuleAdapter {
    fn lookup(&self, name: &str) -> Option<IntrinsicFunction> {
        let func = self.functions.get(name)?.clone();
        Some(Arc::new(move |_, _, args: Vec<Cell>| {
            let args = (args.into_iter())
                .map(|a| a.into_data().map(|d| d.flatten()))
                .collect::<Result<Vec<_>, _>>()
                .map_err(|_| EvalError::BadProgram)?;
            let args: Vec<&[u8]> = args.iter().map(Vec::as_slice).collect();

            let res = (func.func)(&args).map_err(|e| EvalError::ExternalError(e.display))?;
            Ok(Cell::Data(Data::new(res)))
        }))
    }
}

impl<M: IntrinsicModule + ?Sized> IntrinsicModule for Arc<M> {
    fn lookup(&self, name: &str) -> Option<IntrinsicFunction> {
        self.as_ref().lookup(name)
    }
}

impl Default for Modules {
    fn default() -> Self {
        Self::builtin()
    }
}
