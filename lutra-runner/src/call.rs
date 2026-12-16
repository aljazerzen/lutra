//! Runner for the `repr:call` program representation.

use crate::{ExternalModule, RunSync, proto};
use lutra_bin::{boxed::Box, collections::BTreeMap, rr, string::String, vec::Vec};

/// Implementation of a function that can be called by [CallRunner].
///
/// Receives the encoded program input and returns the encoded output.
pub type CallFunction = Box<dyn FnMut(&[u8]) -> Result<Vec<u8>, proto::Error> + Send>;

/// Runner that executes [rr::Program::Call] by dispatching to registered functions.
///
/// Each call program references a single external function by its
/// fully-qualified path. The program input is the encoded function argument.
/// For functions with multiple parameters, arguments are packed into a tuple.
/// The output is the encoded function result.
///
/// The runner reports `repr:call` and all registered function ids from
/// [RunSync::get_externals_sync], so the compiler accepts only references to
/// these functions.
#[derive(Default)]
pub struct CallRunner {
    functions: BTreeMap<String, CallFunction>,

    next_program_id: u32,
    programs: BTreeMap<u32, String>,
}

impl CallRunner {
    pub fn new() -> Self {
        Self::default()
    }

    /// Register a function implementation under the fully-qualified id of an
    /// external function (e.g. `my_project::get_user`).
    pub fn with_function(
        mut self,
        id: impl Into<String>,
        func: impl FnMut(&[u8]) -> Result<Vec<u8>, proto::Error> + Send + 'static,
    ) -> Self {
        self.functions.insert(id.into(), Box::new(func));
        self
    }

    /// Register all functions of a module, under ids derived from
    /// [ExternalModule::path].
    pub fn with_module(mut self, module: impl ExternalModule) -> Self {
        let prefix = String::from(module.path());
        for func in module.into_functions() {
            let id = if prefix.is_empty() {
                func.name.clone()
            } else {
                format!("{prefix}::{}", func.name)
            };
            self.functions
                .insert(id, Box::new(move |input| func.call_tuple(input)));
        }
        self
    }
}

impl RunSync for CallRunner {
    fn prepare_sync(&mut self, program: rr::Program) -> Result<u32, proto::Error> {
        let program = program
            .into_call()
            .map_err(|_| proto::Error::unsupported_program_repr())?;

        if !self.functions.contains_key(&program.id) {
            return Err(proto::Error {
                display: format!("unknown function `{}`", program.id),
                code: None,
            }
            .with_code(crate::error_codes::PREPARE_ERROR));
        }

        let program_id = self.next_program_id;
        self.next_program_id += 1;
        self.programs.insert(program_id, program.id);
        Ok(program_id)
    }

    fn execute_sync(&mut self, program_id: u32, input: &[u8]) -> Result<Vec<u8>, proto::Error> {
        let id = (self.programs.get(&program_id))
            .ok_or_else(|| proto::Error::program_not_found(program_id))?;

        // function existence was checked in prepare and functions cannot be removed
        let func = self.functions.get_mut(id).unwrap();
        func(input)
    }

    fn release_sync(&mut self, program_id: u32) -> Result<(), proto::Error> {
        self.programs.remove(&program_id);
        Ok(())
    }

    fn get_externals_sync(&mut self) -> Result<Vec<String>, proto::Error> {
        let mut externals = Vec::with_capacity(self.functions.len() + 1);
        externals.push(String::from("repr:call"));
        externals.extend(self.functions.keys().cloned());
        Ok(externals)
    }
}
