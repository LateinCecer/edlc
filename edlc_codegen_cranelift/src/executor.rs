/*
 *     EDLc, a compiler for the EDL programming language.
 *     Copyright (C) 2026  Adrian Paskert
 *
 *     This program is free software: you can redistribute it and/or modify
 *     it under the terms of the GNU Affero General Public License as published by
 *     the Free Software Foundation, either version 3 of the License, or
 *     (at your option) any later version.
 *
 *     This program is distributed in the hope that it will be useful,
 *     but WITHOUT ANY WARRANTY; without even the implied warranty of
 *     MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 *     GNU Affero General Public License for more details.
 *
 *     You should have received a copy of the GNU Affero General Public License
 *     along with this program.  If not, see <http://www.gnu.org/licenses/>.
 */

pub mod macros;
mod test_setup;
mod test_executor;

use std::any::TypeId;
use std::collections::HashSet;
use std::fmt::{Debug, Display, Formatter};
use std::marker::PhantomData;
use anyhow::{anyhow};
use edlc_core::inline_code;
use edlc_core::parser::{InFile, Parsable};
use edlc_core::prelude::{edl_type, CompilerError, EdlCompiler, ErrorFormatter, ExecType, ExecutorVM, FromFunction, FunctionBinding, HirContext, HirItem, HirModule, IntoHir, JitCompiler, MirError, MirLayout, ModuleSrc, ParserSupplier, ResolveFn, ResolveNames, ResolveTypes, SrcError, SrcSupplier, TypeArgument, TypeArguments};
use edlc_core::prelude::ast_expression::AstExpr;
use edlc_core::prelude::edl_type::{EdlFnInstance, EdlMaybeType, EdlTypeId, EdlTypeInstance, EdlTypeRegistry};
use edlc_core::prelude::hir_expr::{DefaultMut, HirExpression, HirTreeWalker, LoopMapper, MakeGraph, MirGraph};
use edlc_core::prelude::mir_str::{FatPtr, MemPtr};
use edlc_core::resolver::{ItemVariant, QualifierName};
use cranelift_module::{Linkage, Module};
use log::info;
use edlc_core::lexer::SrcPos;
use edlc_core::prelude::ast_type::AstTypeName;
use edlc_core::prelude::edl_fn::EdlFnSignature;
use edlc_core::prelude::edl_impl::AssociatedType;
use edlc_core::prelude::edl_param_env::{EdlParamStack, EdlParameterDef};
use edlc_core::prelude::hir_expr::hir_type::{HirTypeNameSegment, SegmentType};
use edlc_core::prelude::mir_backend::Backend;
use edlc_core::prelude::mir_expr::{compile_expression, process_comptime_functions, process_function_mir_pass, Async, CompileOptions, Context, DebugSymbols, MirFlowGraph};
use edlc_core::prelude::mir_funcs::ComptimeParams;
use edlc_core::prelude::mir_type::abi::ByteLayout;
use edlc_core::prelude::mir_vars::VariableMapper;
use edlc_core::prelude::type_analysis::{InferEq, InferProvider, InferState};
use regex::{Regex, RegexBuilder};
use edlc_core::prelude::edl_error::EdlError;
use edlc_core::prelude::mir_type::MirTypeRegistry;
use crate::codegen::ItemCodegen;
use crate::compiler::external_func::JITExternCall;
use crate::compiler::{GlobalVar, RuntimeId, TypedProgram};
use crate::error::{JITError, JITErrorType};
use crate::executor::test_executor::UnitTest;
pub use crate::executor::test_executor::TestExec;
pub use crate::executor::test_setup::{TestReport, FnReport};
use crate::prelude::{Program, JIT};
use crate::unwind::{PanicData, PanicError, TrapHandler, jit_guard};

pub trait FunctionContainer<F> {
    fn get_function(
        &mut self,
        id: EdlTypeId,
        params: EdlParameterDef,
        associated_type: Option<EdlTypeInstance>,
    ) -> Result<F, anyhow::Error>;

    fn get_named_function(
        &mut self,
        name: ModuleSrc,
    ) -> Result<F, anyhow::Error>;
}

#[derive(Clone, Debug, PartialEq, Eq)]
enum TypeWithLayout {
    Minimal {
        size: usize,
        align: usize,
    },
    Full(TypeId),
}

pub enum TypeSafetyRating {
    /// Definitely safe.
    Safe,
    /// Size and alignment are OK, but other than that type safety cannot be guaranteed.
    Limited,
    /// Type guard does not match.
    Unsafe,
}

impl TypeSafetyRating {
    fn safe(&self, allow_limited: bool) -> bool {
        match self {
            TypeSafetyRating::Safe => true,
            TypeSafetyRating::Limited => allow_limited,
            TypeSafetyRating::Unsafe => false,
        }
    }
}

impl TypeWithLayout {
    fn from_type(
        edl: &EdlTypeInstance,
        mir_types: &mut MirTypeRegistry,
        edl_types: &EdlTypeRegistry,
    ) -> Result<Self, EdlError> {
        let mir_id = mir_types.mir_id(edl, edl_types)?;
        if let Some(rust_id) = mir_types.get_rust_from_type(mir_id) {
            Ok(Self::Full(rust_id))
        } else {
            Ok(Self::Minimal {
                align: mir_types.byte_alignment(mir_id).unwrap(),
                size: mir_types.byte_size(mir_id).unwrap(),
            })
        }
    }

    fn is_type_safe<T: 'static>(&self) -> TypeSafetyRating {
        match self {
            TypeWithLayout::Minimal { size, align } => if *size == size_of::<T>() && *align == align_of::<T>() {
                TypeSafetyRating::Limited
            } else {
                TypeSafetyRating::Unsafe
            }
            TypeWithLayout::Full(id) => if *id == TypeId::of::<T>() {
                TypeSafetyRating::Safe
            } else {
                dbg!(id, TypeId::of::<T>());
                TypeSafetyRating::Unsafe
            }
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ProtoFunction {
    ptr: *const u8,
    parameters: Vec<TypeWithLayout>,
    ret_ty: TypeWithLayout,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ProtoFunctionError {
    SafetyError,
    ParameterSafetyError(u8),
}

impl Display for ProtoFunctionError {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        match self {
            ProtoFunctionError::SafetyError => {
                write!(f, "safety error in return type")
            }
            ProtoFunctionError::ParameterSafetyError(param_idx) => {
                write!(f, "safety error in parameter type {param_idx}")
            }
        }
    }
}

impl std::error::Error for ProtoFunctionError {}

pub trait ProtoFunctionInvoke<F> {
    /// Casts the proto function into a Rust function while honoring the type-safety guardrails.
    ///
    /// # Safety
    ///
    /// The [TypeSafetyRating::Limited] is not enough to ensure safe behavior, but this safety
    /// rating is accepted when `allow_limited_safety == true`.
    /// This means that this function might produce unsafe behavior if that flag is set.
    /// Proceed with cation if you need that flag to be enabled.
    /// It is far safer to just register the necessary Rust type IDs in the EDL compiler and pass
    /// `allow_limited_safety = false`.
    fn invoke(&self, allow_limited_safety: bool) -> Result<F, ProtoFunctionError>;
}

pub trait FunctionContainerProto {
    fn get_proto_function(
        &mut self,
        id: EdlTypeId,
        params: EdlParameterDef,
        associated_type: Option<EdlTypeInstance>,
    ) -> Result<ProtoFunction, anyhow::Error>;

    fn get_named_proto_function(
        &mut self,
        name: ModuleSrc,
    ) -> Result<ProtoFunction, anyhow::Error>;

    fn get_function_return_type(
        &mut self,
        id: EdlTypeId,
        params: EdlParameterDef,
        associated_type: Option<EdlTypeInstance>,
    ) -> Result<EdlMaybeType, anyhow::Error>;

    fn get_named_function_return_type(
        &mut self,
        name: ModuleSrc,
    ) -> Result<EdlMaybeType, anyhow::Error>;
}

pub trait CatchUnwind<F, A, R> {
    fn catch_unwind(&self, func: F, args: A) -> Result<R, PanicError>;
}

macro_rules! impl_function_container(
    (fn($($p:ident: $P:ident),*) -> $R:ident) => (
impl<$($P,)* $R, Runtime: 'static> CatchUnwind<extern "C" fn($($P),*) -> $R, ($($P,)*), $R> for CraneliftJIT<Runtime>
where
    $($P: MirLayout,)*
    $R: MirLayout,
{
    fn catch_unwind(&self, func: extern "C" fn($($P),*) -> $R, ($($p,)*): ($($P,)*)) -> Result<$R, PanicError> {
        let handler = unsafe { TrapHandler::new() };
        let val = jit_guard(|| func($($p,)*));
        drop(handler);
        PanicData::fetch(&self.backend, &self.compiler.phase)
            .and_then(|_| val.map_err(|_| unreachable!()))
    }
}

impl<$($P,)* $R, Runtime: 'static> FunctionContainer<extern "C" fn($($P),*) -> $R> for CraneliftJIT<Runtime>
where
    $($P: MirLayout,)*
    $R: MirLayout,
{
    fn get_function(
        &mut self,
        id: EdlTypeId,
        params: EdlParameterDef,
        associated_type: Option<EdlTypeInstance>,
    ) -> Result<extern "C" fn($($P),*) -> $R, anyhow::Error> {
        let sig = self.compiler.phase.types.get_fn_signature(id)?
            .clone();

        // format function instance
        let instance = self.format_function_instance(id, params, associated_type)?;
        // verify that type layouts are FFI safe
        let ret = sig
            .return_type()
            .resolve_generics_maybe(&instance.param, &self.compiler.phase.types);
        self.check_layout_ffi_compatible::<$R>(ret)?;
        #[allow(unused_mut)]
        let mut i: usize = 0;
        $(
            let a = sig.params[i]
                .ty
                .resolve_generics_maybe(&instance.param, &self.compiler.phase.types);
            self.check_layout_ffi_compatible::<$P>(a)?;
            i += 1;
        )*
        if sig.params.len() != i {
            return Err(anyhow!("invalid number of function parameters provided: {} != {i}", sig.params.len()));
        }

        // get function id
        let ptr = unsafe { self.get_function_ptr(&instance) }?;
        Ok(unsafe { std::mem::transmute::<*const u8, extern "C" fn($($P),*) -> $R>(ptr) })
    }

    fn get_named_function(
        &mut self,
        name: ModuleSrc,
    ) -> Result<extern "C" fn($($P),*) -> $R, anyhow::Error> {
        let (id, associated_type, params) = self
            .find_function_from_name(name)?;
        <Self as FunctionContainer<extern "C" fn($($P),*) -> $R>>::get_function(self, id, params, associated_type)
    }
}

impl<$($P,)* $R> ProtoFunctionInvoke<extern "C" fn($($P),*) -> $R> for ProtoFunction
where $($P: 'static,)* $R: 'static {
    fn invoke(&self, allow_limited_safety: bool) -> Result<extern "C" fn($($P),*) -> $R, ProtoFunctionError> {
        if !self.ret_ty.is_type_safe::<$R>().safe(allow_limited_safety) {
            return Err(ProtoFunctionError::SafetyError);
        }
        #[allow(dead_code)]
        let mut idx: usize = 0;
        $(if !self.parameters[idx].is_type_safe::<$P>().safe(allow_limited_safety) {
            return Err(ProtoFunctionError::ParameterSafetyError(idx as u8));
        } else {
            idx += 1;
        })*
        unsafe {
            Ok(std::mem::transmute::<*const u8, extern "C" fn($($P),*) -> $R>(self.ptr))
        }
    }
}
    );
);

impl<Runtime: 'static> FunctionContainerProto for CraneliftJIT<Runtime> {
    /// Returns a proto function with type guardrails for the provided function instance parameters.
    fn get_proto_function(
        &mut self,
        id: EdlTypeId,
        params: EdlParameterDef,
        associated_type: Option<EdlTypeInstance>,
    ) -> Result<ProtoFunction, anyhow::Error> {
        let sig = self.compiler.phase.types.get_fn_signature(id)?
            .clone();
        let instance = self.format_function_instance(id, params, associated_type)?;
        let ret = sig
            .return_type()
            .resolve_generics_maybe(&instance.param, &self.compiler.phase.types);
        if !ret.is_fully_resolved() {
            return Err(anyhow!("return type mismatch"));
        }
        let ret_ty = TypeWithLayout::from_type(
            &ret.unwrap(),
            &mut self.compiler.mir_phase.types,
            &self.compiler.phase.types,
        )?;

        let param_guards = sig.params.iter()
            .map(|param| -> Result<TypeWithLayout, anyhow::Error> {
                let param_ty = param.ty
                    .resolve_generics_maybe(&instance.param, &self.compiler.phase.types);
                if !param_ty.is_fully_resolved() {
                    return Err(anyhow!("return type mismatch"));
                }
                TypeWithLayout::from_type(
                    &param_ty.unwrap(),
                    &mut self.compiler.mir_phase.types,
                    &self.compiler.phase.types,
                ).map_err(|err| err.into())
            })
            .collect::<Result<Vec<TypeWithLayout>, anyhow::Error>>()?;

        let ptr = unsafe { self.get_function_ptr(&instance) }?;
        Ok(ProtoFunction {
            ptr,
            ret_ty,
            parameters: param_guards,
        })
    }

    fn get_named_proto_function(
        &mut self,
        name: ModuleSrc,
    ) -> Result<ProtoFunction, anyhow::Error> {
        let (id, associated_type, params) = self
            .find_function_from_name(name)?;
        <Self as FunctionContainerProto>::get_proto_function(self, id, params, associated_type)
    }

    fn get_function_return_type(
        &mut self,
        id: EdlTypeId,
        params: EdlParameterDef,
        associated_type: Option<EdlTypeInstance>,
    ) -> Result<EdlMaybeType, anyhow::Error> {
        let sig = self.compiler.phase.types.get_fn_signature(id)?
            .clone();
        let instance = self.format_function_instance(id, params, associated_type)?;
        let ret = sig
            .return_type()
            .resolve_generics_maybe(&instance.param, &self.compiler.phase.types);
        Ok(ret)
    }

    fn get_named_function_return_type(
        &mut self,
        name: ModuleSrc,
    ) -> Result<EdlMaybeType, anyhow::Error> {
        let (id, associated_type, params) = self
            .find_function_from_name(name)?;
        <Self as FunctionContainerProto>::get_function_return_type(self, id, params, associated_type)
    }
}

pub trait JITBencher<R: 'static> {
    /// Start a benchmark for a specific function.
    /// The return value of this method should be the number of rounds for which the function should
    /// be executed for.
    fn start_bench(&mut self, name: &QualifierName, jit: &CraneliftJIT<R>) -> usize;

    /// Starts a single benchmarking round for the currently running benchmark.
    fn start_round(&mut self, jit: &CraneliftJIT<R>);

    /// Ends a single benchmarking round for the currently running benchmark.
    fn stop_round(&mut self, jit: &CraneliftJIT<R>);

    /// Ends the benchmark for the current function.
    /// This should be called exactly once after [Self::start_bench].
    fn end_bench(&mut self, jit: &CraneliftJIT<R>);
}

impl_function_container!(fn() -> R);
impl_function_container!(fn(a: A) -> R);
impl_function_container!(fn(a: A, b: B) -> R);
impl_function_container!(fn(a: A, b: B, c: C) -> R);
impl_function_container!(fn(a: A, b: B, c: C, d: D) -> R);
impl_function_container!(fn(a: A, b: B, c: C, d: D, e: E) -> R);
impl_function_container!(fn(a: A, b: B, c: C, d: D, e: E, f: F) -> R);


pub struct CraneliftJIT<Runtime: 'static> {
    pub compiler: EdlCompiler,
    pub backend: JIT<Runtime>,

    intrinsic_names: HashSet<String>,
}

impl<Runtime: 'static> Default for CraneliftJIT<Runtime> {
    fn default() -> Self {
        CraneliftJIT {
            compiler: EdlCompiler::new(),
            backend: JIT::default(),
            intrinsic_names: HashSet::default(),
        }
    }
}

impl<Runtime: 'static> CraneliftJIT<Runtime> {
    pub fn init(&mut self) -> Result<(), CompilerError> {
        self.compiler.push_core_types()?;
        self.compiler.push_core_traits()?;

        self.backend.load_usize_math(&mut self.compiler)?;
        self.backend.load_u8_math(&mut self.compiler)?;
        self.backend.load_u16_math(&mut self.compiler)?;
        self.backend.load_u32_math(&mut self.compiler)?;
        self.backend.load_u64_math(&mut self.compiler)?;
        self.backend.load_u128_math(&mut self.compiler)?;

        self.backend.load_isize_math(&mut self.compiler)?;
        self.backend.load_i8_math(&mut self.compiler)?;
        self.backend.load_i16_math(&mut self.compiler)?;
        self.backend.load_i32_math(&mut self.compiler)?;
        self.backend.load_i64_math(&mut self.compiler)?;
        self.backend.load_i128_math(&mut self.compiler)?;

        self.load_u8_special()?;
        self.load_u16_special()?;
        self.load_u32_special()?;
        self.load_u64_special()?;
        self.load_u128_special()?;
        self.load_usize_special()?;

        self.load_i8_special()?;
        self.load_i16_special()?;
        self.load_i32_special()?;
        self.load_i64_special()?;
        self.load_i128_special()?;
        self.load_isize_special()?;

        self.backend.load_f32_math(&mut self.compiler)?;
        self.backend.load_f64_math(&mut self.compiler)?;
        self.backend.load_bool_math(&mut self.compiler)?;
        self.backend.load_assert(&mut self.compiler)?;

        self.load_f64_trigonometry()?;
        self.load_f32_trigonometry()?;
        Ok(())
    }

    pub fn alloc_anonymous_string(&mut self, s: &str) -> Result<FatPtr, JITError> {
        let bytes = s.to_string().into_bytes();
        self.backend.data_description.define(bytes.into_boxed_slice());
        self.backend.data_description.align = Some(16);
        let id = self.backend
            .module
            .declare_anonymous_data(false, false)?;
        self.backend
            .module
            .define_data(id, &self.backend.data_description)?;
        self.backend.module.finalize_definitions()?;
        self.backend.data_description.clear();

        let (adr, len) = self.backend.module
            .get_finalized_data(id);
        Ok(FatPtr {
            ptr: MemPtr(adr),
            size: len,
        })
    }

    pub fn alloc_string(&mut self, s: &str, name: &str) -> Result<FatPtr, JITError> {
        let bytes = s.to_string().into_bytes();
        self.backend.data_description.define(bytes.into_boxed_slice());
        self.backend.data_description.align = Some(16);
        let id = self.backend
            .module
            .declare_data(name, Linkage::Export, false, false)?;
        self.backend
            .module
            .define_data(id, &self.backend.data_description)?;
        self.backend.module.finalize_definitions()?;
        self.backend.data_description.clear();

        let (adr, len) = self.backend.module
            .get_finalized_data(id);
        Ok(FatPtr {
            ptr: MemPtr(adr),
            size: len,
        })
    }

    fn intrinsic_symbol_name(&mut self, name: &str) -> String {
        let mut counter = 0usize;
        let mut symbol = format!("__ext_{name}");

        while self.intrinsic_names.contains(&symbol) {
            symbol = format!("edl_extern_{name}({counter:x})");
            counter += 1;
        }
        self.intrinsic_names.insert(symbol.clone());
        symbol
    }

    fn check_function_name(name: &str) -> bool {
        for c in name.chars() {
            if !char::is_alphanumeric(c) && c != '_' {
                return false;
            }
        }
        true
    }

    pub fn insert_extern<F: 'static>(
        &mut self,
        fn_id: EdlTypeId,
        fn_params: ModuleSrc,
        associated_type: Option<ModuleSrc>,
        const_expr: bool,
        function: F,
        name: &str,
    ) -> Result<(), CompilerError>
    where
        FunctionBinding: FromFunction<F> {

        assert!(Self::check_function_name(name),
            "External function name cannot contain whitespace characters");
        let instance = self.compiler.get_func_instance(fn_id, fn_params, associated_type)?;

        let symbol = self.intrinsic_symbol_name(name);
        let func_id = self.backend.func_reg
            .borrow_mut()
            .register_intrinsic(
                instance,
                JITExternCall::external(symbol.clone(), Linkage::Import),
                const_expr,
                &self.compiler.mir_phase.types,
                &self.compiler.phase.types,
                "",
            )?;
        let binding = FunctionBinding::from_function(function);
        self.backend.insert_function(symbol, &func_id, binding);
        Ok(())
    }

    pub fn insert_runtime_extern<F: 'static, Id>(
        &mut self,
        fn_id: EdlTypeId,
        fn_params: ModuleSrc,
        associated_type: Option<ModuleSrc>,
        const_expr: bool,
        function: F,
        name: &str,
        runtime_id: Id,
    ) -> Result<(), CompilerError>
    where
        FunctionBinding: FromFunction<F>,
        Id: Into<RuntimeId> + Clone + Copy {

        assert!(Self::check_function_name(name),
                "External function name cannot contain whitespace characters");
        let instance = self.compiler.get_func_instance(fn_id, fn_params, associated_type)?;

        let symbol = self.intrinsic_symbol_name(name);
        let func_id = self.backend.func_reg
            .borrow_mut()
            .register_intrinsic(
                instance,
                JITExternCall::external_with_runtime(symbol.clone(), runtime_id),
                const_expr,
                &self.compiler.mir_phase.types,
                &self.compiler.phase.types,
                "",
            )?;
        let rt = runtime_id.into();
        let binding = FunctionBinding::from_function_with_runtime(function, rt.oridnal());
        self.backend.insert_function(symbol, &func_id, binding);
        Ok(())
    }

    fn compile_to_hir(
        compiler: &mut EdlCompiler,
        module: &QualifierName,
        src: &ModuleSrc,
        context: ExecType,
        return_type: &EdlMaybeType,
    ) -> Result<HirExpression, anyhow::Error> {
        compiler.prepare_module(module)?;
        let code = src.get_src()?;
        let ast = AstExpr::parse(&mut compiler
            .create_parser(&code, src.clone()))
            .in_file(src.clone())
            .map_err(|err| compiler.report_ast_err(err))?;
        let mut hir = ast.hir_repr(&mut compiler.phase)?;
        // verify with compiler reports
        compiler.phase.report_mode.print_errors = true;
        compiler.phase.report_mode.print_warnings = true;

        hir.resolve_names(&mut compiler.phase)?;
        let mut infer_state = InferState::new();
        let node = infer_state.node_gen.gen_info(&SrcPos::default(), src);
        infer_state.insert_vars(&compiler.phase, node);
        hir.resolve_types(&mut compiler.phase, &mut infer_state)?;
        hir.resolve_fn(&mut compiler.phase)?;
        let mut infer = compiler.phase.infer_from(&mut infer_state);
        let expr_ty = hir.get_type_uid(&mut infer);
        infer.at(node).eq(&expr_ty, return_type)?;
        hir.resolve_types(&mut compiler.phase, &mut infer_state)?;
        hir.walk_mut(&mut |_| true, &mut |s| {
            s.insert_default_mutability(&mut compiler.phase, &mut infer_state)
        })?;
        hir.finalize_types(&mut compiler.phase.infer_from(&mut infer_state));
        hir.verify(&mut compiler.phase, &mut HirContext::new(context), &mut infer_state)?;
        Ok(hir)
    }

    pub fn compile_module(
        &mut self,
        name: QualifierName,
        src: ModuleSrc,
    ) -> Result<HirModule, anyhow::Error> {
        self.compiler.phase.report_mode.print_errors = true;
        self.compiler.phase.report_mode.print_warnings = true;
        let module = match self.compiler.parse_module(src, name) {
            Ok(module) => Ok(module),
            Err(err) => {
                log::error!("{}", ErrorFormatter::new(&self.compiler, err.clone()));
                Err(err)
            },
        }?;
        match self.compiler.prepare_mir() {
            Ok(()) => Ok(()),
            Err(err) => {
                log::error!("{}", ErrorFormatter::new(&self.compiler, err.clone()));
                Err(err)
            },
        }?;
        module.register_function_definitions(&mut self.backend.func_reg.borrow_mut());
        let mut vm = ExecutorVM::new(24 * 1024 * 1024); // 24 MiB stack
        self.compile_globals(&module, &mut vm)?;
        Ok(module)
    }

    pub fn run_module_tests(
        &mut self,
        name: QualifierName,
        src: ModuleSrc,
        test_name: &Regex,
        path: Option<&QualifierName>,
    ) -> Result<TestReport, anyhow::Error> {
        let module = self.compile_module(name, src)?;
        self.test_module(&module, test_name, path)
    }

    fn compile_globals(&mut self, module: &HirModule, vm: &mut ExecutorVM) -> Result<(), anyhow::Error> {
        for item in module.items.iter() {
            match item {
                HirItem::Let(val) => {
                    let mut code = val.value
                        .prepare_mir_eval(&mut self.compiler, &mut self.backend, Context::Comptime)?;
                    let options = CompileOptions {
                        comptime_only: true,
                        .. Default::default()
                    };
                    let compile_result = compile_expression(
                        &mut code, vm, &mut self.compiler, &mut self.backend, &options)?;
                    compile_result.register_global(val.id().unwrap(), &mut self.compiler.async_state);
                    match code.execute(vm, &compile_result.stack, &self.compiler.mir_phase.types, &self.backend) {
                        Err(_err) => {
                            return Err(anyhow!("panic in execution of global variable"));
                        },
                        Ok(eval_result) => {
                            self.backend.register_global_var(*val.id().unwrap(), eval_result)?;
                        },
                    }
                },
                HirItem::Const(val) => {
                    let mut code = val.value
                        .prepare_mir_eval(&mut self.compiler, &mut self.backend, Context::Comptime)?;
                    let options = CompileOptions {
                        comptime_only: true,
                        .. Default::default()
                    };
                    let compile_result = compile_expression(
                        &mut code, vm, &mut self.compiler, &mut self.backend, &options)?;
                    match code.execute(vm, &compile_result.stack, &self.compiler.mir_phase.types, &self.backend) {
                        Err(_err) => {
                            return Err(anyhow!("panic in execution of global variable"));
                        },
                        Ok(eval_result) => {
                            let lit = eval_result
                                .into_literal(&self.compiler.mir_phase.types)
                                .ok_or_else(|| anyhow!("failed to create literal value from evaluated constant data"))?;
                            self.compiler.mir_phase.types.insert_const_value::<JIT<Runtime>>(
                                *val.id().unwrap(), lit)?;
                        },
                    }
                },
                HirItem::Submod(m, _) => self.compile_globals(m, vm)?,
                _ => (),
            }
        }
        Ok(())
    }

    fn find_function_from_name(
        &mut self,
        name: ModuleSrc,
    ) -> Result<(EdlTypeId, Option<EdlTypeInstance>, EdlParameterDef), anyhow::Error> {
        let code = name.get_src()?;
        let ast_name = AstTypeName::parse(&mut self.compiler
            .create_parser(&code, name.clone()))
            .in_file(name.clone())
            .map_err(|err| self.compiler.report_ast_err(err))?;
        let hir_name = ast_name.hir_repr(&mut self.compiler.phase)?;
        let (last, raw_associated_type) = hir_name.extract_last();
        let (func, ass_ty) = if let Some(mut raw) = raw_associated_type {
            let ty = raw.as_type_instance(last.pos, &mut self.compiler.phase)?;
            match ty {
                SegmentType::Type(ty) => {
                    let func = self.compiler.phase.res
                        .find_associated_item(&ty, &last.path)
                        .ok_or_else(|| anyhow!("no function '{}' associated to type '{:?}'", last.path, ty))?;
                    let ItemVariant::Fn(func_id) = &func.variant else {
                        return Err(anyhow!("item associated to type is not a function"));
                    };
                    (*func_id, Some(ty))
                },
                SegmentType::Trait(tr) => {
                    let func = self.compiler.phase.res
                        .find_associated_trait_item(&tr, &last.path)
                        .ok_or_else(|| anyhow!("no function '{}' associated to trait '{:?}'", last.path, tr))?;
                    let ItemVariant::Fn(func_id) = &func.variant else {
                        return Err(anyhow!("item associated to trait is not a function"));
                    };
                    (*func_id, None)
                },
            }
        } else {
            let func = self.compiler.phase.res
                .find_top_level_function(&last.path, &self.compiler.phase.types)
                .ok_or_else(|| anyhow!("function does not exist"))?;
            (func, None)
        };

        let sig = self.compiler.phase.types.get_fn_signature(func)?
            .clone();
        let ast_param = last.params
            .parse_env(sig.env, &mut self.compiler.phase)
            .in_file(name)?;
        let mut hir_param = ast_param.hir_repr(&mut self.compiler.phase)?;
        let edl_param = hir_param.edl_repr(sig.env, &mut self.compiler.phase)?;
        if !edl_param.is_fully_resolved() {
            return Err(anyhow!("generic parameters not fully resolved"));
        }
        Ok((func, ass_ty, edl_param))
    }

    fn format_function_instance(
        &mut self,
        func_ty: EdlTypeId,
        params: EdlParameterDef,
        associated_type: Option<EdlTypeInstance>,
    ) -> Result<EdlFnInstance, anyhow::Error> {
        if let Some(ass_ty) = associated_type {
            let (mut stack, replacements) = self.compiler.phase
                .find_parameter_stack(func_ty, params, ass_ty.clone())?;
            let inv_replacements = replacements
                .inverse(&mut self.compiler.phase.types)?;
            stack.replace_all(&inv_replacements, &self.compiler.phase.types);

            Ok(EdlFnInstance {
                func: func_ty,
                associated_ty: Some(ass_ty),
                param: stack,
            })
        } else {
            let mut stack = EdlParamStack::default();
            stack.insert_def(params);

            Ok(EdlFnInstance {
                func: func_ty,
                associated_ty: None,
                param: stack,
            })
        }
    }

    unsafe fn get_function_ptr(&mut self, instance: &EdlFnInstance) -> Result<*const u8, anyhow::Error> {
        let mir_id = {
            let mut funcs = self.backend.func_reg.borrow_mut();
            let mir_id = funcs
                .mir_id(
                    instance,
                    &mut self.compiler.phase,
                    &mut self.compiler.mir_phase,
                    ComptimeParams::empty(),
                    false,
                )?;
            mir_id
        };


        // make sure function is compiled
        let mut vm = ExecutorVM::new(24 * 1024 * 1024); // 24 MiB stack
        process_comptime_functions(&mut vm, &mut self.compiler, &mut self.backend)?;
        process_function_mir_pass(&mut vm, &mut self.compiler, &mut self.backend)?;
        self.backend
            .compile_associated_functions(&mut self.compiler.mir_phase, &mut self.compiler.phase)?;

        let ptr = unsafe { self.backend.get_func_ptr(mir_id) }
            .ok_or_else(|| anyhow!("function not compiled"))?;
        Ok(ptr)
    }

    /// Checks if an EDL type has an FFI compatible layout to a Rust type.
    /// This method does not check if the types are actually equivalent; in many cases such a check
    /// is actually impossible and usually also not what you want.
    pub fn check_layout_ffi_compatible<Rust: MirLayout>(
        &mut self,
        edl_type: EdlMaybeType,
    ) -> Result<(), anyhow::Error> {
        if !edl_type.is_fully_resolved() {
            return Err(anyhow!("return type not fully resolved"));
        }
        let mir_ret = self.compiler.mir_phase.types
            .mir_id(&edl_type.unwrap(), &self.compiler.phase.types)?;
        if self.compiler.mir_phase.types.byte_size(mir_ret).unwrap() != size_of::<Rust>() {
            return Err(anyhow!("size of return types does not match rust type"));
        }
        if self.compiler.mir_phase.types.byte_alignment(mir_ret).unwrap() != align_of::<Rust>() {
            return Err(anyhow!("alignment of return types does not match rust type"));
        }
        let ret_byte_layout = self.compiler.mir_phase.types.byte_layout(mir_ret).unwrap();
        let exp_layout = Rust::layout(&self.compiler.mir_phase.types);
        let mut exp_byte_layout = ByteLayout::default_high();
        exp_layout.layout.float_bytes(exp_layout.size, &self.compiler.mir_phase.types, &mut exp_byte_layout);
        if ret_byte_layout != exp_byte_layout {
            return Err(anyhow!("layout of return types does not match rust type"));
        }
        Ok(())
    }

    fn prepare_module(&mut self, module: &HirModule) -> Result<(), anyhow::Error> {
        match self.compiler.prepare_mir() {
            Ok(()) => Ok(()),
            Err(err) => {
                log::error!("{}", ErrorFormatter::new(&self.compiler, err.clone()));
                Err(err)
            }
        }?;
        module.register_function_definitions(&mut self.backend.func_reg.borrow_mut());
        let mut vm = ExecutorVM::new(24 * 1024 * 1024); // 24 MiB stack
        self.compile_globals(module, &mut vm)?;
        Ok(())
    }

    /// Compiles an entire **fracht** that compiles to a binary.
    ///
    /// # Example
    ///
    /// ```rust
    /// use std::path::Path;
    /// use edlc_core::prelude::FileSupplier;
    /// use edlc_codegen_cranelift::prelude::{CraneliftJIT, TypedProgram};
    ///
    /// let mut compiler = CraneliftJIT::<()>::default();
    /// compiler.init().unwrap();
    ///
    /// let prog: TypedProgram<(), _> = compiler.compile_bin(
    ///     "test_bin",
    ///     &FileSupplier::new(Path::new("test/test_bin/src/")).unwrap(),
    ///     "main"
    /// ).unwrap();
    ///
    /// prog.exec(&mut compiler.backend).unwrap();
    /// ```
    pub fn compile_bin<Src: SrcSupplier, R: MirLayout + 'static>(
        &mut self,
        name: &str,
        supplier: &Src,
        entry: ModuleSrc
    ) -> Result<extern "C" fn() -> R, anyhow::Error> {
        let _module = self.load_bin(name, supplier)?;
        self.get_named_function(entry)
    }

    pub fn load_bin<Src: SrcSupplier>(
        &mut self,
        name: &str,
        supplier: &Src,
    ) -> Result<HirModule, anyhow::Error> {
        let module = match self.compiler.parse_bin(name, supplier) {
            Ok(module) => Ok(module),
            Err(err) => {
                log::error!("{}", ErrorFormatter::new(&self.compiler, err.clone()));
                Err(err)
            },
        }?;
        self.prepare_module(&module)?;
        Ok(module)
    }

    /// Completes the first compilation stages for a binary.
    /// If there are any errors in the source code that materialize during these compilation stages,
    /// the will be reported using the current reporter target.
    ///
    /// # Incomplete Checks
    ///
    /// Please note that this check is complete; since a full compile would require actually
    /// evaluating `comptime` expressions, only a part of the full pipeline can actually be run.
    pub fn check_bin<Src: SrcSupplier>(
        &mut self,
        name: &str,
        supplier: &Src,
    ) -> Result<(), anyhow::Error> {
        let _module = self.compiler.parse_bin(name, supplier)?;
        Ok(())
    }

    pub fn check_lib<Src: SrcSupplier>(
        &mut self,
        name: &str,
        supplier: &Src,
    ) -> Result<(), anyhow::Error> {
        let _module = self.compiler.parse_lib(name, supplier)?;
        Ok(())
    }

    /// Compiles an entire **fracht** that compiles to a library.
    pub fn compile_lib<Src: SrcSupplier>(
        &mut self,
        name: &str,
        supplier: &Src
    ) -> Result<(), anyhow::Error> {
        let _module = self.load_lib(name, supplier)?;
        Ok(())
    }

    pub fn load_lib<Src: SrcSupplier>(
        &mut self,
        name: &str,
        supplier: &Src
    ) -> Result<HirModule, anyhow::Error> {
        let module = match self.compiler.parse_lib(name, supplier) {
            Ok(module) => Ok(module),
            Err(err) => {
                log::error!("{}", ErrorFormatter::new(&self.compiler, err.clone()));
                Err(err)
            }
        }?;
        self.prepare_module(&module)?;
        Ok(module)
    }

    /// Runs the tests in a JIT module.
    pub fn test_module(
        &mut self,
        module: &HirModule,
        test_name: &Regex,
        path: Option<&QualifierName>,
    ) -> Result<TestReport, anyhow::Error> {
        self
            .get_test_cases(test_name, &module, path, "test")?
            .run(self)
    }

    pub fn run_test<Src: SrcSupplier>(
        &mut self,
        name: &str,
        supplier: &Src,
        is_lib: bool,
        test_name: &Regex,
        path: Option<&QualifierName>,
    ) -> Result<TestReport, anyhow::Error> {
        let module = if is_lib {
            self.load_lib(name, supplier)?
        } else {
            self.load_bin(name, supplier)?
        };
        self.prepare_module(&module)?;
        self.test_module(&module, test_name, path)
    }

    pub fn run_bench<Src: SrcSupplier>(
        &mut self,
        name: &str,
        supplier: &Src,
        is_lib: bool,
        test_name: &Regex,
        path: Option<&QualifierName>,
        bencher: &mut impl JITBencher<Runtime>,
    ) -> Result<TestReport, anyhow::Error> {
        let module = if is_lib {
            self.load_lib(name, supplier)?
        } else {
            self.load_bin(name, supplier)?
        };
        self.prepare_module(&module)?;

        self
            .get_test_cases(test_name, &module, path, "bench")?
            .bench(bencher, self)
    }

    pub fn test_cases(
        &mut self,
        name: &Regex,
        module: &HirModule,
        path: Option<&QualifierName>,
    ) -> Result<TestExec, anyhow::Error> {
        self.get_test_cases(name, module, path, "test")
    }

    pub fn bench_cases(
        &mut self,
        name: &Regex,
        module: &HirModule,
        path: Option<&QualifierName>,
    ) -> Result<TestExec, anyhow::Error> {
        self.get_test_cases(name, module, path, "bench")
    }

    fn get_test_cases(
        &mut self,
        name: &Regex,
        module: &HirModule,
        path: Option<&QualifierName>,
        ident_str: &str,
    ) -> Result<TestExec, anyhow::Error> {
        let regex = Regex::new(&format!(
            r"^{}{}",
            ident_str,
            r"(?:\(((?:\s*([a-zA-Z_]\w*)\s*=\s*([^,)\s]+)\s*,?\s*)*)\))?"
        ))?;
        let key_value_regex = Regex::new(r"([a-zA-Z_]\w*)\s*=\s*([^,)\s]+)")?;
        let setup_regex = Regex::new(r"^setup")?;
        let teardown_regex = Regex::new(r"^teardown")?;

        let Some(test_cases) = module.find_function_with_annotation(&regex, name, path) else {
            return Ok(TestExec {
                stubs: vec![],
            });
        };
        let mut test_cases_out = Vec::new();
        for (test_function, annotation) in test_cases {
            let Some(func) = self.get_surface_function(test_function)? else {
                continue;
            };

            // get signature name
            let full_name = self.compiler.phase.types
                .get_fn_qualifier(test_function)?
                .as_ref()
                .and_then(|name| name.trim(1));

            // capture setup and teardown
            let mut setup_functions = Vec::new();
            let mut teardown_functions = Vec::new();
            if let Some(captures) = regex.captures(&annotation) {
                if let Some(g1) = captures.get(1) {
                    for (_, [key, value]) in key_value_regex
                        .captures_iter(g1.as_str())
                        .map(|c| c.extract()) {
                        match key {
                            "setup" => {
                                let mut setup = self.get_surface_functions(
                                    module,
                                    &setup_regex,
                                    full_name.as_ref(),
                                    &Regex::new(value)?,
                                )?;
                                setup_functions.append(&mut setup);
                            },
                            "teardown" => {
                                let mut teardown = self.get_surface_functions(
                                    module,
                                    &teardown_regex,
                                    full_name.as_ref(),
                                    &Regex::new(value)?,
                                )?;
                                teardown_functions.append(&mut teardown);
                            },
                            _ => (),
                        }
                    }
                }
            }

            test_cases_out.push(UnitTest {
                id: test_function,
                stub: func,
                setup: setup_functions,
                teardown: teardown_functions,
            });
        }
        Ok(TestExec {
            stubs: test_cases_out,
        })
    }

    fn get_surface_function(&mut self, func: EdlTypeId) -> Result<Option<extern "C" fn()>, anyhow::Error> {
        let sig = self.compiler.phase.types.get_fn_signature(func)?;
        let env = self.compiler.phase.types.get_env(sig.env).unwrap();
        if sig.params.is_empty() && sig.ret.ty == edl_type::EDL_EMPTY && env.params.is_empty() {
            let param = EdlParameterDef::new(env, sig.env);
            let func: extern "C" fn() = self.get_function(func, param, None)?;
            Ok(Some(func))
        } else {
            Ok(None)
        }
    }

    fn get_surface_functions(
        &mut self,
        module: &HirModule,
        regex: &Regex,
        path: Option<&QualifierName>,
        name: &Regex,
    ) -> Result<Vec<extern "C" fn()>, anyhow::Error> {
        let mut out = Vec::new();
        let Some(setup_funcs) = module.find_function_with_annotation(regex, name, path) else {
            return Ok(out);
        };
        for (func, _annotation) in setup_funcs {
            if let Some(func) = self.get_surface_function(func)? {
                out.push(func);
            }
        }
        Ok(out)
    }

    pub fn compile_script<Src: SrcSupplier, R: MirLayout>(
        &mut self,
        name: &str,
        supplier: &Src,
        entry: ModuleSrc,
    ) -> Result<extern "C" fn() -> R, anyhow::Error> {
        let module = match self.compiler.parse_script(name, supplier, name) {
            Ok(module) => Ok(module),
            Err(err) => {
                log::error!("{}", ErrorFormatter::new(&self.compiler, err.clone()));
                Err(err)
            },
        }?;
        self.prepare_module(&module)?;
        self.get_named_function(entry)
    }

    /// Evaluates an expression inside the compiler internal VM.
    ///
    /// # Regarding the 'Quick'
    ///
    /// Quick in this case refers to the code generation overhead.
    /// Since this function evaluates the expression on the VM by executing the MIR representation
    /// directly, there is no code-gen overhead at all, leading to a quicker start of the
    /// evaluation sequence.
    /// However, since the VM is _much_ slower than JIT-generated machine code, the runtime of the
    /// code itself will be much slower than through a normal eval.
    pub fn quick_eval<T: 'static>(
        &mut self,
        module: &QualifierName,
        src: &ModuleSrc,
        output_type: &EdlMaybeType,
        context: Context,
    ) -> Result<T, anyhow::Error> {
        if !output_type.is_fully_resolved() {
            return Err(anyhow!("output type must be fully resolved"));
        }
        let mir_ty = self.compiler.mir_phase.types
            .mir_id(&output_type.clone().unwrap(), &self.compiler.phase.types)?;
        if self.compiler.mir_phase.types.get_type_from_rust::<T>() != Some(mir_ty) {
            return Err(anyhow!("output type does not match expected type"));
        }

        let exec = match context {
            Context::Runtime => ExecType::Runtime,
            Context::Comptime => ExecType::Comptime(SrcPos::default()),
            Context::MaybeComptime => ExecType::MaybeComptime(SrcPos::default()),
        };
        let hir = Self::compile_to_hir(&mut self.compiler, module, src, exec, output_type)?;
        let parameters = [];
        let mut body = MirFlowGraph::new(
            parameters.into_iter(),
            mir_ty,
            context,
            src.clone(),
            DebugSymbols { pos: SrcPos::default() },
            *hir.scope(),
        );
        let ret_value = body.create_temp_variable(mir_ty);

        let mut var_mapper = VariableMapper::new();
        let mut loop_mapper = LoopMapper::new();
        let current_block = {
            let mut graph_writer = MirGraph {
                current_block: body.root(),
                graph: &mut body,
                mir_phase: &mut self.compiler.mir_phase,
                hir_phase: &mut self.compiler.phase,
                mir_funcs: &mut self.backend.func_reg_mut(),
                var_mapper: &mut var_mapper,
                loop_mapper: &mut loop_mapper,
            };
            hir.write_to_graph(&mut graph_writer, ret_value)?;
            graph_writer.current_block
        };
        body.insert_return(current_block, ret_value, DebugSymbols { pos: SrcPos::default() });
        body.seal();

        let mut vm = ExecutorVM::new(24 * 1024 * 1024);
        let options = CompileOptions::default();
        let compile_result = compile_expression(
            &mut body,
            &mut vm,
            &mut self.compiler,
            &mut self.backend,
            &options,
        )?;
        self.backend.compile_associated_functions(
            &mut self.compiler.mir_phase,
            &mut self.compiler.phase,
        )?;
        vm.alloc_stack_frame(&compile_result.stack);
        match body.execute(&mut vm, &compile_result.stack, &self.compiler.mir_phase.types, &self.backend) {
            Err(_err) => {
                Err(anyhow!("failed to execute expression"))
            },
            Ok(val) => {
                Ok(unsafe { val.into() })
            }
        }
    }

    pub fn compile_expr<R: Debug + 'static>(
        &mut self,
        module: &QualifierName,
        src: ModuleSrc,
    ) -> Result<TypedProgram<R, Runtime>, anyhow::Error> {
        todo!()
    }

    pub fn compile_expr_untyped(
        &mut self,
        module: &QualifierName,
        src: ModuleSrc,
    ) -> Result<Program<Runtime>, anyhow::Error> {
        todo!()
    }

    pub fn compile_expr_with_settings<R: Debug + 'static>(
        &mut self,
        module: &QualifierName,
        src: ModuleSrc,
        settings: OptSettings,
    ) -> Result<TypedProgram<R, Runtime>, anyhow::Error> {
        todo!()
    }

    pub fn compile_expr_untyped_with_settings(
        &mut self,
        module: &QualifierName,
        src: ModuleSrc,
        settings: OptSettings,
    ) -> Result<Program<Runtime>, anyhow::Error> {
        todo!()
    }
}

#[derive(Debug, Default)]
pub struct OptSettings {
    pub optimize: bool,
}


impl<Runtime: 'static> JitCompiler for CraneliftJIT<Runtime> {
    type B = JIT<Runtime>;

    fn compiler(&mut self) -> &mut EdlCompiler {
        &mut self.compiler
    }

    fn backend(&mut self) -> &mut Self::B {
        &mut self.backend
    }
}

#[cfg(test)]
mod test {
    use std::{any, slice};
    use std::collections::HashMap;
    use std::fmt::{Display, Formatter};
    use std::marker::PhantomData;
    use std::path::Path;
    use std::time::SystemTime;
    use edlc_core::inline_code;
    use edlc_core::prelude::{AmorphusDataCopy, FileSupplier};
    use edlc_core::prelude::mir_str::FatPtr;
    use edlc_core::prelude::mir_type::layout::{Layout, MirLayout, OffsetStructLayoutBuilder, StructLayoutBuilder};
    use edlc_core::prelude::mir_type::MirTypeRegistry;
    use log::{error, info};
    use regex::Regex;
    use edlc_core::prelude::ast_type_def::LayoutOptions;
    use edlc_core::prelude::edl_type::{EdlMaybeType, EdlRepresentation, EdlTypeId};
    use edlc_core::prelude::mir_expr::Context;
    use edlc_core::resolver::QualifierName;
    use edlc_layout::MirLayout;
    use crate::compiler::{TypedProgram};
    use crate::executor::{CatchUnwind, CraneliftJIT, FunctionContainer, JITBencher};
    use crate::{jit_func, jit_panic, setup_logger};
    use crate::expr_format;
    use crate::prelude::*;
    use crate::unwind::{PanicData, PanicMessage, TrapHandler};

    #[derive(Debug)]
    #[repr(C)]
    struct MyData(f64, f64);

    impl MirLayout for MyData {
        fn layout(types: &MirTypeRegistry) -> Layout {
            let mut builder = StructLayoutBuilder::default();
            builder.add("0".to_string(), types.f64(), types);
            builder.add("1".to_string(), types.f64(), types);
            builder.make::<Self>()
        }
    }

    #[test]
    fn test_simple_vm() -> Result<(), anyhow::Error> {
        let _ = crate::setup_logger();
        let mut compiler = CraneliftJIT::<()>::default();
        compiler.init()?;

        compiler.compiler.prepare_module(&vec!["std"].into())?;
        let fn_id = compiler.compiler.parse_fn_signature(inline_code!("fn println<T>(val: T)"))?;
        jit_func!(compiler, fn<"str";>(fn_id),
            fn println<>(line: FatPtr) -> () where; {
                let msg = unsafe {
                    std::str::from_utf8_unchecked(
                        slice::from_raw_parts(line.ptr.0 as *const u8, line.size))
                };
                info!("{}", msg);
            }
        );
        jit_func!(compiler, fn<"i32";>(fn_id),
            fn println_i32<>(val: i32) -> () where; {
                info!("{}", val);
            }
        );
        jit_func!(compiler, fn<"bool";>(fn_id),
            fn println_bool<>(val: bool) -> () where; {
                info!("{}", val);
            }
        );
        jit_func!(compiler, fn<"f64";>(fn_id),
            fn println_bool<>(val: f64) -> () where; {
                info!("{}", val);
            }
        );
        jit_func!(compiler, fn<"f32";>(fn_id),
            fn println_bool<>(val: f32) -> () where; {
                info!("{}", val);
            }
        );

        compiler.compile_module(vec!["test"].into(), edlc_core::inline_code!(r#"
use std::println;

fn test() -> i32 {
    println("This machine is my Temple");
    println("each one a sacred Shrine.");
    println("I name every piston Blessed");
    println("and every gear Divine.");
    13
}
        "#))?;

        // execute in VM
        let output_ty = compiler.compiler.phase.types.i32();
        let output: i32 = compiler.quick_eval(
            &vec!["test"].into(),
            &inline_code!(r#"
{
    std::println("hello, world!");
    test()
}
            "#),
            &EdlMaybeType::Fixed(output_ty),
            Context::Runtime,
        )?;
        assert_eq!(output, 13);
        Ok(())
    }

    #[test]
    fn test_simple_jit() -> Result<(), anyhow::Error> {
        let _ = crate::setup_logger();
        let mut compiler = CraneliftJIT::<()>::default();
        compiler.init()?;

        compiler.compiler.prepare_module(&vec!["std"].into())?;
        let fn_id = compiler.compiler.parse_fn_signature(inline_code!("fn println<T>(val: T)"))?;
        jit_func!(compiler, fn<"str";>(fn_id),
            fn println<>(line: FatPtr) -> () where; {
                let msg = unsafe {
                    std::str::from_utf8_unchecked(
                        slice::from_raw_parts(line.ptr.0 as *const u8, line.size))
                };
                info!("{}", msg);
            }
        );
        jit_func!(compiler, fn<"i32";>(fn_id),
            fn println_i32<>(val: i32) -> () where; {
                info!("{}", val);
            }
        );
        jit_func!(compiler, fn<"bool";>(fn_id),
            fn println_bool<>(val: bool) -> () where; {
                info!("{}", val);
            }
        );
        jit_func!(compiler, fn<"f64";>(fn_id),
            fn println_bool<>(val: f64) -> () where; {
                info!("{}", val);
            }
        );
        jit_func!(compiler, fn<"f32";>(fn_id),
            fn println_bool<>(val: f32) -> () where; {
                info!("{}", val);
            }
        );

        compiler.compile_module(vec!["test"].into(), edlc_core::inline_code!(r#"
use std::println;

fn test() -> i32 {
    println("This machine is my Temple");
    println("each one a sacred Shrine.");
    println("I name every piston Blessed");
    println("and every gear Divine.");
    13
}
        "#))?;

        // execute in JIT compiler
        let program: extern "C" fn() -> i32 = compiler
            .get_named_function(inline_code!("test"))?;
        assert_eq!(program(), 13);
        Ok(())
    }

    #[test]
    fn test_associated() -> Result<(), anyhow::Error> {
        let _ = crate::setup_logger();
        let mut compiler = CraneliftJIT::<()>::default();
        compiler.init()?;

        compiler.compiler.prepare_module(&vec!["std"].into())?;
        let fn_id = compiler.compiler.parse_fn_signature(inline_code!("fn println<T>(val: T)"))?;
        jit_func!(compiler, fn<"str";>(fn_id),
            fn println<>(line: FatPtr) -> () where; {
                let msg = unsafe {
                    std::str::from_utf8_unchecked(
                        slice::from_raw_parts(line.ptr.0 as *const u8, line.size))
                };
                info!("{}", msg);
            }
        );
        jit_func!(compiler, fn<"i32";>(fn_id),
            fn println_i32<>(val: i32) -> () where; {
                info!("{}", val);
            }
        );
        jit_func!(compiler, fn<"bool";>(fn_id),
            fn println_bool<>(val: bool) -> () where; {
                info!("{}", val);
            }
        );
        jit_func!(compiler, fn<"f64";>(fn_id),
            fn println_bool<>(val: f64) -> () where; {
                info!("{}", val);
            }
        );
        jit_func!(compiler, fn<"f32";>(fn_id),
            fn println_bool<>(val: f32) -> () where; {
                info!("{}", val);
            }
        );


        compiler.compiler.prepare_module(&vec!["std", "test"].into())?;
        let fn_id = compiler.compiler.parse_fn_signature(inline_code!("?comptime fn assert(val: bool, msg: str)"))?;
        jit_func!(compiler, fn(fn_id),
            const fn assert<>(val: bool, msg: FatPtr) -> () where; {
                if !val {
                    let msg = unsafe { std::str::from_utf8_unchecked(
                        slice::from_raw_parts(msg.ptr.0 as *const u8, msg.size)) };
                    error!("assertion failed: {msg}");
                }
            }
        );

        compiler.compiler.change_current_module(&vec!["std"].into());
        compiler.compiler.parse_and_insert_type_def(inline_code!("MyData"), inline_code!("<>"))?;

        compiler.compiler.insert_type_instance::<MyData>(inline_code!("MyData"))?;
        // compiler.compiler.insert_type_instance::<MyData<f64>>("MyData<f64>")?;
        // compiler.compiler.insert_type_instance::<MyData<i32>>("MyData<i32>")?;

        compiler.compiler.insert_type_instance::<[f32; 16]>(inline_code!("[f32; 16]"))?;
        compiler.compiler.insert_type_instance::<[f64; 16]>(inline_code!("[f64; 16]"))?;
        compiler.compiler.insert_type_instance::<[i32; 16]>(inline_code!("[i32; 16]"))?;

        let [new, get_buf, get_key] = compiler.compiler.parse_impl(
            inline_code!("<>"),
            inline_code!("MyData"),
            [
                inline_code!(r#"
                /// Creates a new [MyData] instance.
                ?comptime fn new(key: f64, repeat: f64) -> MyData"#),
                inline_code!("?comptime fn get_buf(self) -> f64"),
                inline_code!("?comptime fn get_key(self) -> f64"),
            ],
            None
        )?;

        jit_func!(for ("MyData") impl compiler, fn(new),
            const fn new_data<>(key: f64, repeat: f64) -> MyData where; {
                MyData(key, repeat)
            }
        );
        jit_func!(for ("MyData<>") impl compiler, fn(get_buf),
            const fn data_get_buf<>(this: MyData) -> f64 where; {
                this.1
            }
        );
        jit_func!(for ("MyData<>") impl compiler, fn(get_key),
            const fn data_get_key<>(this: MyData) -> f64 where; {
                this.0
            }
        );

        compiler.compile_module(vec!["test"].into(), edlc_core::inline_code!(r#"
use std::println;
use std::MyData;
use std::test::assert;

fn test() -> i32 {
    println("creating `MyData` instance...");
    let data: MyData = MyData::new(1234.0_f64, 1234.0_f64);
    println("asserting key...");
    println(data.get_key());
    println(data.get_key() == 1234.0);

    assert(data.get_key() == 1234.0, "wrong key");
    let buf: f64 = data.get_buf();
    assert(buf == 1234.0, "wrong data at index 0");

    println("This machine is my Temple");
    println("each one a sacred Shrine.");
    println("I name every piston Blessed");
    println("and every gear Divine.");
    0
}
        "#))?;

        let program: extern "C" fn() -> i32 = compiler
            .get_named_function(inline_code!("test"))?;
        assert_eq!(program(), 0);
        Ok(())
    }

    #[test]
    fn test_fracht() -> Result<(), anyhow::Error> {
        let _ = setup_logger();
        let mut compiler = CraneliftJIT::<()>::default();
        compiler.init()?;

        compiler.compiler.prepare_module(&vec!["std", "io"].into())?;
        let print_fs = compiler.compiler.parse_fn_signature(
            inline_code!(r#"
            /// Prints to the default terminal output.
            fn print<T>(msg: T)"#),
        )?;

        jit_func!((&mut compiler), fn<"str";>(print_fs),
            fn print_str<>(msg: FatPtr) -> () where; {
                let msg = unsafe {
                    std::str::from_utf8_unchecked(
                        std::slice::from_raw_parts(msg.ptr.0 as *const u8, msg.size)
                    )
                };
                print!("{msg}");
            }
        );
        jit_func!((&mut compiler), fn<"f32";>(print_fs),
            fn print_f32<>(msg: f32) -> () where; {
                print!("{msg}");
            }
        );
        jit_func!((&mut compiler), fn<"f64";>(print_fs),
            fn print_f64<>(msg: f64) -> () where; {
                print!("{msg}");
            }
        );
        jit_func!((&mut compiler), fn<"usize";>(print_fs),
            fn print_usize<>(msg: usize) -> () where; {
                print!("{msg}");
            }
        );
        jit_func!((&mut compiler), fn<"u32";>(print_fs),
            fn print_u32<>(msg: u32) -> () where; {
                print!("{msg}");
            }
        );
        jit_func!((&mut compiler), fn<"i32";>(print_fs),
            fn print_i32<>(msg: i32) -> () where; {
                print!("{msg}");
            }
        );

        compiler.compiler.prepare_module(&vec!["std"].into())?;
        let panic_fs = compiler.compiler.parse_fn_signature(
            inline_code!(r#"
            /// panics
            fn panic(msg: str) -> !
            "#),
        )?;

        jit_func!((&mut compiler), fn(panic_fs),
            fn panic<>(msg: FatPtr) -> () where; {
                let msg = unsafe {
                    std::str::from_utf8_unchecked(
                        std::slice::from_raw_parts(msg.ptr.0 as *const u8, msg.size)
                    )
                };
                panic!("{}", msg);
            }
        );

        compiler.compile_lib(
            "test_lib",
            &FileSupplier::new(Path::new("test/test_lib/src/")).unwrap(),
        )?;
        let prog: extern "C" fn() -> () = compiler.compile_bin(
            "test_bin",
            &FileSupplier::new(Path::new("test/test_bin/src/")).unwrap(),
            inline_code!("main")
        )?;

        prog();

        // execute a more complex script that uses parts of the original program for execution
        // let script: TypedProgram<f32, _> = compiler.compile_expr(
        //     &vec!["test_bin"].into(), inline_code!(r#"{
        //         let x: f32 = foo::pi;
        //
        //         let vec = SVector::new(1.0_f32, 2.0);
        //         vec.print();
        //         std::io::print("\n");
        //
        //         std::io::print(comptime { f32::cos(x) });
        //         std::io::print("\n");
        //         foo::pi.sin()
        //     }"#),
        // )?;
        //
        // println!();
        // println!(" ## executing script: ");
        // println!();
        // let x = script.exec(&mut compiler.backend)?;
        // println!("script result: {x}");
        Ok(())
    }

    #[test]
    fn test_test_bin() -> Result<(), anyhow::Error> {
        let _ = setup_logger();
        let mut compiler = CraneliftJIT::<()>::default();
        compiler.init()?;

        compiler.compiler.prepare_module(&vec!["std", "io"].into())?;
        let print_fs = compiler.compiler.parse_fn_signature(
            inline_code!(r#"
            /// Prints to the default terminal output.
            fn print<T>(msg: T)"#),
        )?;

        jit_func!((&mut compiler), fn<"str";>(print_fs),
            fn print_str<>(msg: FatPtr) -> () where; {
                let msg = unsafe {
                    std::str::from_utf8_unchecked(
                        std::slice::from_raw_parts(msg.ptr.0 as *const u8, msg.size)
                    )
                };
                print!("{msg}");
            }
        );
        jit_func!((&mut compiler), fn<"f32";>(print_fs),
            fn print_f32<>(msg: f32) -> () where; {
                print!("{msg}");
            }
        );
        jit_func!((&mut compiler), fn<"f64";>(print_fs),
            fn print_f64<>(msg: f64) -> () where; {
                print!("{msg}");
            }
        );
        jit_func!((&mut compiler), fn<"usize";>(print_fs),
            fn print_usize<>(msg: usize) -> () where; {
                print!("{msg}");
            }
        );
        jit_func!((&mut compiler), fn<"u32";>(print_fs),
            fn print_u32<>(msg: u32) -> () where; {
                print!("{msg}");
            }
        );
        jit_func!((&mut compiler), fn<"i32";>(print_fs),
            fn print_i32<>(msg: i32) -> () where; {
                print!("{msg}");
            }
        );

        compiler.compiler.prepare_module(&vec!["std"].into())?;
        let panic_fs = compiler.compiler.parse_fn_signature(
            inline_code!(r#"
            /// panics
            fn panic(msg: str) -> !
            "#),
        )?;

        jit_func!((&mut compiler), fn(panic_fs),
            fn panic<>(msg: FatPtr) -> () where; {
                let msg = unsafe {
                    std::str::from_utf8_unchecked(
                        std::slice::from_raw_parts(msg.ptr.0 as *const u8, msg.size)
                    )
                };
                jit_panic!("{}", msg);
            }
        );

        compiler.compile_lib(
            "test_lib",
            &FileSupplier::new(Path::new("test/test_lib/src/")).unwrap(),
        )?;
        let rep = compiler.run_test(
            "test_bin",
            &FileSupplier::new(Path::new("test/test_bin/src/")).unwrap(),
            false,
            &Regex::new(r".*").unwrap(),
            None,
        )?;
        rep.print(&compiler.compiler.phase.types, &compiler.compiler.phase.vars);
        Ok(())
    }


    #[test]
    fn test_bench_bin() -> Result<(), anyhow::Error> {
        let _ = setup_logger();
        let mut compiler = CraneliftJIT::<()>::default();
        compiler.init()?;

        compiler.compiler.prepare_module(&vec!["std", "io"].into())?;
        let print_fs = compiler.compiler.parse_fn_signature(
            inline_code!(r#"
            /// Prints to the default terminal output.
            fn print<T>(msg: T)"#),
        )?;

        jit_func!((&mut compiler), fn<"str";>(print_fs),
            fn print_str<>(msg: FatPtr) -> () where; {
                let msg = unsafe {
                    std::str::from_utf8_unchecked(
                        std::slice::from_raw_parts(msg.ptr.0 as *const u8, msg.size)
                    )
                };
                print!("{msg}");
            }
        );
        jit_func!((&mut compiler), fn<"f32";>(print_fs),
            fn print_f32<>(msg: f32) -> () where; {
                print!("{msg}");
            }
        );
        jit_func!((&mut compiler), fn<"f64";>(print_fs),
            fn print_f64<>(msg: f64) -> () where; {
                print!("{msg}");
            }
        );
        jit_func!((&mut compiler), fn<"usize";>(print_fs),
            fn print_usize<>(msg: usize) -> () where; {
                print!("{msg}");
            }
        );
        jit_func!((&mut compiler), fn<"u32";>(print_fs),
            fn print_u32<>(msg: u32) -> () where; {
                print!("{msg}");
            }
        );
        jit_func!((&mut compiler), fn<"u64";>(print_fs),
            fn print_u64<>(msg: u64) -> () where; {
                print!("{msg}");
            }
        );
        jit_func!((&mut compiler), fn<"i32";>(print_fs),
            fn print_i32<>(msg: i32) -> () where; {
                print!("{msg}");
            }
        );

        compiler.compiler.prepare_module(&vec!["std"].into())?;
        let panic_fs = compiler.compiler.parse_fn_signature(
            inline_code!(r#"
            /// panics
            fn panic(msg: str) -> !
            "#),
        )?;

        jit_func!((&mut compiler), fn(panic_fs),
            fn panic<>(msg: FatPtr) -> () where; {
                let msg = unsafe {
                    std::str::from_utf8_unchecked(
                        std::slice::from_raw_parts(msg.ptr.0 as *const u8, msg.size)
                    )
                };
                jit_panic!("{}", msg);
            }
        );

        compiler.compile_lib(
            "test_lib",
            &FileSupplier::new(Path::new("test/test_lib/src/")).unwrap(),
        )?;

        struct SimpleBencher {
            start_time: SystemTime,
            end_time: SystemTime,
            current_fn: Option<String>,
            current_sum: u128,
            averages: HashMap<String, u64>,
        }

        impl<R: 'static> JITBencher<R> for SimpleBencher {
            fn start_bench(&mut self, name: &QualifierName, _jit: &CraneliftJIT<R>) -> usize {
                self.current_fn = Some(name.to_string());
                self.current_sum = 0;
                20
            }

            fn start_round(&mut self, _jit: &CraneliftJIT<R>) {
                self.start_time = SystemTime::now();
            }

            fn stop_round(&mut self, _jit: &CraneliftJIT<R>) {
                self.end_time = SystemTime::now();
                self.current_sum += self.end_time.duration_since(self.start_time).unwrap().as_micros();
            }

            fn end_bench(&mut self, _jit: &CraneliftJIT<R>) {
                self.averages.insert(
                    self.current_fn.as_ref().unwrap().to_string(),
                    (self.current_sum / 20) as u64,
                );
            }
        }

        let mut bencher = SimpleBencher {
            start_time: SystemTime::now(),
            end_time: SystemTime::now(),
            current_fn: None,
            current_sum: 0,
            averages: HashMap::new(),
        };
        let rep = compiler.run_bench(
            "test_bin",
            &FileSupplier::new(Path::new("test/test_bin/src/")).unwrap(),
            false,
            &Regex::new(r".*").unwrap(),
            None,
            &mut bencher,
        )?;

        rep.print(&compiler.compiler.phase.types, &compiler.compiler.phase.vars);
        println!("benchmarking result:");
        for (func, mu) in bencher.averages.iter() {
            println!(" - {func}: {mu} µs");
        }
        Ok(())
    }

    fn setup_print<Runtime>(compiler: &mut CraneliftJIT<Runtime>) -> Result<(), anyhow::Error> {
        compiler.compiler.prepare_module(&vec!["std", "io"].into())?;
        let print_fs = compiler.compiler.parse_fn_signature(
            inline_code!(r#"
            /// Prints to the default terminal output.
            fn print<T>(msg: T)"#),
        )?;

        jit_func!(compiler, fn<"str";>(print_fs),
            fn print_str<>(msg: FatPtr) -> () where; {
                let msg = unsafe {
                    std::str::from_utf8_unchecked(
                        std::slice::from_raw_parts(msg.ptr.0 as *const u8, msg.size)
                    )
                };
                print!("{msg}");
            }
        );
        jit_func!(compiler, fn<"f32";>(print_fs),
            fn print_f32<>(msg: f32) -> () where; {
                print!("{msg}");
            }
        );
        jit_func!(compiler, fn<"f64";>(print_fs),
            fn print_f64<>(msg: f64) -> () where; {
                print!("{msg}");
            }
        );
        jit_func!(compiler, fn<"usize";>(print_fs),
            fn print_usize<>(msg: usize) -> () where; {
                print!("{msg}");
            }
        );
        jit_func!(compiler, fn<"u32";>(print_fs),
            fn print_u32<>(msg: u32) -> () where; {
                print!("{msg}");
            }
        );
        jit_func!(compiler, fn<"u64";>(print_fs),
            fn print_u64<>(msg: u64) -> () where; {
                print!("{msg}");
            }
        );
        jit_func!(compiler, fn<"i32";>(print_fs),
            fn print_i32<>(msg: i32) -> () where; {
                print!("{msg}");
            }
        );
        Ok(())
    }

    #[test]
    fn test_unwind() -> Result<(), anyhow::Error> {
        let _ = setup_logger();
        let mut compiler = CraneliftJIT::<()>::default();
        compiler.init()?;
        setup_print(&mut compiler)?;

        compiler.compiler.prepare_module(&vec!["std"].into())?;
        let panic_fs = compiler.compiler.parse_fn_signature(
            inline_code!(r#"
            /// panics
            fn panic(msg: str) -> !
            "#),
        )?;

        jit_func!((&mut compiler), fn(panic_fs),
            fn panic<>(msg: FatPtr) -> () where; {
                let msg = unsafe {
                    std::str::from_utf8_unchecked(
                        std::slice::from_raw_parts(msg.ptr.0, msg.size)
                    )
                };
                unsafe { jit_panic!(msg) }
            }
        );

        compiler.compile_module(vec!["test"].into(), inline_code!(r#"
use std::io::print;
use std::panic;

fn foo(i: usize) -> usize {
    32 / i
}

fn test(i: usize) {
    print("hello, world!\n");
    let x = foo(i);
}

fn test_other() {
    panic("this is an error message");
}
        "#))?;

        let prog: extern "C" fn(usize) = compiler.get_named_function(inline_code!("test"))?;
        assert!(compiler.catch_unwind(prog, (0,)).is_err());

        let prog: extern "C" fn() = compiler.get_named_function(inline_code!("test_other"))?;
        match compiler.catch_unwind(prog, ()) {
            Ok(_) => panic!("that method should have panicked!"),
            Err(err) => {
                assert_eq!(err.msg.as_ref(), Some(&"this is an error message".to_string()));
            }
        }
        println!("panic handling was a success!");
        Ok(())
    }

    #[test]
    fn test_unwind_constant() -> Result<(), anyhow::Error> {
        let _ = setup_logger();
        let mut compiler = CraneliftJIT::<()>::default();
        compiler.init()?;
        setup_print(&mut compiler)?;

        compiler.compiler.prepare_module(&vec!["std"].into())?;
        let panic_fs = compiler.compiler.parse_fn_signature(
            inline_code!(r#"
            /// panics
            comptime fn load_resource() -> f32
            "#),
        )?;

        jit_func!((&mut compiler), fn(panic_fs),
            const fn panic<>() -> f32 where; {
                jit_panic!("cannot create source in this context")
            }
        );

        let compile_result = compiler
            .compile_module(vec!["test"].into(), inline_code!(r#"
use std::io::print;
use std::load_resource;

let data: f32 = load_resource();

fn test_other() {
    print("hello, world!\n");
}
        "#));
        assert!(compile_result.is_err());
        Ok(())
    }

    /// Regression test for the trap-handler refcount. Signal handlers are installed process-wide,
    /// so it must be safe to install/uninstall them concurrently from many threads. A per-thread
    /// refcount (the old bug) let one thread remove a handler that another thread still needed,
    /// which then aborted the process on the "wrong signal handler" check in `TrapHandler::drop`.
    /// This hammers the 0<->1 transitions across threads; with a process-wide refcount it must
    /// never abort.
    #[test]
    fn test_trap_handler_multithreaded() {
        const THREADS: usize = 4;
        const ITERS: usize = 500;
        let handles = (0..THREADS)
            .map(|_| {
                std::thread::spawn(|| {
                    for _ in 0..ITERS {
                        let handler = unsafe { TrapHandler::new() };
                        drop(handler);
                    }
                })
            })
            .collect::<Vec<_>>();
        for h in handles {
            h.join().unwrap();
        }
    }

    /// Test for non-trivial drop and copy implementations.
    #[test]
    fn test_drop_copy() -> Result<(), anyhow::Error> {
        /// Rest runtime
        struct Rt {
            rc_data: Vec<(usize, f32)>,
        }

        let _ = setup_logger();
        let mut compiler = CraneliftJIT::<Rt>::default();
        compiler.init()?;
        setup_print(&mut compiler)?;

        compiler.backend.insert_runtime(0, "default", Rt {
            rc_data: vec![],
        })?;

        compiler.compiler.prepare_module(&vec!["std"].into())?;
        compiler.compiler.define_type(inline_code!(r#"
    type Rc<T> = struct;
    "#), LayoutOptions {
            can_init: false,
            repr: EdlRepresentation::Rust,
        })?;

        #[derive(Debug)]
        struct MockRc<T> {
            index: usize,
            _t: PhantomData<T>,
        }

        impl<T: MirLayout + 'static> MirLayout for MockRc<T> {
            fn layout(types: &MirTypeRegistry) -> Layout {
                let mut builder = OffsetStructLayoutBuilder::default();
                builder.add_type::<usize>("counter".to_string(), types, std::mem::offset_of!(Self, index));
                builder.add_type::<PhantomData<T>>("data".to_string(), types, std::mem::offset_of!(Self, _t));
                builder.make::<Self>(types)
            }
        }

        compiler.compiler.insert_type_instance::<MockRc<f32>>(inline_code!("std::Rc<f32>"))?;

        let [new_rc] = compiler.compiler
            .parse_impl(
                inline_code!("<T>"),
                inline_code!("std::Rc<T>"),
                [
                    inline_code!(r#"
                    fn new(val: T) -> Self
                    "#)
                ],
                None,
            )?;
        let [copy_rc] = compiler.compiler
            .parse_impl(
                inline_code!("<T>"),
                inline_code!("std::Rc<T>"),
                [
                    inline_code!("fn copy(&self) -> Self"),
                ],
                Some((inline_code!("core::Copy"), inline_code!("<Rc<T>>"))),
            )?;
        let [drop_rc] = compiler.compiler
            .parse_impl(
                inline_code!("<T>"),
                inline_code!("std::Rc<T>"),
                [
                    inline_code!("fn drop(self)")
                ],
                Some((inline_code!("core::Drop"), inline_code!("<Rc<T>>"))),
            )?;

        jit_func!(for ("std::Rc<f32>") impl (&mut compiler), fn(new_rc), 0,
            fn new_rc_<>(runtime: Rt, val: f32) -> MockRc<f32> where; {
                let mut runtime = unsafe { &*runtime }
                    .as_ref().unwrap().write().unwrap();
                let index = runtime.rc_data.len();
                runtime.rc_data.push((1, val));
                MockRc {
                    index,
                    _t: PhantomData,
                }
            }
        );
        jit_func!(for ("std::Rc<f32>") impl (&mut compiler), fn(copy_rc), 0,
            fn copy_rc_<>(runtime: Rt, val: *const MockRc<f32>) -> MockRc<f32> where; {
                let mut runtime = unsafe { &*runtime }
                    .as_ref().unwrap().write().unwrap();
                let rc = unsafe { &*val };
                let index = rc.index;
                let old_num = runtime.rc_data[index].0;
                runtime.rc_data[index].0 += 1;
                println!("copied rc: {}", old_num);
                MockRc {
                    index,
                    _t: PhantomData,
                }
            }
        );
        jit_func!(for ("std::Rc<f32>") impl (&mut compiler), fn(drop_rc), 0,
            fn drop_rc_<>(runtime: Rt, val: MockRc<f32>) -> () where; {
                let mut runtime = unsafe { &*runtime }
                    .as_ref().unwrap().write().unwrap();
                let index = val.index;
                runtime.rc_data[index].0 -= 1;
                let instances = runtime.rc_data[index].0;
                println!("dropping rc: {:?} -> there are {} left", index, instances);
                if instances == 0 {
                    println!("rc is dropped for good!");
                }
            }
        );

        compiler.compile_module(vec!["test"].into(), inline_code!(r#"
use std::io::print;
use std::Rc;

fn test() {
    let rc: Rc<f32> = Rc::new(3.14);
    foo(rc);
    print("hello, world!\n");
    foo(rc);
}

fn foo(rc: Rc<f32>) {
    print("hello from foo!\n");
}
        "#))?;

        let prog: extern "C" fn() = compiler.get_named_function(inline_code!("test"))?;
        assert!(compiler.catch_unwind(prog, ()).is_ok());
        Ok(())
    }

    #[test]
    fn test_sync_logic() -> Result<(), anyhow::Error> {
        /// Rest runtime
        struct Rt {
            queue: Vec<Event>,
            event_counter: usize,
        }

        impl Rt {
            fn new() -> Self {
                Rt {
                    queue: vec![],
                    event_counter: 0,
                }
            }

            fn record_event(&mut self) -> Event {
                let id = self.event_counter;
                self.event_counter = self.event_counter.wrapping_add(1);
                let ev = Event(id);
                self.queue.push(ev);
                println!("recorded event {ev} into work queue");
                ev
            }

            fn sync_event(&mut self, ev: Event) {
                if let Some(idx) = self.queue.iter().position(|s| s == &ev) {
                    println!("synchronized event {ev} from work queue");
                    self.queue.remove(idx);
                } else {
                    jit_panic!("tried to sync on event that does not exit");
                }
            }
        }

        #[derive(Clone, Copy, Debug, PartialEq, Eq, MirLayout)]
        struct Event(usize);

        impl Display for Event {
            fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
                write!(f, "Event({:x})", self.0)
            }
        }

        let _ = setup_logger();
        let mut compiler = CraneliftJIT::<Rt>::default();
        compiler.init()?;
        setup_print(&mut compiler)?;

        compiler.backend.insert_runtime(0, "default", Rt::new())?;
        compiler.compiler.prepare_module(&vec!["std"].into())?;

        compiler.compiler.define_type(inline_code!(r#"
type Event = struct;
        "#), LayoutOptions {
            can_init: false,
            repr: EdlRepresentation::Rust,
        })?;
        compiler.compiler.register_event_type::<Event>(inline_code!("Event"))?;

        let [record, sync] = compiler.compiler.parse_impl(
            inline_code!("<>"),
            inline_code!("Event"),
            [
                inline_code!(r#"
                fn record() -> Self"#),
                inline_code!(r#"
                fn synchronize(self)
                "#),
            ],
            Some((inline_code!("core::Event"), inline_code!("<Event>"))),
        )?;
        jit_func!(for ("Event") impl compiler, fn(record), 0,
            fn record_ev_<>(
                runtime: Rt,
            ) -> Event where; {
                let mut runtime = unsafe { &*runtime }.as_ref().unwrap().write().unwrap();
                runtime.record_event()
            }
        );
        jit_func!(for ("Event") impl compiler, fn(sync), 0,
            fn synchronize_ev_<>(
                runtime: Rt,
                ev: Event
            ) -> () where; {
                let mut runtime = unsafe { &*runtime }.as_ref().unwrap().write().unwrap();
                runtime.sync_event(ev);
            }
        );

        compiler.compile_module(vec!["test"].into(), inline_code!(r#"
use std::io::print;

// create dummy field
type Field = struct {};
type BoundaryField = struct {};
type DevicePointer<T> = struct { ptr: usize };

impl Field {
    comptime fn new() -> Self {
        Field {}
    }

    comptime fn as_device_ptr(async self) -> async DevicePointer<Self> {
        DevicePointer { ptr: 0 }
    }
}

impl BoundaryField {
    comptime fn new() -> Self {
        BoundaryField {}
    }

    comptime fn as_device_ptr(async self) -> async DevicePointer<Self> {
        DevicePointer { ptr: 0 }
    }

    comptime fn field_as_ptr(async self) -> async DevicePointer<Field> {
        DevicePointer { ptr: 0 }
    }
}

// -- mock device stubs; these would be implemented as callbacks usually
async fn gradient(shared field: DevicePointer<BoundaryField>, async dst: DevicePointer<Field>) {
    print("  >> doing some gradient calculations! <<\n");
}
async fn laplace(shared field: DevicePointer<BoundaryField>, async dst: DevicePointer<Field>) {
    print("  >> doing some laplace calculations! <<\n");
}
async fn init_field(async field: DevicePointer<Field>) {
    print("  >> initializing field <<\n");
}

type LaplaceAction = struct {
    shared field: DevicePointer<BoundaryField>,
    async dst: DevicePointer<Field>,
};

impl LaplaceAction {
    comptime fn new(
        shared field: DevicePointer<BoundaryField>,
        async dst: DevicePointer<Field>,
    ) -> async Self {
        LaplaceAction { field, dst }
    }

    async fn dispatch(async self) {
        laplace(self.field, self.dst);
    }
}

// -- simplified higher-level functions
impl BoundaryField {
    async fn gradient(comptime self, comptime async dst: Field) {
        gradient(comptime { self.as_device_ptr() }, comptime { dst.as_device_ptr() });
    }

    async fn laplace(comptime self, comptime async dst: Field) {
        laplace(comptime { self.as_device_ptr() }, comptime { dst.as_device_ptr() });
    }

    async fn log(shared self) {
        print(" >> logging boundary field <<\n");
    }
}

// -- create global fields
let p = BoundaryField::new();
let u = BoundaryField::new();
let grad_p = BoundaryField::new();
let scalar_field = Field::new();

fn test() {
    print("starting synchronization tests...\n");
    gradient(comptime { p.as_device_ptr() }, comptime { grad_p.field_as_ptr() });
    print("gradient calculation dispatched\n");
    init_field(comptime { u.field_as_ptr() });
    print("velocity field init dispatched\n");

    // since we use the pressure gradient here, there should be a sync event
    // grad_p.laplace(scalar_field);
    let laplace_action = comptime {
        LaplaceAction::new(grad_p.as_device_ptr(), scalar_field.as_device_ptr())
    };
    // let laplace_action = comptime {
    //     LaplaceAction {
    //         field: grad_p.as_device_ptr(),
    //         dst: scalar_field.as_device_ptr(),
    //     }
    // };
    laplace_action.dispatch();
    print("laplace calculation dispatched\n");
    grad_p.log();
    print("logging dispatched\n");
}

fn log_velocity_laplace() {
    comptime {
        LaplaceAction {
            field: u.as_device_ptr(),
            dst: scalar_field.as_device_ptr(),
        }
    }.dispatch();
}

fn test_capture() {
    print("init capture test\n");
    init_field(comptime { u.field_as_ptr() });
    log_velocity_laplace();
    print("capture test exit\n");
}

fn test_readlock() {
    comptime {
        LaplaceAction::new(u.as_device_ptr(), scalar_field.as_device_ptr())
    }.dispatch();
    u.log();
    init_field(comptime { u.field_as_ptr() });
}
        "#))?;

        let proto_func = compiler.get_named_proto_function(inline_code!("test"))?;
        let prog: extern "C" fn() = proto_func.invoke(true)?;
        // let prog: extern "C" fn() = compiler.get_named_function(inline_code!("test"))?;
        assert!(compiler.catch_unwind(prog, ()).is_ok());

        println!("\n\n ---------------------------- \n\n");

        let capture_test: extern "C" fn() = compiler.get_named_function(inline_code!("test_capture"))?;
        assert!(compiler.catch_unwind(capture_test, ()).is_ok());

        println!("\n\n ---------------------------- \n\n");

        let readlock_test: extern "C" fn() = compiler.get_named_function(inline_code!("test_readlock"))?;
        assert!(compiler.catch_unwind(readlock_test, ()).is_ok());
        Ok(())
    }

    /// Regression test for the const-eval "non-constant captured in `comptime` block" bug.
    ///
    /// A `comptime` block inside a loop calls a side-effecting `comptime` function — one that
    /// returns a fresh value on every execution (like a resource allocation in AcoDyn). Because
    /// the enclosing loop re-drives the const-eval worklist, the block is processed more than
    /// once per worklist run. Before the fix, the side-effecting call was re-executed on every
    /// pass, producing different bytes each time; the byte divergence latched the captured value
    /// to `Runtime`, and the comptime-capture validation then (incorrectly) reported it as
    /// non-constant.
    ///
    /// A `comptime` statement must execute at most once per worklist run: it may carry side
    /// effects (memory allocation), and re-executing it would both change the captured value and
    /// leak shadow resources that the runtime never deallocates. This test asserts that
    /// compilation succeeds and that the side-effecting call ran exactly once.
    #[test]
    fn test_const_eval_loop_capture() -> Result<(), anyhow::Error> {
        #[derive(Debug, Default)]
        struct AllocRuntime {
            allocations: usize,
        }

        let _ = setup_logger();
        let mut compiler = CraneliftJIT::<AllocRuntime>::default();
        compiler.init()?;
        compiler.backend.insert_runtime(0, "runtime", AllocRuntime::default())?;
        setup_print(&mut compiler)?;
        compiler.compiler.prepare_module(&vec!["std"].into())?;

        compiler.compiler.parse_and_insert_type_def(inline_code!("Resource"), inline_code!("<>"))?;
        compiler.compiler.insert_type_instance::<usize>(inline_code!("Resource"))?;
        let [new, intern, field, consume] = compiler.compiler.parse_impl(
            inline_code!("<>"),
            inline_code!("Resource"),
            [
                inline_code!("comptime fn new() -> Self"),
                inline_code!("comptime fn intern(self) -> Self"),
                inline_code!("comptime fn field(self) -> Self"),
                inline_code!("fn consume(self, i: usize) -> usize"),
            ],
            None,
        )?;

        jit_func!(for ("Resource") impl &mut compiler, fn(new),
            const fn new_resource<>() -> usize where; { 0 }
        );
        // side-effecting comptime call: returns a fresh id on every execution
        jit_func!(for ("Resource") impl &mut compiler, fn(intern), 0,
            const fn intern_resource<>(runtime: AllocRuntime, this: usize) -> usize where; {
                let runtime = unsafe { &*runtime }.as_ref().unwrap();
                let mut runtime = runtime.write().unwrap();
                let id = runtime.allocations;
                runtime.allocations += 1;
                id
            }
        );
        jit_func!(for ("Resource") impl &mut compiler, fn(field),
            const fn field_resource<>(this: usize) -> usize where; { this }
        );
        jit_func!(for ("Resource") impl &mut compiler, fn(consume),
            fn consume_resource<>(this: usize, i: usize) -> usize where; { i + this }
        );

        compiler.compile_module(vec!["test"].into(), inline_code!(r#"
use std::io::print;
use std::Resource;

let phi = Resource::new();

fn test() {
    let mut i = 0usize;
    loop {
        if i >= 4usize { break; }
        let r = comptime { phi.intern().field() };
        let _ = r.consume(i);
        i += 1;
    }
    print("done\n");
}
        "#))?;

        let prog: extern "C" fn() = compiler.get_named_function(inline_code!("test"))?;
        assert!(compiler.catch_unwind(prog, ()).is_ok());

        // the side-effecting comptime call must have executed exactly once, not once per
        // worklist pass of the enclosing loop
        let rt = compiler.backend.get_runtime(0.into())?.read().unwrap();
        assert_eq!(rt.allocations, 1);
        Ok(())
    }

    /// Regression test for the const-eval "Value $x is not resolvable at compile-time" error
    /// raised by `insert_comptime_call_parameters`.
    ///
    /// A call with `comptime` arguments inside a branch whose condition folds to a known value is
    /// never visited by the const-eval worklist, so its comptime argument values are absent from
    /// the constant table. Before the fix, `insert_comptime_call_parameters` still inspected that
    /// dead block and rejected the (perfectly valid) program. In real code this typically shows up
    /// in hybrid functions, where a branch is only dead for some instantiations.
    #[test]
    fn test_const_eval_dead_branch_comptime_call() -> Result<(), anyhow::Error> {
        let _ = setup_logger();
        let mut compiler = CraneliftJIT::<()>::default();
        compiler.init()?;
        setup_print(&mut compiler)?;
        compiler.compiler.prepare_module(&vec!["std"].into())?;
        compiler.compile_module(vec!["test"].into(), inline_code!(r#"
fn inner(comptime n: usize) -> usize {
    n
}

fn test() -> usize {
    if false {
        inner(3usize)
    } else {
        0usize
    }
}
        "#))?;

        let prog: extern "C" fn() -> usize = compiler.get_named_function(inline_code!("test"))?;
        assert_eq!(prog(), 0);
        Ok(())
    }

    /// Test that calling methods on data behind a reference works.
    #[test]
    fn test_method_on_reference() -> Result<(), anyhow::Error> {
        let _ = setup_logger();
        let mut compiler = CraneliftJIT::<()>::default();
        compiler.init()?;
        setup_print(&mut compiler)?;

        #[derive(MirLayout, Clone, Debug)]
        struct Data {
            buffer: f64,
        }

        compiler.compiler.prepare_module(&vec!["std"].into())?;
        compiler.compiler.define_type(inline_code!(r#"
type Data = struct {};
        "#), LayoutOptions {
            repr: EdlRepresentation::Rust,
            can_init: false,
        })?;
        compiler.compiler.insert_type_instance::<Data>(inline_code!("Data"))?;

        let [new, buffer, buffer_mut] = compiler.compiler.parse_impl(
            inline_code!("<>"),
            inline_code!("Data"),
            [
                inline_code!(r#"
                fn new() -> Self"#),
                inline_code!(r#"
                fn buffer(&self) -> &f64"#),
                inline_code!(r#"
                fn buffer_mut(&mut self) -> &mut f64"#),
            ],
            None,
        )?;

        jit_func!(for ("Data") impl (&mut compiler), fn(new),
            fn new_data<>() -> Data where; {
                Data { buffer: 0.0 }
            }
        );
        jit_func!(for ("Data") impl (&mut compiler), fn(buffer),
            fn get_buffer<>(data: *const Data) -> *const f64 where; {
                &(unsafe { &*data }).buffer as *const f64
            }
        );
        jit_func!(for ("Data") impl (&mut compiler), fn(buffer_mut),
            fn get_buffer_mut<>(data: *mut Data) -> *mut f64 where; {
                &mut (unsafe { &mut *data }).buffer as *mut f64
            }
        );

        let compile_result = compiler
            .compile_module(vec!["test"].into(), inline_code!(r#"
use std::io::print;
use std::Data;

#[test]
fn test_other() {
    print("starting test...\n");
    let mut data = Data::new();

    data.buffer_mut() = 42.0_f64;

    let buffer_value = data.buffer();
    print("buffer value: ");
    print(buffer_value);
    print("\n");

    print("x: ");
    let x = data.buffer().add(0.4_f64);
    print(x);
    print(", ");
    core::assert(x == 42.4);
    let x = f64::add(data.buffer(), 0.4_f64);
    print(x);
    print(", ");
    core::assert(x == 42.4);
    let x = data.buffer() + 0.4_f64;
    print(x);
    core::assert(x == 42.4);
    print("\n");
}
        "#))?;

        let report = compiler.test_module(&compile_result, &Regex::new(".*").unwrap(), None)?;
        report.print(&compiler.compiler.phase.types, &compiler.compiler.phase.vars);
        Ok(())
    }

    /// Test that calling methods on data behind a reference works.
    #[test]
    fn test_impl_on_alias() -> Result<(), anyhow::Error> {
        let _ = setup_logger();
        let mut compiler = CraneliftJIT::<()>::default();
        compiler.init()?;
        setup_print(&mut compiler)?;

        #[derive(MirLayout, Clone, Debug)]
        struct Data {
            buffer: f64,
        }

        compiler.compiler.prepare_module(&vec!["std"].into())?;
        compiler.compiler.define_type(inline_code!(r#"
type Data = struct {};
        "#), LayoutOptions {
            repr: EdlRepresentation::Rust,
            can_init: false,
        })?;
        compiler.compiler.insert_type_instance::<Data>(inline_code!("Data"))?;

        let [new, buffer, buffer_mut] = compiler.compiler.parse_impl(
            inline_code!("<>"),
            inline_code!("Data"),
            [
                inline_code!(r#"
                fn new() -> Self"#),
                inline_code!(r#"
                fn buffer(&self) -> &f64"#),
                inline_code!(r#"
                fn buffer_mut(&mut self) -> &mut f64"#),
            ],
            None,
        )?;

        jit_func!(for ("Data") impl (&mut compiler), fn(new),
            fn new_data<>() -> Data where; {
                Data { buffer: 0.0 }
            }
        );
        jit_func!(for ("Data") impl (&mut compiler), fn(buffer),
            fn get_buffer<>(data: *const Data) -> *const f64 where; {
                &(unsafe { &*data }).buffer as *const f64
            }
        );
        jit_func!(for ("Data") impl (&mut compiler), fn(buffer_mut),
            fn get_buffer_mut<>(data: *mut Data) -> *mut f64 where; {
                &mut (unsafe { &mut *data }).buffer as *mut f64
            }
        );

        let compile_result = compiler
            .compile_module(vec!["test"].into(), inline_code!(r#"
use std::io::print;

// register `P` as a reference to Data
type P = std::Data;

impl P {
    fn set(&mut self, value: f64) {
        self.buffer_mut() = value;
    }

    fn get(&self) -> f64 {
        let val = self.buffer();
        val
    }
}

#[test]
fn test_other() {
    print("starting test...\n");
    let mut data = P::new();

    data.set(42.0_f64);

    let buffer_value = data.get();
    print("buffer value: ");
    print(buffer_value);
    print("\n");

    print("x: ");
    let x = data.buffer().add(0.4_f64);
    print(x);
    print(", ");
    core::assert(x == 42.4);
    let x = f64::add(data.buffer(), 0.4_f64);
    print(x);
    print(", ");
    core::assert(x == 42.4);
    let x = data.buffer() + 0.4_f64;
    print(x);
    core::assert(x == 42.4);
    print("\n");
}
        "#))?;

        let report = compiler.test_module(&compile_result, &Regex::new(".*").unwrap(), None)?;
        report.print(&compiler.compiler.phase.types, &compiler.compiler.phase.vars);
        Ok(())
    }
}
