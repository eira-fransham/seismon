//! Types and traits related to host bindings for the QuakeC runtime.

use std::{
    any::Any,
    fmt,
    ops::{Deref, DerefMut},
    sync::Arc,
};

use anyhow::bail;
use arrayvec::ArrayVec;
use bump_scope::BumpScope;
use snafu::Snafu;

use crate::{
    Address, AsErasedContext, BuiltinDef, EntityRef, EntityTypeDef, ErasedEntityHandle,
    ExecutionCtx, FieldDef, FunctionRef, MAX_ARGS, QcDefs, QcMemory, QcParams, ReturnValue, Type,
    Value, VectorField, VmType, function_args, progs::VmValue,
};

type ErasedAddr = u16;

/// The global address type of the defs of context `C`.
pub type GlobalAddrOf<C> = <<C as Context>::Defs as QcDefs>::GlobalAddr;

/// The field address type of the defs of the context of entity handle `E`.
pub type FieldAddrOf<E> = <<<E as EntityHandle>::Context as Context>::Defs as QcDefs>::FieldAddr;

/// An error when getting/setting an address
#[derive(Snafu, Debug, Copy, Clone, PartialEq, Eq)]
pub enum AddrError<E> {
    /// The address does not exist
    OutOfRange,
    /// Another error occurred
    Other {
        /// The underlying error.
        error: E,
    },
}

impl<E> From<E> for AddrError<E> {
    fn from(value: E) -> Self {
        Self::Other { error: value }
    }
}

impl<E> AddrError<E>
where
    E: fmt::Display,
{
    pub(crate) fn into_anyhow(self) -> AddrError<anyhow::Error> {
        {
            match self {
                Self::OutOfRange => AddrError::OutOfRange,
                Self::Other { error: e } => AddrError::Other {
                    error: anyhow::format_err!("{e}"),
                },
            }
        }
    }
}

/// User-provided global context. This is passed in to all functions and entity getters/setters.
pub trait Context {
    /// The type of entity handles.
    // TODO: It might be better to somehow handle this in a way that doesn't require wrapping it in an `Arc`,
    //       as usually entity handles will just be a simple number.
    type Entity: ?Sized + EntityHandle<Context = Self>;
    /// The type of host-provided builtin functions.
    type Function: ?Sized + Function<Context = Self>;
    /// The error that is returned by [`Context::builtin`].
    type Error: std::error::Error;
    /// The globals, fields and builtins that the host knows about (see [`QcDefs`]).
    type Defs: QcDefs;

    /// Given a function definition, get the builtin that it corresponds to (if one exists).
    fn builtin(&self, def: &BuiltinDef) -> Result<Arc<Self::Function>, Self::Error>;

    /// Get a global with the given definition
    fn global(&self, def: GlobalAddrOf<Self>) -> Result<Value, AddrError<Self::Error>>;

    /// Implement the `OP_STATE` opcode.
    ///
    /// This expected behavior is as follows:
    ///
    /// - Set `self.nextthink` to `time + delta_time`, where `delta_time` is the time between
    ///   frames.
    /// - Set `self.frame` to the first argument.
    /// - Set `self.think` to the second argument (a [`Value::Function`]).
    ///
    /// By default, this returns an error.
    fn state(&mut self, _frame: f32, _think_fn: Value) -> anyhow::Result<()> {
        anyhow::bail!("`OP_STATE` not available in this environment")
    }

    /// Set a global with the given definition
    fn set_global(
        &mut self,
        def: GlobalAddrOf<Self>,
        value: Value,
    ) -> Result<(), AddrError<Self::Error>>;
}

/// A type-erased context that can be used for dynamic dispatch.
pub trait ErasedContext: Any {
    /// Dynamic version of [`Context::builtin`].
    fn dyn_builtin(&self, def: &BuiltinDef) -> anyhow::Result<Arc<dyn ErasedFunction>>;

    /// Dynamic version of [`Context::state`].
    fn dyn_state(&mut self, _frame: f32, _think_fn: Value) -> anyhow::Result<()> {
        anyhow::bail!("`OP_STATE` not available in this environment")
    }

    /// Dynamic version of `<Context::Entity as EntityHandle>::get`.
    ///
    /// `entity_def` is used to look up fields that aren't known to the host's field address type
    /// (i.e. those defined by the `progs.dat` rather than `progdefs.h`).
    fn dyn_entity_get(
        &self,
        erased_ent: EntityRef,
        field: ErasedAddr,
        ty: Type,
        entity_def: &EntityTypeDef,
    ) -> anyhow::Result<Value, AddrError<anyhow::Error>>;

    /// Dynamic version of `<Context::Entity as EntityHandle>::set`. See
    /// [`ErasedContext::dyn_entity_get`].
    fn dyn_entity_set(
        &mut self,
        erased_ent: EntityRef,
        field: ErasedAddr,
        value: Value,
        entity_def: &EntityTypeDef,
    ) -> anyhow::Result<(), AddrError<anyhow::Error>>;

    /// Dynamic version of [`Context::global`]
    fn dyn_global(&self, def: ErasedAddr, ty: Type) -> Result<Value, AddrError<anyhow::Error>>;

    /// Dynamic version of [`Context::set_global`]
    fn dyn_set_global(
        &mut self,
        def: ErasedAddr,
        value: Value,
    ) -> Result<(), AddrError<anyhow::Error>>;

    /// The type of the host global at `def`, if there is one. This is the global that an untyped
    /// value would be stored to by [`ErasedContext::dyn_set_global`].
    fn dyn_global_type(&self, def: ErasedAddr) -> Option<Type>;
}

impl fmt::Debug for &'_ mut dyn ErasedContext {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        <&dyn ErasedContext>::fmt(&&**self, f)
    }
}

impl fmt::Debug for &'_ dyn ErasedContext {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "..")
    }
}

/// Finds the dynamic field (see [`EntityHandle::get_dynamic`]) to use for an access of type `ty`
/// at `offset`, i.e. a field defined by the `progs.dat` rather than the host's defs.
///
/// Returns the field and, for an access to a single component of a vector field, the component.
pub fn dynamic_field(
    entity_def: &EntityTypeDef,
    offset: ErasedAddr,
    ty: Type,
) -> Option<(&FieldDef, Option<VectorField>)> {
    let scalar = entity_def.get(offset)?;
    match (ty, scalar.def.type_) {
        // A whole vector.
        (Type::Vector, VmType::Vector) if scalar.field == VectorField::XOrScalar => {
            Some((&scalar.def, None))
        }
        (Type::Vector, _) => None,
        // A component of a vector.
        (_, VmType::Vector) => Some((&scalar.def, Some(scalar.field))),
        // A scalar.
        _ => Some((&scalar.def, None)),
    }
}

/// The type of the value at a dynamic field returned by [`dynamic_field`].
pub fn dynamic_field_type(def: &FieldDef, component: Option<VectorField>) -> Type {
    match component {
        Some(_) => Type::Float,
        None => Type::try_from(def.type_).unwrap_or_default(),
    }
}

impl<T> ErasedContext for T
where
    T: Any + Context,
    T::Function: Sized + ErasedFunction,
{
    fn dyn_builtin(&self, def: &BuiltinDef) -> anyhow::Result<Arc<dyn ErasedFunction>> {
        Ok(self.builtin(def).map_err(|e| anyhow::format_err!("{e}"))? as Arc<dyn ErasedFunction>)
    }

    fn dyn_state(&mut self, frame: f32, think_fn: Value) -> anyhow::Result<()> {
        self.state(frame, think_fn)
    }

    fn dyn_entity_get(
        &self,
        erased_ent: EntityRef,
        field: ErasedAddr,
        ty: Type,
        entity_def: &EntityTypeDef,
    ) -> anyhow::Result<Value, AddrError<anyhow::Error>> {
        let result =
            <T::Entity as EntityHandle>::from_erased(erased_ent, |ent| {
                match <FieldAddrOf<T::Entity> as Address>::from_u16_typed(field, ty) {
                    Some(field_addr) => ent.get(self, field_addr),
                    None => match dynamic_field(entity_def, field, ty) {
                        Some((def, component)) => ent.get_dynamic(self, def, component),
                        None => Err(AddrError::OutOfRange),
                    },
                }
            })
            .map_err(|e| anyhow::format_err!("{e}"))?;

        result.map_err(|e| match e {
            AddrError::OutOfRange => AddrError::OutOfRange,
            AddrError::Other { error } => AddrError::Other {
                error: anyhow::format_err!("{error}"),
            },
        })
    }

    fn dyn_entity_set(
        &mut self,
        erased_ent: EntityRef,
        field: ErasedAddr,
        value: Value,
        entity_def: &EntityTypeDef,
    ) -> Result<(), AddrError<anyhow::Error>> {
        // `void` is the zero value of whatever it is stored into.
        let lookup_ty = match value.type_() {
            Type::Void => Type::AnyScalar,
            ty => ty,
        };

        let result =
            <T::Entity as EntityHandle>::from_erased(erased_ent, |ent| {
                match <FieldAddrOf<T::Entity> as Address>::from_u16_typed(field, lookup_ty) {
                    Some(field_addr) => {
                        let value = value.or_zero(field_addr.type_());
                        ent.set(self, field_addr, value)
                    }
                    None => match dynamic_field(entity_def, field, lookup_ty) {
                        Some((def, component)) => {
                            let value = value.or_zero(dynamic_field_type(def, component));
                            ent.set_dynamic(self, def, component, value)
                        }
                        None => Err(AddrError::OutOfRange),
                    },
                }
            })
            .map_err(|e| anyhow::format_err!("{e}"))?;

        result.map_err(|e| match e {
            AddrError::OutOfRange => AddrError::OutOfRange,
            AddrError::Other { error } => AddrError::Other {
                error: anyhow::format_err!("{error}"),
            },
        })
    }

    fn dyn_global(&self, def: ErasedAddr, ty: Type) -> Result<Value, AddrError<anyhow::Error>> {
        self.global(GlobalAddrOf::<T>::from_u16_typed(def, ty).ok_or(AddrError::OutOfRange)?)
            .map_err(AddrError::into_anyhow)
    }

    fn dyn_set_global(
        &mut self,
        def: ErasedAddr,
        value: Value,
    ) -> Result<(), AddrError<anyhow::Error>> {
        let lookup_ty = match value.type_() {
            Type::Void => Type::AnyScalar,
            ty => ty,
        };
        let addr =
            GlobalAddrOf::<T>::from_u16_typed(def, lookup_ty).ok_or(AddrError::OutOfRange)?;
        let value = value.or_zero(addr.type_());

        self.set_global(addr, value).map_err(AddrError::into_anyhow)
    }

    fn dyn_global_type(&self, def: ErasedAddr) -> Option<Type> {
        GlobalAddrOf::<T>::from_u16_typed(def, Type::AnyScalar).map(|addr| addr.type_())
    }
}

/// The type of values that can be used in the QuakeC runtime.
///
/// > *TODO*: Implement proper userdata support.
pub trait QcType: fmt::Debug {
    /// The QuakeC type of this value.
    fn type_(&self) -> Type;
    /// Whether this value should be considered null.
    fn is_null(&self) -> bool;
}

/// A dynamic form of [`PartialEq`] that can be used in type-erased contexts.
pub trait DynEq: Any {
    /// Dynamic version of [`PartialEq::eq`].
    fn dyn_eq(&self, other: &dyn Any) -> bool;
    /// Dynamic version of [`PartialEq::ne`].
    fn dyn_ne(&self, other: &dyn Any) -> bool {
        !self.dyn_eq(other)
    }
}

impl<T> DynEq for T
where
    T: PartialEq + Any,
{
    fn dyn_eq(&self, other: &dyn Any) -> bool {
        other.downcast_ref().is_some_and(|other| self == other)
    }

    fn dyn_ne(&self, other: &dyn Any) -> bool {
        other.downcast_ref().is_some_and(|other| self != other)
    }
}

/// A handle to a host entity. This should _not_ be the type that stores the actual entity
/// data. All values in `qcvm` are immutable, the only mutable state is the context. This
/// should be implemented for a handle to an entity, with the entity data itself being stored
/// in the context.
pub trait EntityHandle: QcType {
    /// The global context that holds the entity data.
    type Context: ?Sized + Context<Entity = Self>;
    /// The error returned from this
    type Error: std::error::Error;
    /// Convert from an opaque handle to a reference to this type (must be a reference in order to allow unsized handles)
    fn from_erased<F, O>(erased: EntityRef, callback: F) -> Result<O, Self::Error>
    where
        F: FnOnce(&Self) -> O,
    {
        Self::from_erased_mut(erased, |this| callback(&*this))
    }

    /// Convert from an opaque handle to a mutable reference to this type (must be a reference in order to allow unsized handles)
    fn from_erased_mut<F, O>(erased: EntityRef, callback: F) -> Result<O, Self::Error>
    where
        F: FnOnce(&mut Self) -> O;

    /// Convert this type to an opaque handle
    fn to_erased(&self) -> EntityRef;

    /// Get a field given this handle and reference to the context.
    fn get(
        &self,
        context: &Self::Context,
        field: FieldAddrOf<Self>,
    ) -> Result<Value, AddrError<Self::Error>>;

    /// Set a field given this handle and a mutable reference to the context.
    fn set(
        &self,
        context: &mut Self::Context,
        field: FieldAddrOf<Self>,
        value: Value,
    ) -> Result<(), AddrError<Self::Error>>;

    /// Get a field that isn't one of the context's [`QcDefs::FieldAddr`], i.e. one defined by the
    /// `progs.dat` itself. `component` is `Some` to get a single component of a vector field.
    ///
    /// By default, this returns [`AddrError::OutOfRange`].
    fn get_dynamic(
        &self,
        _context: &Self::Context,
        _def: &FieldDef,
        _component: Option<VectorField>,
    ) -> Result<Value, AddrError<Self::Error>> {
        Err(AddrError::OutOfRange)
    }

    /// Set a field that isn't one of the context's [`QcDefs::FieldAddr`], see [`EntityHandle::get_dynamic`].
    ///
    /// By default, this returns [`AddrError::OutOfRange`].
    fn set_dynamic(
        &self,
        _context: &mut Self::Context,
        _def: &FieldDef,
        _component: Option<VectorField>,
        _value: Value,
    ) -> Result<(), AddrError<Self::Error>> {
        Err(AddrError::OutOfRange)
    }
}

/// A function callable from QuakeC code. This may call further internal functions, and is
/// passed a configurable context type.
pub trait Function: QcType {
    /// The user-provided context.
    type Context: ?Sized + Context<Function = Self>;
    /// The error returned by the methods in this trait.
    type Error: std::error::Error;

    /// Get the signature of the function. Note that only this number of arguments will
    /// be passed to the function.
    ///
    /// > TODO: It may be useful to annotate the return type, too.
    fn signature(&self) -> Result<ArrayVec<Type, MAX_ARGS>, Self::Error>;

    /// Call the function.
    fn call(&self, context: FnCall<'_, Self::Context>) -> Result<Value, Self::Error>;
}

/// The function call context, containing both the user context and the current VM context
/// (which can be used to call into QuakeC functions).
pub struct FnCall<'a, T: ?Sized = dyn ErasedContext> {
    pub(crate) execution: ExecutionCtx<'a, T, BumpScope<'a>, crate::RawArgs>,
}

impl<T: ?Sized> Deref for FnCall<'_, T> {
    type Target = T;

    fn deref(&self) -> &Self::Target {
        &*self.execution.context
    }
}

impl<T: ?Sized> DerefMut for FnCall<'_, T> {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut *self.execution.context
    }
}

impl<T: ?Sized> FnCall<'_, T> {
    /// Explicitly get a mutable reference to the user-provided context. This
    /// is also available via the `Deref`/`DerefMut` implementation
    pub fn context_mut(&mut self) -> &mut T {
        self.execution.context
    }

    /// The number of arguments that the builtin was called with (Quake's `pr_argc`). Arguments
    /// past this are `void`.
    pub fn num_args(&self) -> usize {
        self.execution.memory.local.0.len()
    }

    /// Argument `index` read as a vector, if it was passed and its scalars are floats. This is for
    /// untyped arguments (e.g. of variadic builtins like `sprintf`), which are otherwise read as
    /// a single scalar.
    pub fn vector_arg(&self, index: usize) -> Option<glam::Vec3> {
        let [x, y, z] = self.execution.memory.local.0.get(index)?.clone();
        Some(glam::Vec3::new(
            x.try_into().ok()?,
            y.try_into().ok()?,
            z.try_into().ok()?,
        ))
    }
}

impl<T> FnCall<'_, T>
where
    T: ?Sized + AsErasedContext,
{
    /// Get an iterator of the arguments to this function. For now, the signature
    /// must be explicitly provided.
    ///
    /// > TODO: The signature should not need to be passed here.
    pub fn arguments(&self, args: &[Type]) -> impl Iterator<Item = anyhow::Result<Value>> {
        function_args().zip(args).map(|(i, ty)| match ty {
            Type::Vector => {
                let [x, y, z] = self.execution.memory.get_vector(i.addr as _)?;
                let vec = [x.try_into()?, y.try_into()?, z.try_into()?];
                self.execution.to_value(VmValue::Vector(vec))
            }
            _ => {
                let value = self.execution.memory.get(i.addr as _)?.into();
                self.execution.to_value(value)
            }
        })
    }
}

impl<'a> FnCall<'a, dyn ErasedContext> {
    fn downcast<T>(self) -> Option<FnCall<'a, T>>
    where
        T: Any,
    {
        Some(FnCall {
            execution: self.execution.downcast()?,
        })
    }
}

impl<'a, T> FnCall<'a, T>
where
    T: ErasedContext,
{
    /// Call a QuakeC function by index or name.
    pub fn call<A, F>(&mut self, function_ref: F, args: A) -> anyhow::Result<ReturnValue<'a>>
    where
        F: Into<FunctionRef>,
        A: QcParams,
    {
        let function_def = self
            .execution
            .functions
            .get(function_ref)?
            .clone()
            .try_into_qc()
            .map_err(|def| {
                anyhow::format_err!("Function {:?} is not a QuakeC function", def.name)
            })?;

        let strings = self.execution.string_table;
        let scalars = self
            .execution
            .with_args(function_def.name.clone(), args, |mut exec| {
                exec.execute_def(&function_def)
            })?;

        Ok(ReturnValue::new(scalars, strings))
    }
}

/// Type-erased version of [`Function`], for dynamic dispatch.
pub trait ErasedFunction: QcType + Send + Sync + DynEq {
    /// Dynamic version of [`Function::signature`].
    fn dyn_signature(&self) -> anyhow::Result<ArrayVec<Type, MAX_ARGS>>;

    /// Dynamic version of [`Function::call`].
    fn dyn_call<'a, 'b>(&'a self, context: FnCall<'b>) -> anyhow::Result<Value>;
}

impl PartialEq for dyn ErasedFunction {
    fn eq(&self, other: &Self) -> bool {
        self.dyn_eq(other)
    }
}

impl QcType for ErasedEntityHandle {
    fn type_(&self) -> Type {
        Type::Entity
    }

    fn is_null(&self) -> bool {
        false
    }
}

impl<T> ErasedFunction for T
where
    T: Function + PartialEq + Any + Send + Sync,
    T::Context: Sized,
{
    fn dyn_signature(&self) -> anyhow::Result<ArrayVec<Type, MAX_ARGS>> {
        self.signature().map_err(|e| anyhow::format_err!("{e}"))
    }

    fn dyn_call(&self, context: FnCall) -> anyhow::Result<Value> {
        let type_name = std::any::type_name_of_val(context.execution.context);
        match context.downcast() {
            Some(context) => Ok(self.call(context).map_err(|e| anyhow::format_err!("{e}"))?),
            None => bail!(
                "Type mismatch for builtin context: expected {}, found {}",
                std::any::type_name::<T::Context>(),
                type_name
            ),
        }
    }
}
