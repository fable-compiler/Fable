// import at root level
mod FuncType;
mod Lazy;
#[cfg(feature = "lrc_ptr")]
mod LrcPtr;
mod Mutable;

#[cfg(feature = "no_std")]
pub mod print_no_std;

pub mod Native_ {

    extern crate alloc;

    #[cfg(not(feature = "no_std"))]
    pub use std::{eprint, eprintln, print, println};

    #[cfg(feature = "no_std")]
    pub use super::print_no_std::{eprint, eprintln, print, println};

    // re-export at module level
    // pub use alloc::borrow::Cow;
    pub use alloc::boxed::Box;
    pub use alloc::rc::Rc;
    pub use alloc::string::{String, ToString};
    pub use alloc::sync::Arc;
    pub use alloc::vec::Vec;
    pub use alloc::{format, vec};

    pub use core::any::Any;

    pub use super::FuncType::*;
    pub use super::Lazy::*;
    pub use super::Mutable::*;

    #[cfg(not(feature = "static_do_bindings"))]
    #[macro_export]
    macro_rules! on_startup {
        ($($tokens:tt)*) => {}; // does nothing
    }

    #[cfg(not(feature = "static_do_bindings"))]
    pub use crate::on_startup;
    #[cfg(feature = "static_do_bindings")]
    pub use startup::on_startup;

    #[cfg(not(feature = "atomic"))]
    pub type Lrc<T> = Rc<T>;
    #[cfg(feature = "atomic")]
    pub type Lrc<T> = Arc<T>;

    #[cfg(not(feature = "lrc_ptr"))]
    pub type LrcPtr<T> = Lrc<T>;
    #[cfg(feature = "lrc_ptr")]
    pub use super::LrcPtr::*;

    #[inline]
    #[cfg(feature = "lrc_ptr")]
    pub fn fromFluent<T>(value: Lrc<T>) -> LrcPtr<T> {
        LrcPtr::from(value)
    }

    #[inline]
    #[cfg(not(feature = "lrc_ptr"))]
    pub fn fromFluent<T>(value: Lrc<T>) -> LrcPtr<T> {
        value
    }

    use crate::System::Collections::Generic::EqualityComparer_1;
    use crate::System::Collections::Generic::IComparer_1;
    use crate::System::Collections::Generic::IEnumerable_1;
    use crate::System::Collections::Generic::IEnumerator_1;
    use crate::System::Collections::Generic::IEqualityComparer_1;

    // TODO: use these types in generated code
    pub type Seq<T> = LrcPtr<dyn IEnumerable_1<T>>;
    pub type RefCell<T> = LrcPtr<MutCell<T>>;
    pub type Nullable<T> = Option<T>;

    // pub trait AsAny: Any {
    //     fn as_any(&self) -> &dyn Any;
    // }

    // impl<T: Any> AsAny for T {
    //     #[inline(always)]
    //     fn as_any(&self) -> &dyn Any {
    //         self
    //     }
    // }

    // pub trait Downcast: AsAny {
    //     #[inline]
    //     fn is<T: AsAny>(&self) -> bool {
    //         self.as_any().is::<T>()
    //     }

    //     #[inline]
    //     fn downcast_ref<T: AsAny>(&self) -> Option<&T> {
    //         self.as_any().downcast_ref::<T>()
    //     }
    // }

    // impl<T: ?Sized + AsAny> Downcast for T {}

    static NULL: OnceInit<Lrc<dyn Any>> = OnceInit::new();

    pub trait NullableRef {
        fn null() -> Self;
        fn is_null(&self) -> bool;
    }

    #[cfg(not(feature = "lrc_ptr"))]
    impl<T> NullableRef for Lrc<T> {
        #[inline]
        fn null() -> Self {
            null_ptr::<T>()
        }

        #[inline]
        fn is_null(&self) -> bool {
            is_null_ptr(self)
        }
    }

    #[cfg(not(feature = "lrc_ptr"))]
    impl NullableRef for Lrc<dyn Any> {
        #[inline]
        fn null() -> Self {
            NULL.get_or_init(|| Lrc::new(())).clone()
        }

        #[inline]
        fn is_null(&self) -> bool {
            Lrc::ptr_eq(self, &Self::null())
        }
    }

    impl<T> NullableRef for Option<T> {
        #[inline]
        fn null() -> Self {
            None::<T>
        }

        #[inline]
        fn is_null(&self) -> bool {
            self.is_none()
        }
    }

    use core::cmp::Ordering;
    use core::fmt::{Debug, Display, Formatter, Result};
    use core::hash::{BuildHasher, BuildHasherDefault, Hash, Hasher};

    #[cfg(feature = "no_std")]
    type DefaultHashBuilder = hashbrown::DefaultHashBuilder;
    #[cfg(not(feature = "no_std"))]
    type DefaultHashBuilder = BuildHasherDefault<std::collections::hash_map::DefaultHasher>;

    // default object trait
    // pub trait IObject: Clone + Debug + 'static {}

    // -----------------------------------------------------------
    // Hashable
    // -----------------------------------------------------------

    pub use crate::hashable;
    pub use hashable::Hashable;

    pub trait Hashable {
        fn getHashCode(&self) -> i32;
    }

    impl Hashable for () {
        #[inline]
        fn getHashCode(&self) -> i32 {
            0 // hash code for unit type is always 0
        }
    }

    impl Hashable for f64 {
        #[inline]
        fn getHashCode(&self) -> i32 {
            if *self == 0.0 {
                return 0; // treat +0.0 and -0.0 as equal
            }
            let x = self.to_bits();
            ((x >> 32) ^ x) as i32
        }
    }

    impl Hashable for f32 {
        #[inline]
        fn getHashCode(&self) -> i32 {
            if *self == 0.0 {
                return 0; // treat +0.0 and -0.0 as equal
            }
            let x = self.to_bits();
            x as i32
        }
    }

    impl<T: Hashable + ?Sized> Hashable for Lrc<T> {
        #[inline]
        fn getHashCode(&self) -> i32 {
            self.as_ref().getHashCode()
        }
    }

    impl<T: Hashable> Hashable for Option<T> {
        #[inline]
        fn getHashCode(&self) -> i32 {
            if let Some(value) = self {
                value.getHashCode()
            } else {
                0
            }
        }
    }

    impl<T: Hashable, E: Hashable> Hashable for core::result::Result<T, E> {
        #[inline]
        fn getHashCode(&self) -> i32 {
            hash_to_i32(|hasher| match self {
                Ok(value) => {
                    0_usize.hash(hasher);
                    value.getHashCode().hash(hasher);
                }
                Err(error) => {
                    1_usize.hash(hasher);
                    error.getHashCode().hash(hasher);
                }
            })
        }
    }

    impl<T: Hashable> Hashable for MutCell<T> {
        #[inline]
        fn getHashCode(&self) -> i32 {
            self.get().getHashCode()
        }
    }

    impl<T: Hashable> Hashable for Vec<T> {
        #[inline]
        fn getHashCode(&self) -> i32 {
            hash_to_i32(|hasher| {
                self.len().hash(hasher);
                for value in self.iter() {
                    value.getHashCode().hash(hasher);
                }
            })
        }
    }

    macro_rules! hashable_tuple {
        ($($ty:ident),+ $(,)?) => {
            impl<$($ty: Hashable),+> Hashable for ($($ty,)+) {
                #[inline]
                fn getHashCode(&self) -> i32 {
                    #[allow(non_snake_case)]
                    let ($($ty,)+) = self;
                    appendHashCodes([$($ty.getHashCode(),)+])
                }
            }
        };
    }

    hashable_tuple!(T1, T2);
    hashable_tuple!(T1, T2, T3);
    hashable_tuple!(T1, T2, T3, T4);
    hashable_tuple!(T1, T2, T3, T4, T5);
    hashable_tuple!(T1, T2, T3, T4, T5, T6);
    hashable_tuple!(T1, T2, T3, T4, T5, T6, T7);
    hashable_tuple!(T1, T2, T3, T4, T5, T6, T7, T8);

    #[macro_export]
    macro_rules! hashable {
        ($ident:ident) => {
            impl Hashable for $ident {
                #[inline]
                fn getHashCode(&self) -> i32 {
                    hash_code(self)
                }
            }
        };
    }

    hashable!(bool);
    hashable!(char);
    hashable!(i8);
    hashable!(u8);
    hashable!(i16);
    hashable!(u16);
    hashable!(i32);
    hashable!(u32);
    hashable!(i64);
    hashable!(u64);
    hashable!(isize);
    hashable!(usize);
    hashable!(i128);
    hashable!(u128);

    // -----------------------------------------------------------
    // Helpers
    // -----------------------------------------------------------

    pub fn ignore<T>(arg: &T) -> () {}

    #[inline]
    pub fn null<T: NullableRef>() -> T {
        T::null()
    }

    #[inline]
    pub fn is_null<T: NullableRef>(o: &T) -> bool {
        o.is_null()
    }

    pub fn null_ptr<T>() -> Lrc<T> {
        let null_rc = NULL.get_or_init(|| Lrc::new(()));
        unsafe { Lrc::from_raw(Lrc::into_raw(null_rc.clone()) as *const T) }
    }

    pub fn is_null_ptr<T>(o: &Lrc<T>) -> bool {
        let null_T: Lrc<T> = null_ptr::<T>();
        Lrc::ptr_eq(o, &null_T)
    }

    pub fn getZero<T>() -> T {
        unsafe { core::mem::zeroed() } // will panic on Rc/Arc/Box
    }

    // A valid null value of type `LrcPtr<dyn Any>`, used for `obj` match bindings
    // and event sender arguments.
    pub fn getZeroObj() -> LrcPtr<dyn Any> {
        null::<LrcPtr<dyn Any>>()
    }

    pub fn defaultOf<T: Default>() -> T {
        Default::default()
    }

    pub fn divideByInt<T: DivideByInt>(x: T, y: i32) -> T {
        x.divide_by_int(y)
    }

    pub fn min<T: PartialOrd>(x: T, y: T) -> T {
        if x < y { x } else { y }
    }

    pub fn max<T: PartialOrd>(x: T, y: T) -> T {
        if y > x { y } else { x }
    }

    pub fn equals<T: PartialEq>(x: T, y: T) -> bool {
        x.eq(&y)
    }

    pub fn referenceEquals<T: ?Sized>(left: &T, right: &T) -> bool {
        core::ptr::eq(left, right)
    }

    #[inline]
    fn hash_to_i32<F>(hash: F) -> i32
    where
        F: FnOnce(&mut <DefaultHashBuilder as BuildHasher>::Hasher),
    {
        static BUILDER: OnceInit<DefaultHashBuilder> = OnceInit::new();
        let default_builder = BUILDER.get_or_init(move || DefaultHashBuilder::default());
        let mut hasher = default_builder.build_hasher();
        hash(&mut hasher);
        let h = hasher.finish();
        ((h >> 32) ^ h) as i32
    }

    #[inline]
    pub fn hash_code<T: Hash>(x: &T) -> i32 {
        hash_to_i32(|hasher| x.hash(hasher))
    }

    #[inline]
    pub fn getHashCode<T: Hashable>(x: &T) -> i32 {
        x.getHashCode()
    }

    #[inline]
    pub fn combineHashCodes(x: i32, y: i32) -> i32 {
        x.wrapping_shl(1).wrapping_add(y).wrapping_add(631)
    }

    pub fn appendHashCodes<I>(hash_codes: I) -> i32
    where
        I: IntoIterator<Item = i32>,
    {
        hash_to_i32(|hasher| {
            for code in hash_codes {
                code.hash(hasher);
            }
        })
    }

    pub fn referenceHash<T: ?Sized>(p: &T) -> i32 {
        hash_code(&(p as *const T))
    }

    pub fn compare<T: PartialOrd>(x: T, y: T) -> i32 {
        match x.partial_cmp(&y) {
            Some(Ordering::Less) => -1,
            Some(Ordering::Greater) => 1,
            Some(Ordering::Equal) => 0,
            None if y == y => -1, // y is not NaN
            None if x == x => 1,  // x is not NaN
            None => 0,
        }
    }

    pub fn partial_compare<T: PartialOrd>(x: &T, y: &T) -> Ordering {
        match x.partial_cmp(y) {
            Some(ordering) => ordering,
            None if y == y => Ordering::Less,    // y is not NaN
            None if x == x => Ordering::Greater, // x is not NaN
            None => Ordering::Equal,
        }
    }

    pub fn make_compare<T: Clone + 'static>(
        comparer: Func2<T, T, i32>,
    ) -> impl Fn(&T, &T) -> Ordering {
        move |x, y| match comparer(x.clone(), y.clone()) {
            i if i < 0 => Ordering::Less,
            i if i > 0 => Ordering::Greater,
            _ => Ordering::Equal,
        }
    }

    pub fn make_compare_from<T: Clone + 'static>(
        comparer: LrcPtr<dyn IComparer_1<T>>,
    ) -> impl Fn(&T, &T) -> Ordering {
        move |x, y| match comparer.Compare(x.clone(), y.clone()) {
            i if i < 0 => Ordering::Less,
            i if i > 0 => Ordering::Greater,
            _ => Ordering::Equal,
        }
    }

    pub fn default_eq_comparer<T>() -> LrcPtr<dyn IEqualityComparer_1<T>>
    where
        T: Clone + Hashable + PartialEq + 'static,
    {
        interface_cast!(
            EqualityComparer_1::<T>::get_Default(),
            Lrc<dyn IEqualityComparer_1<T>>
        )
    }

    #[cfg(feature = "no_std")]
    pub fn get_args(argc: isize, argv: *const *const u8) -> impl Iterator<Item = &'static str> {
        (0..argc as usize).map(move |i| unsafe {
            let curr_argv = argv.add(i).read_volatile();
            let c_str = core::ffi::CStr::from_ptr(curr_argv as *const _);
            c_str.to_str().unwrap()
        })
    }

    // -----------------------------------------------------------
    // IEqualityComparer key wrapper
    // -----------------------------------------------------------

    #[derive(Clone)]
    pub struct HashKey<T: Clone> {
        pub key: T,
        pub comparer: LrcPtr<dyn IEqualityComparer_1<T>>,
    }

    impl<T: Clone> HashKey<T> {
        pub fn new(key: T, comparer: LrcPtr<dyn IEqualityComparer_1<T>>) -> HashKey<T> {
            HashKey { key, comparer }
        }
    }

    impl<T: Clone + Debug> Debug for HashKey<T> {
        fn fmt(&self, f: &mut Formatter<'_>) -> Result {
            f.debug_tuple("ComparerKey").field(&self.key).finish()
        }
    }

    impl<T: Clone + Debug> Display for HashKey<T> {
        fn fmt(&self, f: &mut Formatter<'_>) -> Result {
            self.key.fmt(f)
        }
    }

    impl<T: Clone + 'static> Hash for HashKey<T> {
        #[inline]
        fn hash<H: Hasher>(&self, state: &mut H) {
            self.comparer.GetHashCode(self.key.clone()).hash(state)
        }
    }

    impl<T: Clone + 'static> PartialEq for HashKey<T> {
        #[inline]
        fn eq(&self, other: &Self) -> bool {
            self.comparer.Equals(self.key.clone(), other.key.clone())
        }
    }

    impl<T: Clone + 'static> Eq for HashKey<T> {}

    // -----------------------------------------------------------
    // Type testing
    // -----------------------------------------------------------

    // Returns an owned value rather than a reference: `match o with :? string as s`
    // binds `s` as the tested type, and codegen emits `if let Some(s) = try_downcast(..)`,
    // so a borrow here made `s` a `&U` wherever a `U` was expected.
    pub fn try_downcast<T: 'static, U: 'static + Clone>(value: &T) -> Option<U> {
        if let Some(o) = (value as &dyn Any).downcast_ref::<LrcPtr<dyn Any>>() {
            o.downcast_ref::<U>().cloned()
        } else {
            (value as &dyn Any).downcast_ref::<U>().cloned()
        }
    }

    pub fn type_test<T: 'static, U: 'static>(value: &T) -> bool {
        if let Some(o) = (value as &dyn Any).downcast_ref::<LrcPtr<dyn Any>>() {
            o.is::<U>()
        } else {
            (value as &dyn Any).is::<U>()
        }
    }

    // -----------------------------------------------------------
    // Unit arg curried applications
    // -----------------------------------------------------------

    pub trait ApplyUnit<R> {
        fn apply_unit(self) -> R;
    }

    pub trait EraseUnitArg<R> {
        fn erase_unit_arg(self) -> Func0<R>;
    }

    impl<R: 'static> ApplyUnit<R> for Func0<R> {
        #[inline]
        fn apply_unit(self) -> R {
            self()
        }
    }

    impl<R: 'static> ApplyUnit<R> for Func1<(), R> {
        #[inline]
        fn apply_unit(self) -> R {
            self(())
        }
    }

    impl<R: 'static> EraseUnitArg<R> for Func0<R> {
        #[inline]
        fn erase_unit_arg(self) -> Func0<R> {
            self
        }
    }

    impl<R: 'static> EraseUnitArg<R> for Func1<(), R> {
        #[inline]
        fn erase_unit_arg(self) -> Func0<R> {
            Func0::new(move || self(()))
        }
    }

    #[inline]
    pub fn applyUnit<R, F: ApplyUnit<R>>(f: F) -> R {
        f.apply_unit()
    }

    #[inline]
    pub fn eraseUnitArg<R, F: EraseUnitArg<R>>(f: F) -> Func0<R> {
        f.erase_unit_arg()
    }

    // -----------------------------------------------------------
    // Fixed-point combinators
    // -----------------------------------------------------------

    macro_rules! func {
        ($f:ident $(, $i:ident)*) => {
            pub fn $f<$($i,)*R>(f: &dyn Fn(&dyn Fn($($i,)*) -> R, $($i,)*) -> R, $($i:$i,)*) -> R {
                f(&|$($i:$i,)*| $f(f, $($i,)*), $($i,)*)
            }
        };
    }

    func!(fix0);
    func!(fix1, T1);
    func!(fix2, T1, T2);
    func!(fix3, T1, T2, T3);
    func!(fix4, T1, T2, T3, T4);
    func!(fix5, T1, T2, T3, T4, T5);
    func!(fix6, T1, T2, T3, T4, T5, T6);
    func!(fix7, T1, T2, T3, T4, T5, T6, T7);
    func!(fix8, T1, T2, T3, T4, T5, T6, T7, T8);
    func!(fix9, T1, T2, T3, T4, T5, T6, T7, T8, T9);
    func!(fix10, T1, T2, T3, T4, T5, T6, T7, T8, T9, T10);
    func!(fix11, T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11);
    func!(fix12, T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12);

    // -----------------------------------------------------------
    // Interface casting
    // -----------------------------------------------------------

    #[cfg(not(feature = "lrc_ptr"))]
    #[macro_export]
    macro_rules! interface_cast {
        ($value:expr, $ifc:ty) => {
            ($value as $ifc)
        };
    }

    #[cfg(feature = "lrc_ptr")]
    #[macro_export]
    macro_rules! interface_cast {
        ($value:expr, $ifc:ty) => {
            LrcPtr::from((*$value).clone() as $ifc)
        };
    }

    pub use crate::interface_cast;

    // -----------------------------------------------------------
    // Operator traits
    // -----------------------------------------------------------

    pub trait DivideByInt: Sized {
        fn divide_by_int(self, rhs: i32) -> Self;
    }

    macro_rules! divide_by_int_impl {
        ($($t:ty),* $(,)?) => {
            $(
                impl DivideByInt for $t {
                    #[inline]
                    fn divide_by_int(self, rhs: i32) -> Self {
                        self / (rhs as $t)
                    }
                }
            )*
        };
    }

    divide_by_int_impl!(
        i8, i16, i32, i64, i128, isize, u8, u16, u32, u64, u128, usize, f32, f64
    );

    #[macro_export]
    macro_rules! un_op {
        ($op_trait:ident, $op_fn:ident, $op:ident, $obj:ty $(,$args:ty)*) => {
            impl<$($args)*> core::ops::$op_trait for $obj {
                type Output = Self;
                #[inline]
                fn $op_fn(self) -> Self::Output {
                    <$obj>::$op(self)
                }
            }
        };
    }

    #[macro_export]
    macro_rules! bin_op {
        ($op_trait:ident, $op_fn:ident, $op:ident, $obj:ty, $rhs:ty $(,$args:ty,)*) => {
            impl<$($args)*> core::ops::$op_trait<$rhs> for $obj {
                type Output = Self;
                #[inline]
                fn $op_fn(self, rhs: $rhs) -> Self::Output {
                    <$obj>::$op(self, rhs)
                }
            }
        };
    }

    #[macro_export]
    macro_rules! div_int_op {
        ($op_trait:ident, $op_fn:ident, $op:ident, $obj:ty, $rhs:ty $(,$args:ty,)*) => {
            impl<$($args)*> $crate::Native_::DivideByInt for $obj {
                #[inline]
                fn divide_by_int(self, rhs: i32) -> Self {
                    <$obj>::$op(self, rhs)
                }
            }
        };
    }

    pub use crate::bin_op;
    pub use crate::div_int_op;
    pub use crate::un_op;

    // -----------------------------------------------------------
    // References
    // -----------------------------------------------------------

    #[inline]
    pub fn mkRef<T>(x: T) -> LrcPtr<T> {
        LrcPtr::new(x)
    }

    #[inline]
    pub fn mkMut<T>(x: T) -> MutCell<T> {
        MutCell::from(x)
    }

    #[inline]
    pub fn mkRefMut<T>(x: T) -> LrcPtr<MutCell<T>> {
        mkRef(mkMut(x))
    }

    #[inline]
    pub fn refCell<T>(x: T) -> RefCell<T> {
        LrcPtr::new(MutCell::from(x))
    }

    #[cfg(not(feature = "lrc_ptr"))]
    pub fn box_<T: 'static>(x: T) -> LrcPtr<dyn Any> {
        match (&x as &dyn Any).downcast_ref::<LrcPtr<dyn Any>>() {
            Some(o) => o.clone(),
            None => LrcPtr::new(x) as LrcPtr<dyn Any>,
        }
    }

    #[cfg(feature = "lrc_ptr")]
    pub fn box_<T: 'static>(x: T) -> LrcPtr<dyn Any> {
        match (&x as &dyn Any).downcast_ref::<LrcPtr<dyn Any>>() {
            Some(o) => o.clone(),
            None => LrcPtr::from(Lrc::new(x) as Lrc<dyn Any>),
        }
    }

    pub fn unbox<T: Clone + 'static>(o: LrcPtr<dyn Any>) -> T {
        try_downcast::<_, T>(&o).unwrap().clone()
    }

    // Boxing/unboxing for reference-typed (Lrc-wrapped) declared types such as
    // records and unions. Unlike `box_`, which wraps the value in a fresh Lrc,
    // these coerce the *same* smart pointer to `dyn Any`, so the boxed value's
    // concrete pointee is the record/union struct itself. That lets a plain
    // downcast recover it, and lets `TypeId::of::<T>()` (computed at the typeof
    // site) match the pointee's runtime type id for value-based reflection.
    #[cfg(not(feature = "lrc_ptr"))]
    pub fn box_lrc<T: 'static>(o: LrcPtr<T>) -> LrcPtr<dyn Any> {
        o
    }

    // With the `lrc_ptr` feature LrcPtr is a wrapper without CoerceUnsized, so
    // coerce the inner Rc/Arc (which has it) and re-wrap. Same allocation, so
    // pointer identity and the pointee's runtime type id are both preserved.
    #[cfg(feature = "lrc_ptr")]
    pub fn box_lrc<T: 'static>(o: LrcPtr<T>) -> LrcPtr<dyn Any> {
        let inner: Lrc<T> = Lrc::clone(&*o);
        let coerced: Lrc<dyn Any> = inner;
        LrcPtr::from(coerced)
    }

    pub fn box_rc<T: Clone + 'static>(o: Rc<T>) -> LrcPtr<dyn Any> {
        box_((*o).clone())
    }

    pub fn box_arc<T: Clone + 'static>(o: Arc<T>) -> LrcPtr<dyn Any> {
        box_((*o).clone())
    }

    pub fn box_box<T: Clone + 'static>(o: Box<T>) -> LrcPtr<dyn Any> {
        box_((*o).clone())
    }

    pub fn unbox_lrc<T: Clone + 'static>(o: LrcPtr<dyn Any>) -> LrcPtr<T> {
        #[cfg(not(feature = "lrc_ptr"))]
        let inner: Lrc<dyn Any> = o;
        #[cfg(feature = "lrc_ptr")]
        let inner: Lrc<dyn Any> = Lrc::clone(&*o);

        // Downcast the smart pointer itself rather than cloning the value, so
        // box_lrc + unbox_lrc round-trips pointer identity (ReferenceEquals).
        // SAFETY: the `is::<T>` check guarantees the allocation's pointee is a T;
        // casting the fat pointer to *const T only drops the vtable. This is what
        // Rc::downcast does internally, done manually because Arc only offers a
        // stable downcast for Send + Sync pointees.
        if (*inner).is::<T>() {
            let raw = Lrc::into_raw(inner) as *const T;
            let typed = unsafe { Lrc::from_raw(raw) };
            fromFluent(typed)
        } else {
            panic!("Invalid unbox")
        }
    }

    pub fn unbox_rc<T: Clone + 'static>(o: LrcPtr<dyn Any>) -> Rc<T> {
        Rc::new(unbox(o))
    }

    pub fn unbox_arc<T: Clone + 'static>(o: LrcPtr<dyn Any>) -> Arc<T> {
        Arc::new(unbox(o))
    }

    pub fn unbox_box<T: Clone + 'static>(o: LrcPtr<dyn Any>) -> Box<T> {
        Box::new(unbox(o))
    }

    pub fn ofObj<T: Clone + NullableRef + 'static>(value: T) -> Option<T> {
        if is_null(&value) {
            None::<T>
        } else {
            Some(value)
        }
    }

    pub fn toObj<T: Clone + NullableRef + 'static>(opt: Option<T>) -> T {
        match &opt {
            Some(opt_0_0) => opt_0_0.clone(),
            _ => null::<T>(),
        }
    }

    // -----------------------------------------------------------
    // Sequences
    // -----------------------------------------------------------

    pub struct SeqIterator<T: Clone + 'static> {
        en: LrcPtr<dyn IEnumerator_1<T>>,
    }

    impl<T: Clone> SeqIterator<T> {
        pub fn new(seq: Seq<T>) -> Self {
            SeqIterator {
                en: seq.GetEnumerator(),
            }
        }
    }

    impl<T: Clone> Iterator for SeqIterator<T> {
        type Item = T;

        fn next(&mut self) -> Option<Self::Item> {
            if self.en.MoveNext() {
                Some(self.en.get_Current().clone())
            } else {
                None
            }
        }
    }

    pub fn seq_to_iter<T>(seq: Seq<T>) -> impl Iterator<Item = T>
    where
        T: Clone + 'static,
    {
        let en = seq.GetEnumerator();
        let next = move || {
            if en.MoveNext() {
                Some(en.get_Current().clone())
            } else {
                None
            }
        };
        core::iter::from_fn(next)
    }

    pub fn iter_to_seq<T, I>(iter: I) -> Seq<T>
    where
        T: Clone + 'static,
        I: Iterator<Item = T> + 'static,
    {
        let iter = mkMut(iter);
        let f = Func0::new(move || iter.get_mut().next());
        let en = crate::Seq_::Enumerable::fromFunction(f);
        crate::Seq_::mkSeq(Func0::new(move || en.clone()))
    }
}
