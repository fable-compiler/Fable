pub mod Exception_ {
    use crate::Native_::{Any, Box, Func0, LrcPtr};
    use crate::String_::{fromSlice, string};
    use crate::System::{ArgumentException, ArgumentNullException, ArgumentOutOfRangeException, Exception, IndexOutOfRangeException, InvalidOperationException};
    use crate::System::Collections::Generic::KeyNotFoundException;
    use crate::Util_::new_Exception;

    #[cfg(feature = "no_std")]
    pub fn try_catch<F, G, R>(try_f: F, catch_f: G) -> R
    where
        F: FnOnce() -> R,
        G: FnOnce(LrcPtr<Exception>) -> R,
    {
        try_f() // no catching when no_std
    }

    /// Turns a caught panic payload into the exception a `with` handler sees.
    ///
    /// Taken by reference so a caller that has to re-raise (the async builder's
    /// TryFinally) still owns the payload to resume unwinding with.
    #[cfg(not(feature = "no_std"))]
    pub fn get_exception(err: &dyn Any) -> LrcPtr<Exception> {
        match err.downcast_ref::<&'static str>() {
            Some(s) => new_Exception(string(*s)),
            None => match err.downcast_ref::<String>() {
                Some(s) => new_Exception(fromSlice(s)),
                None => match err.downcast_ref::<LrcPtr<Exception>>() {
                    Some(ex) => ex.clone(),
                    None => match err.downcast_ref::<LrcPtr<ArgumentException>>() {
                        Some(ex) => new_Exception(ex.as_ref().get_Message()),
                        None => match err.downcast_ref::<LrcPtr<ArgumentNullException>>() {
                            Some(ex) => new_Exception(ex.as_ref().get_Message()),
                            None => match err.downcast_ref::<LrcPtr<ArgumentOutOfRangeException>>() {
                                Some(ex) => new_Exception(ex.as_ref().get_Message()),
                                None => match err.downcast_ref::<LrcPtr<InvalidOperationException>>() {
                                    Some(ex) => new_Exception(ex.as_ref().get_Message()),
                                    None => match err.downcast_ref::<LrcPtr<IndexOutOfRangeException>>() {
                                        Some(ex) => new_Exception(ex.as_ref().get_Message()),
                                        None => match err.downcast_ref::<LrcPtr<KeyNotFoundException>>() {
                                            Some(ex) => new_Exception(ex.as_ref().get_Message()),
                                            None => new_Exception(string("Unknown error")),
                                        },
                                    },
                                },
                            },
                        },
                    },
                },
            },
        }
    }

    #[cfg(not(feature = "no_std"))]
    pub fn try_catch<F, G, R>(try_f: F, catch_f: G) -> R
    where
        F: FnOnce() -> R,
        G: FnOnce(LrcPtr<Exception>) -> R,
    {
        let prev_hook = std::panic::take_hook();
        std::panic::set_hook(Box::new(|_| {}));
        let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(try_f));
        std::panic::set_hook(prev_hook);
        match result {
            Ok(res) => res,
            Err(err) => catch_f(get_exception(&*err)),
        }
    }

    pub struct finally<R: 'static>(pub Func0<R>);

    impl<R: 'static> Drop for finally<R> {
        fn drop(&mut self) {
            (self.0)();
        }
    }
}
