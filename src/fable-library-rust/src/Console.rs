pub mod Console_ {
    use crate::Native_::{Func1, LrcPtr, NullableRef, eprint, print};
    use crate::String_::string;

    #[derive(Clone, Debug)]
    pub enum TextWriter {
        Out,
        Error,
    }

    impl PartialEq for TextWriter {
        fn eq(&self, other: &Self) -> bool {
            core::ptr::eq(self, other)
        }
    }

    #[cfg(not(feature = "threaded"))]
    type WriterCell = crate::Native_::OnceInit<LrcPtr<TextWriter>>;
    #[cfg(feature = "threaded")]
    type WriterCell = std::sync::OnceLock<LrcPtr<TextWriter>>;

    static OUT: WriterCell = WriterCell::new();
    static ERROR: WriterCell = WriterCell::new();

    pub fn getOut() -> LrcPtr<TextWriter> {
        OUT.get_or_init(|| LrcPtr::new(TextWriter::Out)).clone()
    }

    pub fn getError() -> LrcPtr<TextWriter> {
        ERROR.get_or_init(|| LrcPtr::new(TextWriter::Error)).clone()
    }

    fn as_writer(writer: &LrcPtr<TextWriter>) -> &TextWriter {
        writer
    }

    pub fn writerEquals(left: &LrcPtr<TextWriter>, right: &LrcPtr<TextWriter>) -> bool {
        match (left.is_null(), right.is_null()) {
            (true, true) => true,
            (false, false) => core::ptr::eq(as_writer(left), as_writer(right)),
            _ => false,
        }
    }

    fn as_text(message: &string) -> &str {
        if message.is_null() {
            ""
        } else {
            message.as_str()
        }
    }

    pub fn write(writer: LrcPtr<TextWriter>, message: string) {
        match as_writer(&writer) {
            TextWriter::Out => print!("{}", as_text(&message)),
            TextWriter::Error => eprint!("{}", as_text(&message)),
        }
    }

    pub fn writeLine(writer: LrcPtr<TextWriter>, message: string) {
        match as_writer(&writer) {
            TextWriter::Out => print!("{}\n", as_text(&message)),
            TextWriter::Error => eprint!("{}\n", as_text(&message)),
        }
    }

    #[cfg(not(feature = "no_std"))]
    pub fn flush(writer: LrcPtr<TextWriter>) {
        use std::io::Write;
        let _ = match as_writer(&writer) {
            TextWriter::Out => std::io::stdout().flush(),
            TextWriter::Error => std::io::stderr().flush(),
        };
    }

    #[cfg(feature = "no_std")]
    pub fn flush(_writer: LrcPtr<TextWriter>) {}

    pub fn fprintf(writer: LrcPtr<TextWriter>) -> Func1<string, ()> {
        Func1::new(move |s: string| write(writer.clone(), s))
    }

    pub fn fprintfn(writer: LrcPtr<TextWriter>) -> Func1<string, ()> {
        Func1::new(move |s: string| writeLine(writer.clone(), s))
    }
}
