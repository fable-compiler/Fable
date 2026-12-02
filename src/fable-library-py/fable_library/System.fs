namespace System

// decision: keep Python exception ancestry local so other targets retain their existing bases.

type SystemException(message: string) =
    inherit Exception(message)
    new() = SystemException(SR.Arg_SystemException)

type ApplicationException(message: string) =
    inherit Exception(message)
    new() = ApplicationException(SR.Arg_ApplicationException)

type ArithmeticException(message: string) =
    inherit Exception(message)
    new() = ArithmeticException(SR.Arg_ArithmeticException)

type DivideByZeroException(message: string) =
    inherit Native.ZeroDivisionErrorBase(message)
    new() = DivideByZeroException(SR.Arg_DivideByZero)

type FormatException(message: string) =
    inherit Native.ValueErrorBase(message, Unchecked.defaultof<exn>)
    new() = FormatException(SR.Arg_FormatException)

type IndexOutOfRangeException(message: string) =
    inherit Native.IndexErrorBase(message)
    new() = IndexOutOfRangeException(SR.Arg_IndexOutOfRangeException)

type InvalidOperationException(message: string, innerException: exn | null) =
    inherit Native.RuntimeErrorBase(message, innerException)
    new() = InvalidOperationException(SR.Arg_InvalidOperationException, Unchecked.defaultof<exn>)
    new(message: string) = InvalidOperationException(message, Unchecked.defaultof<exn>)

type ObjectDisposedException(objectName: string | null, message: string | null, innerException: exn | null) =
    inherit
        InvalidOperationException(
            (match message with
             | null -> SR.ObjectDisposed_Generic
             | message -> message)
            + (
                match objectName with
                | null
                | "" -> ""
                | objectName -> "\n" + SR.ObjectDisposed_ObjectName_Name + objectName + "'."
            ),
            innerException
        )

    new(objectName: string) = ObjectDisposedException(objectName, SR.ObjectDisposed_Generic, Unchecked.defaultof<exn>)

    new(objectName: string, message: string) = ObjectDisposedException(objectName, message, Unchecked.defaultof<exn>)

    new(message: string, innerException: exn | null)
        =
        ObjectDisposedException(Unchecked.defaultof<string>, message, innerException)

    member _.ObjectName =
        match objectName with
        | null -> ""
        | objectName -> objectName

type NotFiniteNumberException(message: string) =
    inherit Exception(message)
    new() = NotFiniteNumberException(SR.Arg_NotFiniteNumberException)

type NotImplementedException(message: string) =
    inherit Native.NotImplementedErrorBase(message)
    new() = NotImplementedException(SR.Arg_NotImplementedException)

type NotSupportedException(message: string) =
    inherit Exception(message)
    new() = NotSupportedException(SR.Arg_NotSupportedException)

type NullReferenceException(message: string) =
    inherit Exception(message)
    new() = NullReferenceException(SR.Arg_NullReferenceException)

type OutOfMemoryException(message: string) =
    inherit Native.MemoryErrorBase(message)
    new() = OutOfMemoryException(SR.Arg_OutOfMemoryException)

type OverflowException(message: string) =
    inherit Native.OverflowErrorBase(message)
    new() = OverflowException(SR.Arg_OverflowException)

type RankException(message: string) =
    inherit Exception(message)
    new() = RankException(SR.Arg_RankException)

type StackOverflowException(message: string) =
    inherit Exception(message)
    new() = StackOverflowException(SR.Arg_StackOverflowException)

type TimeoutException(message: string) =
    inherit Native.TimeoutErrorBase(message)
    new() = TimeoutException(SR.Arg_TimeoutException)

type ArgumentException(message: string, paramName: string, innerException: exn | null) =
    inherit
        Native.ValueErrorBase(
            (if System.String.IsNullOrEmpty(paramName) then
                 message
             else
                 message + SR.Arg_ParamName_Name + paramName + "')"),
            innerException
        )

    // Use Unchecked.defaultof rather than a `null` literal for the absent parameter name
    // and inner exception: Fable erases nullable reference annotations, so a `null` literal
    // would be emitted against a non-nullable parameter type and fail type checking.
    new() = ArgumentException(SR.Arg_ArgumentException, Unchecked.defaultof<string>, Unchecked.defaultof<exn>)
    new(message) = ArgumentException(message, Unchecked.defaultof<string>, Unchecked.defaultof<exn>)
    new(message: string, paramName: string) = ArgumentException(message, paramName, Unchecked.defaultof<exn>)

    new(message: string, innerException: exn | null)
        =
        ArgumentException(message, Unchecked.defaultof<string>, innerException)

    member _.ParamName = paramName

type ArgumentNullException(paramName: string, message: string) =
    inherit ArgumentException(message, paramName, Unchecked.defaultof<exn>)
    new(paramName) = ArgumentNullException(paramName, SR.ArgumentNull_Generic)
    new() = ArgumentNullException(Unchecked.defaultof<string>)

type ArgumentOutOfRangeException(paramName: string, message: string) =
    inherit ArgumentException(message, paramName, Unchecked.defaultof<exn>)
    new(paramName) = ArgumentOutOfRangeException(paramName, SR.Arg_ArgumentOutOfRangeException)
    new() = ArgumentOutOfRangeException(Unchecked.defaultof<string>)
