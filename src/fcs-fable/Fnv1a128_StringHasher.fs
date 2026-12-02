namespace Internal.Utilities.Hashing

module Fnv1a128_StringHasher =
    type private State =
        { mutable s0: int; mutable s1: int; mutable s2: int; mutable s3: int
          mutable s4: int; mutable s5: int; mutable s6: int; mutable s7: int }

    let inline private create () =
        { s0 = 0xc58d; s1 = 0x6295; s2 = 0x2175; s3 = 0x62b8
          s4 = 0x0142; s5 = 0x07bb; s6 = 0x272e; s7 = 0x6c62 }

    let inline private step (st: State) (b: int) =
        let x0 = st.s0 ^^^ (b &&& 0xFF)
        let p0 = x0 * 0x13b
        let p1 = st.s1 * 0x13b + (p0 >>> 16)
        let p2 = st.s2 * 0x13b + (p1 >>> 16)
        let p3 = st.s3 * 0x13b + (p2 >>> 16)
        let p4 = st.s4 * 0x13b + (p3 >>> 16)
        let p5 = st.s5 * 0x13b + (p4 >>> 16) + ((x0 &&& 0xFF) <<< 8)
        let p6 = st.s6 * 0x13b + (p5 >>> 16) + (x0 >>> 8) + ((st.s1 &&& 0xFF) <<< 8)
        let p7 = st.s7 * 0x13b + (p6 >>> 16) + (st.s1 >>> 8) + ((st.s2 &&& 0xFF) <<< 8)
        st.s0 <- p0 &&& 0xFFFF; st.s1 <- p1 &&& 0xFFFF; st.s2 <- p2 &&& 0xFFFF; st.s3 <- p3 &&& 0xFFFF
        st.s4 <- p4 &&& 0xFFFF; st.s5 <- p5 &&& 0xFFFF; st.s6 <- p6 &&& 0xFFFF; st.s7 <- p7 &&& 0xFFFF

    let inline private addString (st: State) (s: string) =
        let mutable i = 0
        while i < s.Length do
            let c = int s.[i]
            if c < 0x80 then
                step st c
            elif c < 0x800 then
                step st (0xC0 ||| (c >>> 6)); step st (0x80 ||| (c &&& 0x3F))
            elif c >= 0xD800 && c <= 0xDBFF && i + 1 < s.Length && int s.[i + 1] >= 0xDC00 && int s.[i + 1] <= 0xDFFF then
                let cp = 0x10000 + (((c - 0xD800) <<< 10) ||| (int s.[i + 1] - 0xDC00))
                step st (0xF0 ||| (cp >>> 18)); step st (0x80 ||| ((cp >>> 12) &&& 0x3F))
                step st (0x80 ||| ((cp >>> 6) &&& 0x3F)); step st (0x80 ||| (cp &&& 0x3F))
                i <- i + 1
            elif c >= 0xD800 && c <= 0xDFFF then
                step st 0xEF; step st 0xBF; step st 0xBD // Unpaired surrogate -> U+FFFD
            else
                step st (0xE0 ||| (c >>> 12)); step st (0x80 ||| ((c >>> 6) &&& 0x3F)); step st (0x80 ||| (c &&& 0x3F))
            i <- i + 1

    let inline private finishTuple (st: State) =
        uint32 ((st.s7 <<< 16) ||| st.s6), uint32 ((st.s5 <<< 16) ||| st.s4),
        uint32 ((st.s3 <<< 16) ||| st.s2), uint32 ((st.s1 <<< 16) ||| st.s0)

    let inline private finishBytes (st: State) =
        [| byte (st.s7 >>> 8); byte st.s7; byte (st.s6 >>> 8); byte st.s6
           byte (st.s5 >>> 8); byte st.s5; byte (st.s4 >>> 8); byte st.s4
           byte (st.s3 >>> 8); byte st.s3; byte (st.s2 >>> 8); byte st.s2
           byte (st.s1 >>> 8); byte st.s1; byte (st.s0 >>> 8); byte st.s0 |]

    let hashString (text: string) =
        let st = create ()
        addString st text
        finishBytes st

    let hashStringHex (text: string) =
        let st = create ()
        addString st text
        let h3, h2, h1, h0 = finishTuple st
        sprintf "%08X%08X%08X%08X" h3 h2 h1 h0

    let hashStrings (texts: seq<string>) =
        let st = create ()
        for t in texts do
            addString st t
        finishBytes st

    let hashStringsHex (texts: seq<string>) =
        let st = create ()
        for t in texts do
            addString st t
        let h3, h2, h1, h0 = finishTuple st
        sprintf "%08X%08X%08X%08X" h3 h2 h1 h0
