import { FSharpRef } from "./Types.ts";
import { Exception } from "./Util.ts";
import {
  getCodePointCategory,
  isLowercaseCodePoint,
  isUppercaseCodePoint,
  isWhitespaceCodePoint,
  UnicodeCategory,
} from "./Unicode.ts";

export { getCodePointCategory, UnicodeCategory };
export type char = string;

export const minValue: char = "\0";
export const maxValue: char = "\uffff";

function charCodeAt(s: string, index: number): number {
  if (s == null) {
    throw new Exception("Value cannot be null.");
  }
  if (index < 0 || index >= s.length) {
    throw new Exception("Index out of range.");
  }
  return s.charCodeAt(index);
}

// Code point at index, decoding a surrogate pair when present (a lone
// surrogate is returned as-is, like .NET's two-arg Char methods).
function codePointAt(s: string, index: number): number {
  if (s == null) {
    throw new Exception("Value cannot be null.");
  }
  if (index < 0 || index >= s.length) {
    throw new Exception("Index out of range.");
  }
  return s.codePointAt(index)!; // never undefined after the bounds check above
}

// Comparison & Equality (no validation)
export const compareTo = (a: char, b: char): number =>
  a.charCodeAt(0) - b.charCodeAt(0);

export const equals = (a: char, b: char): boolean =>
  a.charCodeAt(0) === b.charCodeAt(0);

export const getHashCode = (c: char): number => {
  const code = c.charCodeAt(0);
  return (code << 16) | code;
};

// GetUnicodeCategory(string, int)
export const getUnicodeCategory2 = (s: string, index: number): UnicodeCategory =>
  getCodePointCategory(codePointAt(s, index));

// GetUnicodeCategory(char) (no validation)
export const getUnicodeCategory = (s: char): UnicodeCategory =>
  getCodePointCategory(s.codePointAt(0)!);

// Code-point predicates (shared across all variants)
const byCategory = (pred: (cat: UnicodeCategory) => boolean) =>
  (cp: number) => pred(getCodePointCategory(cp));

export const isControlCode = byCategory((c) => c === UnicodeCategory.Control);
export const isDigitCode = byCategory((c) => c === UnicodeCategory.DecimalDigitNumber);
export const isLetterCode = byCategory((c) => c >= UnicodeCategory.UppercaseLetter && c <= UnicodeCategory.OtherLetter);
export const isLetterOrDigitCode = (cp: number) => isLetterCode(cp) || isDigitCode(cp);
export const isNumberCode = byCategory((c) => c >= UnicodeCategory.DecimalDigitNumber && c <= UnicodeCategory.OtherNumber);
export const isPunctuationCode = byCategory((c) => c >= UnicodeCategory.ConnectorPunctuation && c <= UnicodeCategory.OtherPunctuation);
export const isSeparatorCode = byCategory((c) => c >= UnicodeCategory.SpaceSeparator && c <= UnicodeCategory.ParagraphSeparator);
export const isSymbolCode = byCategory((c) => c >= UnicodeCategory.MathSymbol && c <= UnicodeCategory.OtherSymbol);
export const isUpperCode = isUppercaseCodePoint;
export const isLowerCode = isLowercaseCodePoint;
export const isWhiteSpaceCode = isWhitespaceCodePoint;

export const isHighSurrogateCode = (cp: number) => cp >= 0xd800 && cp <= 0xdbff;
export const isLowSurrogateCode = (cp: number) => cp >= 0xdc00 && cp <= 0xdfff;
export const isSurrogateCode = (cp: number) => cp >= 0xd800 && cp <= 0xdfff;

// String index exports (resolving surrogate pairs)
export const isControl2 = (s: string, index: number): boolean =>
  isControlCode(codePointAt(s, index));
export const isDigit2 = (s: string, index: number): boolean =>
  isDigitCode(codePointAt(s, index));
export const isLetter2 = (s: string, index: number): boolean =>
  isLetterCode(codePointAt(s, index));
export const isLetterOrDigit2 = (s: string, index: number): boolean =>
  isLetterOrDigitCode(codePointAt(s, index));
export const isUpper2 = (s: string, index: number): boolean =>
  isUpperCode(codePointAt(s, index));
export const isLower2 = (s: string, index: number): boolean =>
  isLowerCode(codePointAt(s, index));
export const isNumber2 = (s: string, index: number): boolean =>
  isNumberCode(codePointAt(s, index));
export const isPunctuation2 = (s: string, index: number): boolean =>
  isPunctuationCode(codePointAt(s, index));
export const isSeparator2 = (s: string, index: number): boolean =>
  isSeparatorCode(codePointAt(s, index));
export const isSymbol2 = (s: string, index: number): boolean =>
  isSymbolCode(codePointAt(s, index));
export const isWhiteSpace2 = (s: string, index: number): boolean =>
  isWhiteSpaceCode(codePointAt(s, index));

// String index exports (not resolving surrogate pairs)
export const isHighSurrogate2 = (s: string, index: number): boolean =>
  isHighSurrogateCode(charCodeAt(s, index));
export const isLowSurrogate2 = (s: string, index: number): boolean =>
  isLowSurrogateCode(charCodeAt(s, index));
export const isSurrogate2 = (s: string, index: number): boolean =>
  isSurrogateCode(charCodeAt(s, index));

// Char argument exports (index 0, no validation, resolving surrogate pairs)
export const isControl = (s: char): boolean => isControlCode(s.codePointAt(0)!);
export const isDigit = (s: char): boolean => isDigitCode(s.codePointAt(0)!);
export const isLetter = (s: char): boolean => isLetterCode(s.codePointAt(0)!);
export const isLetterOrDigit = (s: char): boolean => isLetterOrDigitCode(s.codePointAt(0)!);
export const isUpper = (s: char): boolean => isUpperCode(s.codePointAt(0)!);
export const isLower = (s: char): boolean => isLowerCode(s.codePointAt(0)!);
export const isNumber = (s: char): boolean => isNumberCode(s.codePointAt(0)!);
export const isPunctuation = (s: char): boolean => isPunctuationCode(s.codePointAt(0)!);
export const isSeparator = (s: char): boolean => isSeparatorCode(s.codePointAt(0)!);
export const isSymbol = (s: char): boolean => isSymbolCode(s.codePointAt(0)!);
export const isWhiteSpace = (s: char): boolean => isWhiteSpaceCode(s.codePointAt(0)!);

// Char argument exports (index 0, no validation, not resolving surrogate pairs)
export const isHighSurrogate = (s: char): boolean => isHighSurrogateCode(s.charCodeAt(0));
export const isLowSurrogate = (s: char): boolean => isLowSurrogateCode(s.charCodeAt(0));
export const isSurrogate = (s: char): boolean => isSurrogateCode(s.charCodeAt(0));

// ASCII predicates
const isAsciiDigitCode = (cp: number) => cp >= 0x30 && cp <= 0x39;
const isAsciiLowerCode = (cp: number) => cp >= 0x61 && cp <= 0x7a;
const isAsciiUpperCode = (cp: number) => cp >= 0x41 && cp <= 0x5a;
const isAsciiLetterCode = (cp: number) => isAsciiLowerCode(cp | 0x20);
const isAsciiLetterOrDigitCode = (cp: number) => isAsciiLetterCode(cp) || isAsciiDigitCode(cp);
const isAsciiHexDigitUpperCode = (cp: number) => isAsciiDigitCode(cp) || (cp >= 0x41 && cp <= 0x46);
const isAsciiHexDigitLowerCode = (cp: number) => isAsciiDigitCode(cp) || (cp >= 0x61 && cp <= 0x66);
const isAsciiHexDigitCode = (cp: number) => isAsciiDigitCode(cp) || ((cp | 0x20) >= 0x61 && (cp | 0x20) <= 0x66);

// ASCII & range exports (char arg, index 0, no validation)
export const isAscii = (s: char): boolean => s.charCodeAt(0) <= 0x7f;
export const isAsciiDigit = (s: char): boolean => isAsciiDigitCode(s.charCodeAt(0));
export const isAsciiLetterLower = (s: char): boolean => isAsciiLowerCode(s.charCodeAt(0));
export const isAsciiLetterUpper = (s: char): boolean => isAsciiUpperCode(s.charCodeAt(0));
export const isAsciiLetter = (s: char): boolean => isAsciiLetterCode(s.charCodeAt(0));
export const isAsciiLetterOrDigit = (s: char): boolean => isAsciiLetterOrDigitCode(s.charCodeAt(0));
export const isAsciiHexDigitLower = (s: char): boolean => isAsciiHexDigitLowerCode(s.charCodeAt(0));
export const isAsciiHexDigitUpper = (s: char): boolean => isAsciiHexDigitUpperCode(s.charCodeAt(0));
export const isAsciiHexDigit = (s: char): boolean => isAsciiHexDigitCode(s.charCodeAt(0));

export function isBetween(c: char, minInclusive: char, maxInclusive: char): boolean {
  const code = c.charCodeAt(0);
  return code >= minInclusive.charCodeAt(0) && code <= maxInclusive.charCodeAt(0);
}

// Surrogate pair & UTF-32 helpers
export function isSurrogatePair2(s: string, index: number): boolean {
  const c0 = charCodeAt(s, index);
  return (
    index + 1 < s.length &&
    isHighSurrogateCode(c0) &&
    isLowSurrogateCode(s.charCodeAt(index + 1))
  );
}

export function isSurrogatePair(s: string, index: string | number): boolean {
  if (typeof index === "number") {
    return isSurrogatePair2(s, index);
  }
  return isHighSurrogate(s) && isLowSurrogate(index);
}

export function convertFromUtf32(utf32: number): string {
  if (
    !Number.isInteger(utf32) ||
    utf32 < 0 ||
    utf32 > 0x10ffff ||
    isSurrogateCode(utf32)
  ) {
    throw new Exception("A valid UTF32 value is between 0x000000 and 0x10ffff, inclusive, and should not include surrogate codepoint values (0x00d800 ~ 0x00dfff).");
  }
  return String.fromCodePoint(utf32);
}

export function convertToUtf32(highSurrogate: char, lowSurrogate: char): number {
  const high = charCodeAt(highSurrogate, 0);
  const low = charCodeAt(lowSurrogate, 0);
  if (!isHighSurrogateCode(high)) {
    throw new Exception("Found a high surrogate char that has no matching low surrogate char.");
  }
  if (!isLowSurrogateCode(low)) {
    throw new Exception("Found a low surrogate char that has no matching high surrogate char.");
  }
  return ((high - 0xd800) << 10) + (low - 0xdc00) + 0x10000;
}

export function convertToUtf322(s: string, index: number): number {
  const high = charCodeAt(s, index);
  if (isHighSurrogateCode(high)) {
    if (index + 1 >= s.length) {
      throw new Exception("Found a high surrogate char that has no matching low surrogate char.");
    }
    const low = s.charCodeAt(index + 1);
    if (!isLowSurrogateCode(low)) {
      throw new Exception("Found a high surrogate char that has no matching low surrogate char.");
    }
    return ((high - 0xd800) << 10) + (low - 0xdc00) + 0x10000;
  }
  if (isLowSurrogateCode(high)) {
    throw new Exception("Found a low surrogate char that has no matching high surrogate char.");
  }
  return high;
}

// Numeric value (.NET Char.GetNumericValue)
// Covers ASCII digits, Unicode DecimalDigitNumber blocks, Vulgar Fractions,
// Roman Numerals, Circled/Parenthesized/Fullwidth digits, and CJK numerals.
const SPECIAL_NUMERIC_VALUES: Record<number, number> = {
  // Vulgar fractions (U+00BC..U+00BE, U+2150..U+215F, U+2189)
  0x00bc: 0.25, 0x00bd: 0.5, 0x00be: 0.75,
  0x2150: 1 / 7, 0x2151: 1 / 9, 0x2152: 0.1,
  0x2153: 1 / 3, 0x2154: 2 / 3, 0x2155: 0.2, 0x2156: 0.4, 0x2157: 0.6, 0x2158: 0.8,
  0x2159: 1 / 6, 0x215a: 5 / 6, 0x215b: 0.125, 0x215c: 0.375, 0x215d: 0.625, 0x215e: 0.875,
  0x215f: 1, 0x2189: 0,
  // Superscripts & Subscripts
  0x00b2: 2, 0x00b3: 3, 0x00b9: 1,
  0x2070: 0, 0x2074: 4, 0x2075: 5, 0x2076: 6, 0x2077: 7, 0x2078: 8, 0x2079: 9,
  0x2080: 0, 0x2081: 1, 0x2082: 2, 0x2083: 3, 0x2084: 4,
  0x2085: 5, 0x2086: 6, 0x2087: 7, 0x2088: 8, 0x2089: 9,
  // Roman numerals (U+2160..U+2188)
  0x2160: 1, 0x2161: 2, 0x2162: 3, 0x2163: 4, 0x2164: 5, 0x2165: 6,
  0x2166: 7, 0x2167: 8, 0x2168: 9, 0x2169: 10, 0x216a: 11, 0x216b: 12,
  0x216c: 50, 0x216d: 100, 0x216e: 500, 0x216f: 1000,
  0x2170: 1, 0x2171: 2, 0x2172: 3, 0x2173: 4, 0x2174: 5, 0x2175: 6,
  0x2176: 7, 0x2177: 8, 0x2178: 9, 0x2179: 10, 0x217a: 11, 0x217b: 12,
  0x217c: 50, 0x217d: 100, 0x217e: 500, 0x217f: 1000,
  0x2180: 1000, 0x2181: 5000, 0x2182: 10000, 0x2185: 6, 0x2186: 50, 0x2187: 50000, 0x2188: 100000,
  // Circled & Dingbat numbers
  0x24ea: 0, 0x24ff: 0, 0x2776: 1, 0x2777: 2, 0x2778: 3, 0x2779: 4,
  0x277a: 5, 0x277b: 6, 0x277c: 7, 0x277d: 8, 0x277e: 9, 0x277f: 10,
  0x2780: 1, 0x2781: 2, 0x2782: 3, 0x2783: 4, 0x2784: 5,
  0x2785: 6, 0x2786: 7, 0x2787: 8, 0x2788: 9, 0x2789: 10,
  0x278a: 1, 0x278b: 2, 0x278c: 3, 0x278d: 4, 0x278e: 5,
  0x278f: 6, 0x2790: 7, 0x2791: 8, 0x2792: 9, 0x2793: 10,
  // CJK & Hangzhou numerals
  0x3007: 0, 0x3021: 1, 0x3022: 2, 0x3023: 3, 0x3024: 4,
  0x3025: 5, 0x3026: 6, 0x3027: 7, 0x3028: 8, 0x3029: 9,
  0x3038: 10, 0x3039: 20, 0x303a: 30,
};

function getNumericValueCode(cp: number): number {
  if (isAsciiDigitCode(cp)) return cp - 0x30;
  // Circled 1..20 (U+2460..U+2473), Parenthesized 1..20 (U+2474..U+2487), Period 1..20 (U+2488..U+249B)
  if (cp >= 0x2460 && cp <= 0x2473) return cp - 0x245f;
  if (cp >= 0x2474 && cp <= 0x2487) return cp - 0x2473;
  if (cp >= 0x2488 && cp <= 0x249b) return cp - 0x2487;
  // Double circled 1..10 (U+24F5..U+24FE)
  if (cp >= 0x24f5 && cp <= 0x24fe) return cp - 0x24f4;
  // Circled 21..35 (U+3251..U+325F), 36..50 (U+32B1..U+32BF)
  if (cp >= 0x3251 && cp <= 0x325f) return cp - 0x3251 + 21;
  if (cp >= 0x32b1 && cp <= 0x32bf) return cp - 0x32b1 + 36;
  // Parenthesized / Circled Ideographs 1..10
  if (cp >= 0x3220 && cp <= 0x3229) return cp - 0x321f;
  if (cp >= 0x3280 && cp <= 0x3289) return cp - 0x327f;

  if (cp in SPECIAL_NUMERIC_VALUES) {
    return SPECIAL_NUMERIC_VALUES[cp];
  }

  // Other Unicode DecimalDigitNumber blocks (contiguous 0..9 ranges ending at *9 or *F)
  const cat = getCodePointCategory(cp);
  if (cat === UnicodeCategory.DecimalDigitNumber) {
    // Walk backwards up to 9 code points while still DecimalDigitNumber
    let start = cp;
    while (start > 0 && cp - start < 9 && getCodePointCategory(start - 1) === UnicodeCategory.DecimalDigitNumber) {
      start--;
    }
    return cp - start;
  }

  return -1;
}

export const getNumericValue2 = (s: string, index: number): number =>
  getNumericValueCode(codePointAt(s, index));

export const getNumericValue = (c: char): number =>
  getNumericValue2(c, 0);

// Case conversion
const defaultLocale = new Intl.Collator().resolvedOptions().locale;
const isTurkishOrAzeri = /^(tr|az)(-|$)/i.test(defaultLocale);

function simpleCase(ch: char, code: number, mapped: string): char {
  if (mapped.length === 1) return mapped;
  if (code >= 0x1f80 && code <= 0x1faf && (code & 0xf) < 8) {
    return String.fromCharCode(code + 8);
  }
  if (code === 0x1fb3 || code === 0x1fc3 || code === 0x1ff3) {
    return String.fromCharCode(code + 9);
  }
  return ch;
}

export function toUpperInvariant(c: char): char {
  const code = charCodeAt(c, 0);
  if (code < 0x80) {
    return isAsciiLowerCode(code) ? String.fromCharCode(code - 32) : String.fromCharCode(code);
  }
  // .NET keeps the dotless i (U+0131) inchanged for the invariant culture
  if (code === 0x0131) return String.fromCharCode(code);
  const ch = c.length === 1 ? c : String.fromCharCode(code);
  return simpleCase(ch, code, ch.toUpperCase());
}

export function toLowerInvariant(c: char): char {
  const code = charCodeAt(c, 0);
  if (code < 0x80) {
    return isAsciiUpperCode(code) ? String.fromCharCode(code + 32) : String.fromCharCode(code);
  }
  // .NET keeps the dotted capital I (U+0130) inchanged for the invariant culture
  if (code === 0x0130) return String.fromCharCode(code);
  const ch = c.length === 1 ? c : String.fromCharCode(code);
  return simpleCase(ch, code, ch.toLowerCase());
}

export function toUpperOrdinal(c: char): char {
  const code = charCodeAt(c, 0);
  if (code < 0x80) {
    return isAsciiLowerCode(code) ? String.fromCharCode(code - 32) : String.fromCharCode(code);
  }
  // Ordinal conversion uses simple case mappings only, so long s (U+017F)
  // and dotless i (U+0131) stay unchanged
  if (code === 0x0131 || code === 0x017F) return String.fromCharCode(code);
  const ch = c.length === 1 ? c : String.fromCharCode(code);
  return simpleCase(ch, code, ch.toUpperCase());
}

export function toLowerOrdinal(c: char): char {
  const code = charCodeAt(c, 0);
  if (code < 0x80) {
    return isAsciiUpperCode(code) ? String.fromCharCode(code + 32) : String.fromCharCode(code);
  }
  // Ordinal conversion uses simple case mappings only, so dotted capital I
  // (U+0130), Kelvin sign (U+212A) and Angstrom sign (U+212B) stay unchanged
  if (code === 0x0130 || code === 0x212A || code === 0x212B) return String.fromCharCode(code);
  const ch = c.length === 1 ? c : String.fromCharCode(code);
  return simpleCase(ch, code, ch.toLowerCase());
}

export function toUpper(c: char): char {
  if (isTurkishOrAzeri) {
    const code = charCodeAt(c, 0);
    if (code === 0x0069) return "\u0130"; // i -> İ in Turkish/Azeri
    if (code === 0x0131) return "\u0049"; // ı -> I in Turkish/Azeri
  }
  return toUpperInvariant(c);
}

export function toLower(c: char): char {
  if (isTurkishOrAzeri) {
    const code = charCodeAt(c, 0);
    if (code === 0x0049) return "\u0131"; // I -> ı in Turkish/Azeri
    if (code === 0x0130) return "\u0069"; // İ -> i in Turkish/Azeri
  }
  return toLowerInvariant(c);
}

// Parsing
export function parse(input: string): char {
  if (input == null) throw new Exception("Value cannot be null.");
  if (input.length !== 1) throw new Exception("String must be exactly one character long.");
  return input;
}

export function tryParse(input: string, out: FSharpRef<char>): boolean {
  if (input != null && input.length === 1) {
    out.contents = input;
    return true;
  }
  return false;
}
