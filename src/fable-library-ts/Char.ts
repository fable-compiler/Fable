import { Exception } from "./Util.ts";
import {
  getCodePointCategory,
  isLowercase,
  isUppercase,
  isWhitespace,
  UnicodeCategory,
} from "./Unicode.ts";

export { getCodePointCategory, UnicodeCategory };

export type char = string;

function charCodeAt(s: string, index: number): number {
  if (index >= 0 && index < s.length) {
    return s.charCodeAt(index);
  }
  throw new Exception("Index out of range.");
}

// Cold path for surrogate pair decoding so callers stay small enough for V8 inlining
function decodeSurrogatePair(s: string, index: number, c0: number): number {
  if (c0 <= 0xdbff && index + 1 < s.length) {
    const c1 = s.charCodeAt(index + 1);
    if (c1 >= 0xdc00 && c1 <= 0xdfff) {
      return ((c0 - 0xd800) << 10) + (c1 - 0xdc00) + 0x10000;
    }
  }
  return c0;
}

// Fast-path category lookup directly from (s, index) without surrogate decoding for BMP
function getCategoryAt(s: string, index: number): UnicodeCategory {
  if (index < 0 || index >= s.length) {
    throw new Exception("Index out of range.");
  }
  const c0 = s.charCodeAt(index);
  return getCodePointCategory(
    c0 < 0xd800 || c0 > 0xdfff ? c0 : decodeSurrogatePair(s, index, c0),
  );
}

// Category predicate helpers (shared between Code and At variants)
const isControlCat = (cat: UnicodeCategory) =>
  cat === UnicodeCategory.Control;

const isDigitCat = (cat: UnicodeCategory) =>
  cat === UnicodeCategory.DecimalDigitNumber;

const isLetterCat = (cat: UnicodeCategory) =>
  cat >= UnicodeCategory.UppercaseLetter && cat <= UnicodeCategory.OtherLetter;

const isLetterOrDigitCat = (cat: UnicodeCategory) =>
  (cat >= UnicodeCategory.UppercaseLetter &&
    cat <= UnicodeCategory.OtherLetter) ||
  cat === UnicodeCategory.DecimalDigitNumber;

const isNumberCat = (cat: UnicodeCategory) =>
  cat >= UnicodeCategory.DecimalDigitNumber &&
  cat <= UnicodeCategory.OtherNumber;

const isPunctuationCat = (cat: UnicodeCategory) =>
  cat >= UnicodeCategory.ConnectorPunctuation &&
  cat <= UnicodeCategory.OtherPunctuation;

const isSeparatorCat = (cat: UnicodeCategory) =>
  cat >= UnicodeCategory.SpaceSeparator &&
  cat <= UnicodeCategory.ParagraphSeparator;

const isSymbolCat = (cat: UnicodeCategory) =>
  cat >= UnicodeCategory.MathSymbol && cat <= UnicodeCategory.OtherSymbol;

// Single-arg exports
export const getUnicodeCategory = (s: string) => getCategoryAt(s, 0);
export const isControl = (s: string) => isControl2(s, 0);
export const isDigit = (s: string) => isDigit2(s, 0);
export const isLetter = (s: string) => isLetter2(s, 0);
export const isLetterOrDigit = (s: string) => isLetterOrDigit2(s, 0);
export const isUpper = (s: string) => isUpper2(s, 0);
export const isLower = (s: string) => isLower2(s, 0);
export const isNumber = (s: string) => isNumber2(s, 0);
export const isPunctuation = (s: string) => isPunctuation2(s, 0);
export const isSeparator = (s: string) => isSeparator2(s, 0);
export const isSymbol = (s: string) => isSymbol2(s, 0);
export const isWhiteSpace = (s: string) => isWhiteSpace2(s, 0);
export const isHighSurrogate = (s: string) => isHighSurrogate2(s, 0);
export const isLowSurrogate = (s: string) => isLowSurrogate2(s, 0);
export const isSurrogate = (s: string) => isSurrogate2(s, 0);

// Indexed string exports
export const getUnicodeCategory2 = getCategoryAt;

export function isControl2(s: string, index: number) {
  return isControlCat(getCategoryAt(s, index));
}

export function isDigit2(s: string, index: number) {
  return isDigitCat(getCategoryAt(s, index));
}

export function isLetter2(s: string, index: number) {
  return isLetterCat(getCategoryAt(s, index));
}

export function isLetterOrDigit2(s: string, index: number) {
  return isLetterOrDigitCat(getCategoryAt(s, index));
}

export function isUpper2(s: string, index: number) {
  const c0 = charCodeAt(s, index);
  return isUppercase(
    c0 < 0xd800 || c0 > 0xdfff ? c0 : decodeSurrogatePair(s, index, c0),
  );
}

export function isLower2(s: string, index: number) {
  const c0 = charCodeAt(s, index);
  return isLowercase(
    c0 < 0xd800 || c0 > 0xdfff ? c0 : decodeSurrogatePair(s, index, c0),
  );
}

export function isNumber2(s: string, index: number) {
  return isNumberCat(getCategoryAt(s, index));
}

export function isPunctuation2(s: string, index: number) {
  return isPunctuationCat(getCategoryAt(s, index));
}

export function isSeparator2(s: string, index: number) {
  return isSeparatorCat(getCategoryAt(s, index));
}

export function isSymbol2(s: string, index: number) {
  return isSymbolCat(getCategoryAt(s, index));
}

export function isWhiteSpace2(s: string, index: number) {
  const c0 = charCodeAt(s, index);
  // All Unicode whitespace characters are in the BMP (no surrogates are whitespace)
  return isWhitespace(c0);
}

// Code point exports
export function isControlCode(cp: number) {
  return isControlCat(getCodePointCategory(cp));
}

export function isDigitCode(cp: number) {
  return isDigitCat(getCodePointCategory(cp));
}

export function isLetterCode(cp: number) {
  return isLetterCat(getCodePointCategory(cp));
}

export function isLetterOrDigitCode(cp: number) {
  return isLetterOrDigitCat(getCodePointCategory(cp));
}

export function isUpperCode(cp: number) {
  return isUppercase(cp);
}

export function isLowerCode(cp: number) {
  return isLowercase(cp);
}

export function isNumberCode(cp: number) {
  return isNumberCat(getCodePointCategory(cp));
}

export function isPunctuationCode(cp: number) {
  return isPunctuationCat(getCodePointCategory(cp));
}

export function isSeparatorCode(cp: number) {
  return isSeparatorCat(getCodePointCategory(cp));
}

export function isSymbolCode(cp: number) {
  return isSymbolCat(getCodePointCategory(cp));
}

export function isWhiteSpaceCode(cp: number) {
  return isWhitespace(cp);
}

// Surrogate helpers
export function isHighSurrogate2(s: string, index: number) {
  const cp = charCodeAt(s, index);
  return cp >= 0xd800 && cp <= 0xdbff;
}

export function isLowSurrogate2(s: string, index: number) {
  const cp = charCodeAt(s, index);
  return cp >= 0xdc00 && cp <= 0xdfff;
}

export function isSurrogate2(s: string, index: number) {
  const cp = charCodeAt(s, index);
  return cp >= 0xd800 && cp <= 0xdfff;
}

export function isSurrogatePair(s: string, index: string | number) {
  if (typeof index === "number") {
    if (index < 0 || index >= s.length) {
      throw new Exception("Index out of range.");
    }
    const c0 = s.charCodeAt(index);
    const c1 = s.charCodeAt(index + 1);
    return c0 >= 0xd800 && c0 <= 0xdbff && c1 >= 0xdc00 && c1 <= 0xdfff;
  }
  return isHighSurrogate(s) && isLowSurrogate(index);
}

// Cache the resolved host locale once to avoid repeated Intl environment lookups
const defaultLocale = new Intl.Collator().resolvedOptions().locale;
const isTurkishOrAzeri = defaultLocale.startsWith("tr") || defaultLocale.startsWith("az");
const hasLocaleCaseRules = isTurkishOrAzeri || defaultLocale.startsWith("lt");

const mapLocaleUpper = hasLocaleCaseRules
  ? (c: string) => c.toLocaleUpperCase(defaultLocale)
  : (c: string) => c.toUpperCase();

const mapLocaleLower = hasLocaleCaseRules
  ? (c: string) => c.toLocaleLowerCase(defaultLocale)
  : (c: string) => c.toLowerCase();

// .NET maps a char with simple case mapping: the result is always one char.
// JS applies the full mapping, which turns some chars into two or three
// (ß -> SS, ŉ -> ʼN, ᾀ -> ἈΙ, İ -> i̇). For those, keep the char as is,
// except the Greek letters with ypogegrammeni, whose simple uppercase is
// the titlecase letter with prosgegrammeni (ᾀ -> ᾈ, ᾳ -> ᾼ).
function simpleCase(c: string, mapped: string): string {
  if (mapped.length === 1 || c.length !== 1) {
    return mapped;
  }
  const code = c.charCodeAt(0);
  if (code >= 0x1f80 && code <= 0x1faf && (code & 0xf) < 8) {
    return String.fromCharCode(code + 8);
  }
  if (code === 0x1fb3 || code === 0x1fc3 || code === 0x1ff3) {
    return String.fromCharCode(code + 9);
  }
  return c;
}

export function toUpper(c: string) {
  if (c.length === 1) {
    const code = c.charCodeAt(0);
    if (code < 0x80) {
      if (code >= 0x61 && code <= 0x7a) {
        if (code === 0x69 && isTurkishOrAzeri) {
          return "\u0130"; // İ
        }
        return String.fromCharCode(code - 32);
      }
      return c;
    }
  }
  return simpleCase(c, mapLocaleUpper(c));
}

export function toUpperInvariant(c: string) {
  if (c.length === 1) {
    const code = c.charCodeAt(0);
    if (code < 0x80) {
      return code >= 0x61 && code <= 0x7a ? String.fromCharCode(code - 32) : c;
    }
    // .NET keeps the dotless i (U+0131) under the invariant culture
    if (code === 0x0131) {
      return c;
    }
  }
  return simpleCase(c, c.toUpperCase());
}

export function toLower(c: string) {
  if (c.length === 1) {
    const code = c.charCodeAt(0);
    if (code < 0x80) {
      if (code >= 0x41 && code <= 0x5a) {
        if (code === 0x49 && isTurkishOrAzeri) {
          return "\u0131"; // ı
        }
        return String.fromCharCode(code + 32);
      }
      return c;
    }
  }
  return simpleCase(c, mapLocaleLower(c));
}

export function toLowerInvariant(c: string) {
  if (c.length === 1) {
    const code = c.charCodeAt(0);
    if (code < 0x80) {
      return code >= 0x41 && code <= 0x5a ? String.fromCharCode(code + 32) : c;
    }
  }
  return simpleCase(c, c.toLowerCase());
}

export function parse(input: string) {
  if (input.length === 1) {
    return input;
  }
  throw new Exception("String must be exactly one character long.");
}
