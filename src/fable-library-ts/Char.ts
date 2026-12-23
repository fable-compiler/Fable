import { Exception } from "./Util.ts";

export type char = string;

export const UnicodeCategory = {
  UppercaseLetter: 0,
  LowercaseLetter: 1,
  TitlecaseLetter: 2,
  ModifierLetter: 3,
  OtherLetter: 4,
  NonSpacingMark: 5,
  SpacingCombiningMark: 6,
  EnclosingMark: 7,
  DecimalDigitNumber: 8,
  LetterNumber: 9,
  OtherNumber: 10,
  SpaceSeparator: 11,
  LineSeparator: 12,
  ParagraphSeparator: 13,
  Control: 14,
  Format: 15,
  Surrogate: 16,
  PrivateUse: 17,
  ConnectorPunctuation: 18,
  DashPunctuation: 19,
  OpenPunctuation: 20,
  ClosePunctuation: 21,
  InitialQuotePunctuation: 22,
  FinalQuotePunctuation: 23,
  OtherPunctuation: 24,
  MathSymbol: 25,
  CurrencySymbol: 26,
  ModifierSymbol: 27,
  OtherSymbol: 28,
  OtherNotAssigned: 29,
} as const;

export type UnicodeCategory = typeof UnicodeCategory[keyof typeof UnicodeCategory];

// Unicode categories in the order of the UnicodeCategory values, without OtherNotAssigned: findCategory returns the index of the group that matched
const categoryNames = "Lu Ll Lt Lm Lo Mn Mc Me Nd Nl No Zs Zl Zp Cc Cf Cs Co Pc Pd Ps Pe Pi Pf Po Sm Sc Sk So";

const astralStart = 0x10000;

// Category of each code point below astralStart, or notComputed
let bmpCategories: Uint8Array | undefined;

// Category of each code point from astralStart, at index cp - astralStart
const astralCategories: UnicodeCategory[] = [];

// Value of bmpCategories for a code point whose category is not computed yet
const notComputed = 255;

let categoryRegex: RegExp | undefined;

// Engines parse a regex literal with \p when the module loads, which is slow
const regexes: { [charClass: string]: RegExp } = {};

const isAscii = (cp: number) => cp < 0x80;
const isAsciiDigit = (cp: number) => cp >= 0x30 && cp <= 0x39;
const isAsciiUpper = (cp: number) => cp >= 0x41 && cp <= 0x5A;
const isAsciiLower = (cp: number) => cp >= 0x61 && cp <= 0x7A;
const isAsciiLetter = (cp: number) => isAsciiLower(cp | 0x20);

function matches(charClass: string, cp: number) {
  const regex = regexes[charClass] ??= new RegExp(charClass, "u");
  return regex.test(String.fromCodePoint(cp));
}

function charCodeAt(s: string, index: number) {
  if (index >= 0 && index < s.length) {
    return s.charCodeAt(index);
  } else {
    throw new Exception("Index out of range.");
  }
}

// Like .NET, a surrogate pair at the index is one code point
function codePointAt(s: string, index: number) {
  const cp = s.codePointAt(index);
  if (cp === undefined) {
    throw new Exception("Index out of range.");
  }
  return cp;
}

export const getUnicodeCategory = (s: string) => getUnicodeCategory2(s, 0);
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

export function getUnicodeCategory2(s: string, index: number): UnicodeCategory {
  const cp = codePointAt(s, index);
  if (cp >= astralStart) {
    return astralCategories[cp - astralStart] ??= findCategory(cp);
  }
  const categories = bmpCategories ??= new Uint8Array(astralStart).fill(notComputed);
  let category = categories[cp];
  if (category === notComputed) {
    category = categories[cp] = findCategory(cp);
  }
  return category as UnicodeCategory;
}

function findCategory(cp: number) {
  categoryRegex ??= new RegExp(categoryNames.replace(/\w+/g, "(\\p{$&})").replace(/ /g, "|"), "u");
  const groups = categoryRegex.exec(String.fromCodePoint(cp));
  return (groups ? groups.indexOf(groups[0], 1) - 1 : UnicodeCategory.OtherNotAssigned) as UnicodeCategory;
}

export function isControl2(s: string, index: number) {
  return isControlCode(codePointAt(s, index));
}

export function isDigit2(s: string, index: number) {
  return isDigitCode(codePointAt(s, index));
}

export function isLetter2(s: string, index: number) {
  return isLetterCode(codePointAt(s, index));
}

export function isLetterOrDigit2(s: string, index: number) {
  return isLetterOrDigitCode(codePointAt(s, index));
}

export function isUpper2(s: string, index: number) {
  return isUpperCode(codePointAt(s, index));
}

export function isLower2(s: string, index: number) {
  return isLowerCode(codePointAt(s, index));
}

export function isNumber2(s: string, index: number) {
  return isNumberCode(codePointAt(s, index));
}

export function isPunctuation2(s: string, index: number) {
  return isPunctuationCode(codePointAt(s, index));
}

export function isSeparator2(s: string, index: number) {
  return isSeparatorCode(codePointAt(s, index));
}

export function isSymbol2(s: string, index: number) {
  return isSymbolCode(codePointAt(s, index));
}

export function isWhiteSpace2(s: string, index: number) {
  return isWhiteSpaceCode(codePointAt(s, index));
}

export function isControlCode(cp: number) {
  return cp < 0x20 || (cp >= 0x7F && cp < 0xA0);
}

export function isDigitCode(cp: number) {
  return isAscii(cp) ? isAsciiDigit(cp) : matches("\\p{Nd}", cp);
}

export function isLetterCode(cp: number) {
  return isAscii(cp) ? isAsciiLetter(cp) : matches("\\p{L}", cp);
}

export function isLetterOrDigitCode(cp: number) {
  return isAscii(cp) ? isAsciiLetter(cp) || isAsciiDigit(cp) : matches("[\\p{L}\\p{Nd}]", cp);
}

export function isUpperCode(cp: number) {
  return isAscii(cp) ? isAsciiUpper(cp) : matches("\\p{Lu}", cp);
}

export function isLowerCode(cp: number) {
  return isAscii(cp) ? isAsciiLower(cp) : matches("\\p{Ll}", cp);
}

export function isNumberCode(cp: number) {
  return isAscii(cp) ? isAsciiDigit(cp) : matches("\\p{N}", cp);
}

export function isPunctuationCode(cp: number) {
  return matches("\\p{P}", cp);
}

export function isSeparatorCode(cp: number) {
  return isAscii(cp) ? cp === 0x20 : matches("\\p{Z}", cp);
}

export function isSymbolCode(cp: number) {
  return matches("\\p{S}", cp);
}

export function isWhiteSpaceCode(cp: number) {
  return isAscii(cp) ? cp === 0x20 || (cp >= 0x09 && cp <= 0x0D) : matches("\\p{White_Space}", cp);
}

export function isHighSurrogate2(s: string, index: number) {
  const cp = charCodeAt(s, index);
  return (0xD800 <= cp && cp <= 0xDBFF);
}

export function isLowSurrogate2(s: string, index: number) {
  const cp = charCodeAt(s, index);
  return (0xDC00 <= cp && cp <= 0xDFFF);
}

export function isSurrogate2(s: string, index: number) {
  const cp = charCodeAt(s, index);
  return (0xD800 <= cp && cp <= 0xDFFF);
}

export function isSurrogatePair(s: string, index: string | number) {
  return typeof index === "number"
    ? isHighSurrogate2(s, index) && isLowSurrogate2(s, index + 1)
    : isHighSurrogate(s) && isLowSurrogate(index);
}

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
  return simpleCase(c, c.toLocaleUpperCase());
}

export function toUpperInvariant(c: string) {
  // .NET keeps the dotless i (U+0131) under the invariant culture
  return c === "ı" ? c : simpleCase(c, c.toUpperCase());
}

export function toLower(c: string) {
  return simpleCase(c, c.toLocaleLowerCase());
}

export function toLowerInvariant(c: string) {
  return simpleCase(c, c.toLowerCase());
}

export function parse(input: string) {
  if (input.length === 1) {
    return input[0];
  } else {
    throw new Exception("String must be exactly one character long.");
  }
}
