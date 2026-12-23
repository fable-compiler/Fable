import { FSharpRef } from "./Types.ts";
import { ArgumentNullException_$ctor_Z721C83C5, FormatException_$ctor_Z721C83C5 } from "./System.ts";
import { NumberStyles, splitNumber } from "./NumberStyles.ts";

// .NET's NaN and infinity symbols, ignoring case, allowing a sign and trimmed like String.Trim
const symbolRegex = /^[\t-\r \u0085\u00a0\u1680\u2000-\u200a\u2028\u2029\u202f\u205f\u3000]*(?:[+-]?nan|([+-]?)infinity)[\t-\r \u0085\u00a0\u1680\u2000-\u200a\u2028\u2029\u202f\u205f\u3000]*$/i;

const defaultStyle = NumberStyles.Float | NumberStyles.AllowThousands;

const plainDecimalStyles = NumberStyles.AllowLeadingSign | NumberStyles.AllowDecimalPoint;

const charPlus = 43;
const charMinus = 45;
const charDot = 46;
const charZero = 48;
const charNine = 57;
const charLowerB = 98;
const charLowerE = 101;
const charLowerO = 111;
const charLowerX = 120;

// Each power is exact, so multiplying or dividing an integer below 2^53 by one of them rounds once, like .NET
const exactPowersOf10 = [1, 1e1, 1e2, 1e3, 1e4, 1e5, 1e6, 1e7, 1e8, 1e9, 1e10, 1e11, 1e12, 1e13, 1e14, 1e15, 1e16, 1e17, 1e18, 1e19, 1e20, 1e21, 1e22];

const maxExactDigits = 15;

function isDigit(c: number): boolean {
  return c >= charZero && c <= charNine;
}

// Number() also reads white space, Infinity and the 0x, 0b and 0o prefixes
function parseDecimalWithNumber(str: string): number {
  const value = Number(str);
  if (Number.isNaN(value)) {
    return NaN;
  }
  const first = str.charCodeAt(0);
  const last = str.charCodeAt(str.length - 1);
  const second = str.charCodeAt(1) | 32;
  return (isDigit(first) || first === charPlus || first === charMinus || first === charDot)
    && (isDigit(last) || last === charDot)
    && second !== charLowerX && second !== charLowerB && second !== charLowerO
    ? value
    : NaN;
}

function parseDecimal(str: string, allowExponent: boolean): number {
  const len = str.length;
  let i = 0;
  let c = str.charCodeAt(0);
  const negative = c === charMinus;
  if (negative || c === charPlus) {
    c = str.charCodeAt(++i);
  }
  let mantissa = 0;
  let digits = 0;
  let scale = 0;
  while (isDigit(c)) {
    mantissa = mantissa * 10 + (c - charZero);
    digits++;
    c = str.charCodeAt(++i);
  }
  if (c === charDot) {
    c = str.charCodeAt(++i);
    while (isDigit(c)) {
      mantissa = mantissa * 10 + (c - charZero);
      digits++;
      scale--;
      c = str.charCodeAt(++i);
    }
  }
  if (digits === 0) {
    return NaN;
  }
  if (allowExponent && (c | 32) === charLowerE) {
    c = str.charCodeAt(++i);
    const negativeExponent = c === charMinus;
    if (negativeExponent || c === charPlus) {
      c = str.charCodeAt(++i);
    }
    let exponent = 0;
    let exponentDigits = 0;
    while (isDigit(c)) {
      exponent = exponent * 10 + (c - charZero);
      exponentDigits++;
      c = str.charCodeAt(++i);
    }
    if (exponentDigits === 0) {
      return NaN;
    }
    scale += negativeExponent ? -exponent : exponent;
  }
  if (i !== len) {
    return NaN;
  }
  if (digits <= maxExactDigits && scale >= -22 && scale <= 22) {
    const value = scale < 0 ? mantissa / exactPowersOf10[-scale] : mantissa * exactPowersOf10[scale];
    return negative ? -value : value;
  }
  return Number(str);
}

function parsePlainDecimal(str: string, style: number): number {
  if ((style & (plainDecimalStyles | NumberStyles.AllowHexSpecifier)) !== plainDecimalStyles) {
    return NaN;
  }
  if (typeof str !== "string") {
    return NaN;
  }
  const allowExponent = (style & NumberStyles.AllowExponent) !== 0;
  return allowExponent && str.length > maxExactDigits + 1 ? parseDecimalWithNumber(str) : parseDecimal(str, allowExponent);
}

function parseWithStyle(str: string, style: number): number | undefined {
  const plain = parsePlainDecimal(str, style);
  if (!Number.isNaN(plain)) {
    return plain;
  }
  const parts = splitNumber(str, style);
  if (parts !== undefined) {
    const value = Number.parseFloat(parts.digits);
    return parts.negative ? -value : value;
  }
  const symbol = symbolRegex.exec(str);
  if (symbol != null) {
    return symbol[1] == null ? NaN : symbol[1] === "-" ? -Infinity : Infinity;
  }
  return undefined;
}

export function tryParse(str: string, style: number, defValue: FSharpRef<number>): boolean {
  if (str != null) {
    const value = parseWithStyle(str, style);
    if (value !== undefined) {
      defValue.contents = value;
      return true;
    }
  }
  defValue.contents = 0;
  return false;
}

export function parse(str: string, style: number = defaultStyle): number {
  if (str == null) {
    throw ArgumentNullException_$ctor_Z721C83C5("s");
  }
  const value = parseWithStyle(str, style);
  if (value === undefined) {
    throw FormatException_$ctor_Z721C83C5(`The input string '${str}' was not in a correct format.`);
  }
  return value;
}

export function tryParseSingle(str: string, style: number, defValue: FSharpRef<number>): boolean {
  if (tryParse(str, style, defValue)) {
    defValue.contents = Math.fround(defValue.contents);
    return true;
  }
  return false;
}

export function parseSingle(str: string, style?: number): number {
  return Math.fround(parse(str, style));
}

export function parseIgnoringUnderscores(str: string): number {
  const plain = parsePlainDecimal(str, NumberStyles.Float);
  return !Number.isNaN(plain) ? plain : parse(str == null || (typeof str === "string" && !str.includes("_")) ? str : str.replace(/_/g, ""), NumberStyles.Float);
}

// JS Number.isFinite function evals false for NaN
export function isPositiveInfinity(x: number) {
  return x === Number.POSITIVE_INFINITY;
}

export function isNegativeInfinity(x: number) {
  return x === Number.NEGATIVE_INFINITY;
}

export function isInfinity(x: number) {
  return x === Number.POSITIVE_INFINITY || x === Number.NEGATIVE_INFINITY;
}

export function max(x: number, y: number): number {
  return Math.max(x, y);
}

export function min(x: number, y: number): number {
  return Math.min(x, y);
}

export function maxMagnitude(x: number, y: number): number {
  if (Number.isNaN(x) || Number.isNaN(y)) { return NaN; }
  return Math.abs(x) > Math.abs(y) ? x : y;
}

export function minMagnitude(x: number, y: number): number {
  if (Number.isNaN(x) || Number.isNaN(y)) { return NaN; }
  return Math.abs(x) < Math.abs(y) ? x : y;
}

export function clamp(x: number, min: number, max: number): number {
  return x < min ? min : x > max ? max : x;
}
