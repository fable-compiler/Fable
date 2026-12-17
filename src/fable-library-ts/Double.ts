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

// Returns NaN unless the string is an optional sign, digits and at most one decimal point, which JS reads like .NET
function parsePlainDecimal(str: string, style: number): number {
  if ((style & (plainDecimalStyles | NumberStyles.AllowHexSpecifier)) !== plainDecimalStyles) {
    return NaN;
  }
  if (typeof str !== "string") {
    return NaN;
  }
  const len = str.length;
  const first = str.charCodeAt(0);
  let digits = 0;
  let points = 0;
  const signed = first === charPlus || first === charMinus;
  for (let i = signed ? 1 : 0; i < len; i++) {
    const c = str.charCodeAt(i);
    if (c >= charZero && c <= charNine) {
      digits++;
    } else if (c === charDot && points === 0) {
      points = 1;
    } else {
      return NaN;
    }
  }
  return digits > 0 ? Number(str) : NaN;
}

export function tryParse(str: string, style: number, defValue: FSharpRef<number>): boolean {
  if (str != null) {
    const plain = parsePlainDecimal(str, style);
    if (!Number.isNaN(plain)) {
      defValue.contents = plain;
      return true;
    }
    const parts = splitNumber(str, style);
    if (parts !== undefined) {
      const value = Number.parseFloat(parts.digits);
      defValue.contents = parts.negative ? -value : value;
      return true;
    }
    const symbol = symbolRegex.exec(str);
    if (symbol != null) {
      defValue.contents = symbol[1] == null ? NaN : symbol[1] === "-" ? -Infinity : Infinity;
      return true;
    }
  }
  defValue.contents = 0;
  return false;
}

export function parse(str: string, style: number = defaultStyle): number {
  if (str != null) {
    const plain = parsePlainDecimal(str, style);
    if (!Number.isNaN(plain)) {
      return plain;
    }
  }
  const defValue = new FSharpRef(0);
  if (tryParse(str, style, defValue)) {
    return defValue.contents;
  } else if (str == null) {
    throw ArgumentNullException_$ctor_Z721C83C5("s");
  } else {
    throw FormatException_$ctor_Z721C83C5(`The input string '${str}' was not in a correct format.`);
  }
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
  return parse(str == null || (typeof str === "string" && !str.includes("_")) ? str : str.replace(/_/g, ""), NumberStyles.Float);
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
