import { toString as dateToString, toStringDefault as dateToStringDefault } from "./Date.ts";
import { compare as numericCompare, divide, hasShortBinaryFraction, isNumeric, isIntegral, multiply, Numeric, toExponential, toExponentialHalfEven, toFixed, toFixedHalfEven, toHex, toPrecisionHalfEven, toRadix } from "./Numeric.ts";
import { escape } from "./RegExp.ts";
import { ArgumentException_$ctor_Z384F8060, ArgumentNullException_$ctor_Z721C83C5, ArgumentOutOfRangeException_$ctor_Z384F8060, ArgumentOutOfRangeException_$ctor_Z721C83C5, FormatException_$ctor_Z721C83C5 } from "./System.ts";
import { toString } from "./Types.ts";
import { Exception } from "./Util.ts";

// Temporal date/time values (only present under --test:js-temporal) are not JS Dates. To avoid
// importing the side-effecting Temporal runtime modules into this core file — which would pull
// them into every bundle — they advertise a .NET-style formatter through this well-known symbol,
// attached to their prototype when (and only when) those modules are loaded.
const dateTimeFormattableSymbol = Symbol.for("Fable.DateTimeFormattable");

function isNetDateFormattable(rep: any): boolean {
  return rep != null && typeof rep[dateTimeFormattableSymbol] === "function";
}

function formatDateLike(rep: any, format: string | undefined): string {
  return rep instanceof Date ? dateToString(rep, format) : rep[dateTimeFormattableSymbol](format);
}

const fsFormatRegExp = /(^|[^%])%([0+\- ]*)(\*|\d+)?(?:\.(\d+))?(\w)/g;
const interpolateRegExp = /(?:(^|[^%])%([0+\- ]*)(\d+)?(?:\.(\d+))?(\w))?%P\(\)/g;
const formatRegExp = /\{\{|\}\}|\{(\d+)(,-?\d+)?(?:\:([a-zA-Z])(\d{0,2})|\:(.+?))?\}/g;

function isLessThan(x: Numeric, y: number) {
  return numericCompare(x, y) < 0;
}

export const StringComparison = {
  CurrentCulture: 0,
  CurrentCultureIgnoreCase: 1,
  InvariantCulture: 2,
  InvariantCultureIgnoreCase: 3,
  Ordinal: 4,
  OrdinalIgnoreCase: 5,
} as const;

export type StringComparison = typeof StringComparison[keyof typeof StringComparison];

function cmp(x: string, y: string, ic: boolean | StringComparison) {
  function isIgnoreCase(i: boolean | StringComparison) {
    return i === true ||
      i === StringComparison.CurrentCultureIgnoreCase ||
      i === StringComparison.InvariantCultureIgnoreCase ||
      i === StringComparison.OrdinalIgnoreCase;
  }
  function isOrdinal(i: boolean | StringComparison) {
    return i === StringComparison.Ordinal ||
      i === StringComparison.OrdinalIgnoreCase;
  }
  if (x == null) { return y == null ? 0 : -1; }
  if (y == null) { return 1; } // everything is bigger than null

  if (isOrdinal(ic)) {
    if (isIgnoreCase(ic)) { x = ordinalUpper(x); y = ordinalUpper(y); }
    return (x === y) ? 0 : (x < y ? -1 : 1);
  } else if (isIgnoreCase(ic)) {
    return x.localeCompare(y, undefined, { sensitivity: "accent" });
  } else {
    return x.localeCompare(y);
  }
}

// .NET OrdinalIgnoreCase maps each code point to its simple uppercase and leaves U+0131 and U+017F unchanged.
function ordinalUpper(str: string) {
  if (/^[\x00-\x7F]*$/.test(str)) {
    return str.toUpperCase();
  }
  let res = "";
  for (const ch of str) {
    if (ch === "ı" || ch === "ſ") {
      res += ch;
      continue;
    }
    const upper = ch.toUpperCase();
    if ([...upper].length === 1) {
      res += upper;
      continue;
    }
    const lower = ch.toLowerCase();
    res += [...lower].length === 1 ? lower : ch;
  }
  return res;
}

export function compare(...args: any[]): number {
  switch (args.length) {
    case 2: return cmp(args[0], args[1], false);
    case 3: return cmp(args[0], args[1], args[2]);
    case 4: return cmp(args[0], args[1], args[2] === true);
    case 5: return cmp(args[0].slice(args[1], args[1] + args[4]), args[2].slice(args[3], args[3] + args[4]), false);
    case 6: return cmp(args[0].slice(args[1], args[1] + args[4]), args[2].slice(args[3], args[3] + args[4]), args[5]);
    case 7: return cmp(args[0].slice(args[1], args[1] + args[4]), args[2].slice(args[3], args[3] + args[4]), args[5] === true);
    default: throw new Exception("String.compare: Unsupported number of parameters");
  }
}

export function compareOrdinal(x: string, y: string) {
  return cmp(x, y, StringComparison.Ordinal);
}

export function compareTo(x: string, y: string) {
  return cmp(x, y, StringComparison.CurrentCulture);
}

export function startsWith(str: string, pattern: string, ic: boolean | StringComparison) {
  if (ic === StringComparison.Ordinal) { // to avoid substring allocation
    return str.startsWith(pattern);
  }
  if (str.length >= pattern.length) {
    return cmp(str.slice(0, pattern.length), pattern, ic) === 0;
  }
  return false;
}

export function endsWith(str: string, pattern: string, ic: boolean | StringComparison) {
  if (ic === StringComparison.Ordinal) { // to avoid substring allocation
    return str.endsWith(pattern);
  }
  if (str.length >= pattern.length) {
    return cmp(str.slice(str.length - pattern.length), pattern, ic) === 0;
  }
  return false;
}

export function contains(str: string, pattern: string, ic: boolean | StringComparison) {
  if (ic === StringComparison.Ordinal) { // fast path
    return str.includes(pattern);
  }
  const len = pattern.length;
  for (let i = 0; i <= str.length - len; i++) {
    if (cmp(str.slice(i, i + len), pattern, ic) === 0) {
      return true;
    }
  }
  return false;
}

export function indexOf(str: string, searchValue: string, comparison: boolean | StringComparison, startIndex: number = 0): number {
  if (comparison === StringComparison.Ordinal) { // fast path
    return str.indexOf(searchValue, startIndex);
  }
  const len = searchValue.length;
  for (let i = Math.max(startIndex, 0); i <= str.length - len; i++) {
    if (cmp(str.slice(i, i + len), searchValue, comparison) === 0) {
      return i;
    }
  }
  return -1;
}

export function lastIndexOf(str: string, searchValue: string, comparison: StringComparison, startIndex: number = str.length - 1): number {
  if (comparison === StringComparison.Ordinal) { // fast path
    return str.lastIndexOf(searchValue, startIndex);
  }
  const len = searchValue.length;
  for (let i = Math.min(startIndex, str.length - len); i >= 0; i--) {
    if (cmp(str.slice(i, i + len), searchValue, comparison) === 0) {
      return i;
    }
  }
  return -1;
}

export function indexOfAny(str: string, anyOf: string[], ...args: number[]) {
  if (str == null || str === "") {
    return -1;
  }
  const startIndex = (args.length > 0) ? args[0] : 0;
  if (startIndex < 0) {
    throw new Exception("Start index cannot be negative");
  }
  const length = (args.length > 1) ? args[1] : str.length - startIndex;
  if (length < 0) {
    throw new Exception("Length cannot be negative");
  }
  if (startIndex + length > str.length) {
    throw new Exception("Invalid startIndex and length");
  }
  const endIndex = startIndex + length
  const anyOfAsStr = "".concat.apply("", anyOf);
  for (let i = startIndex; i < endIndex; i++) {
    if (anyOfAsStr.indexOf(str[i]) > -1) {
      return i;
    }
  }
  return -1;
}

export type IPrintfFormatContinuation =
  (f: (x: string) => any) => any;

export interface IPrintfFormat {
  input: string;
  cont: IPrintfFormatContinuation;
}

// singles holds the indexes of the format specifiers that print a float32
export function printf(input: string, singles?: number[]): IPrintfFormat {
  return {
    input,
    cont: fsFormat(input, singles) as IPrintfFormatContinuation,
  };
}

export function interpolatedPrintf(input: string, text: string): IPrintfFormat {
  return {
    input,
    cont: (f: (x: string) => any) => f(text),
  };
}

export function interpolate(str: string, values: any[], singles?: number[]): string {
  let valIdx = 0;
  let strIdx = 0;
  let result = "";
  interpolateRegExp.lastIndex = 0;
  let match = interpolateRegExp.exec(str);
  while (match) {
    // The first group corresponds to the no-escape char (^|[^%]), the actual pattern starts in the next char
    // Note: we don't use negative lookbehind because some browsers don't support it yet
    const matchIndex = match.index + (match[1] || "").length;
    result += str.substring(strIdx, matchIndex).replace(/%%/g, "%");
    const [, , flags, padLength, precision, format] = match;
    // Save interpolateRegExp.lastIndex before running formatReplacement because the values
    // may also involve interpolation and make use of interpolateRegExp (see #3078)
    strIdx = interpolateRegExp.lastIndex;
    result += formatReplacement(values[valIdx], flags, padLength, precision, format, singles?.includes(valIdx));
    valIdx++;
    // Move interpolateRegExp.lastIndex one char behind to make sure we match the no-escape char next time
    interpolateRegExp.lastIndex = strIdx - 1;
    match = interpolateRegExp.exec(str);
  }
  result += str.substring(strIdx).replace(/%%/g, "%");
  return result;
}

function continuePrint(cont: (x: string) => any, arg: IPrintfFormat | string) {
  return typeof arg === "string" ? cont(arg) : arg.cont(cont);
}

export function toConsole(arg: IPrintfFormat | string) {
  // Don't remove the lambda here, see #1357
  return continuePrint((x: string) => console.log(x), arg);
}

export function toConsoleError(arg: IPrintfFormat | string) {
  return continuePrint((x: string) => console.error(x), arg);
}

export function toText(arg: IPrintfFormat | string) {
  return continuePrint((x: string) => x, arg);
}

export function toFail(arg: IPrintfFormat | string) {
  return continuePrint((x: string) => {
    throw new Exception(x);
  }, arg);
}

// FSharp.Core pads %e, %f, %g and %M with zeros on the right too, except an integer value in %g and %M
function canZeroPadRight(x: Numeric, format: string) {
  if (!/[efgEFGM]/.test(format) || typeof x === "number" && !Number.isFinite(x)) {
    return false;
  }
  const isInteger = typeof x === "number" ? Number.isInteger(x) : /^\d+(\.0*)?$/.test(String(x));
  return !(isInteger && /[gGM]/.test(format));
}

function formatReplacement(rep: any, flags: any, padLength: any, precision: any, format: any, isSingle = false) {
  let sign = "";
  let zeroPadRight = false;
  let isNaNOrInfinity = false;
  flags = flags || "";
  format = format || "";
  if (isNumeric(rep)) {
    const radix = format === "x" || format === "X" ? 16 : format === "o" ? 8 : 10;
    const isDouble = typeof rep === "number";
    isNaNOrInfinity = isDouble && !Number.isFinite(rep);
    let isNegative = radix === 10 && (isLessThan(rep, 0) || Object.is(rep, -0) && /[efg]/i.test(format));
    if (isNegative) {
      rep = multiply(rep, -1);
    }
    zeroPadRight = flags.indexOf("0") >= 0 && canZeroPadRight(rep, format);
    // Like FSharp.Core, the float formats have six digits by default and 99 at most
    precision = precision == null ? 6 : Math.min(parseInt(precision, 10), 99);
    switch (format) {
      case "f": case "F":
        rep = toFixedHalfEven(rep, precision);
        // .NET drops the sign of a decimal that rounds to zero
        isNegative = isNegative && (isDouble || /[1-9]/.test(rep));
        break;
      case "g": case "G":
        rep = formatGeneralNumeric(rep, format, precision, isSingle);
        break;
      case "e": case "E":
        rep = formatExponential(rep, format, precision);
        break;
      case "x": case "o":
        rep = toRadix(rep, radix);
        break;
      case "X":
        rep = toRadix(rep, radix).toUpperCase();
        break;
      case "":
      case "O":
        rep = typeof rep === "number" ? formatGeneral(rep, "R", null) : String(rep);
        break;
      default: // Aid
        rep = String(rep);
        break;
    }
    if (isNegative) {
      sign = "-";
    } else if (isNaNOrInfinity) {
      // FSharp.Core gives no sign prefix and no zero padding to NaN and Infinity
    } else if (flags.indexOf("+") >= 0) {
      sign = "+";
    } else if (flags.indexOf(" ") >= 0) {
      sign = " ";
    }
  } else if (rep instanceof Date || isNetDateFormattable(rep)) {
    rep = rep instanceof Date ? dateToStringDefault(rep) : rep[dateTimeFormattableSymbol]();
  } else if (format === "A" && rep === undefined) {
    rep = "()";
  } else if (format === "A" && typeof rep === "string") {
    rep = "\"" + rep + "\"";
  } else if (format === "s" && rep == null) {
    rep = "";
  } else {
    rep = toString(rep);
  }
  padLength = typeof padLength === "number" ? padLength : parseInt(padLength, 10);
  if (!isNaN(padLength)) {
    const zeroFlag = flags.indexOf("0") >= 0; // Use '0' for left padding
    const minusFlag = flags.indexOf("-") >= 0; // Right padding
    if (minusFlag) {
      rep = pad(sign + rep, padLength, zeroPadRight ? "0" : " ", true);
    } else if (zeroFlag && !isNaNOrInfinity) {
      rep = sign + pad(rep, padLength - sign.length, "0");
    } else {
      rep = pad(sign + rep, padLength, " ");
    }
  } else {
    rep = sign + rep;
  }
  return rep;
}

type FormatSpecifier = RegExpExecArray & { isSingle?: boolean };

function createPrinter(cont: (...args: any[]) => any, _strParts: string[], _matches: FormatSpecifier[], _result = "", padArg = -1) {
  return (...args: any[]) => {
    // Make copies of the values passed by reference because the function can be used multiple times
    let result = _result;
    const strParts = _strParts.slice();
    const matches = _matches.slice();
    // Fable omits a unit argument from the call
    for (const arg of args.length === 0 ? [undefined] : args) {
      const [, , flags, _padLength, precision, format] = matches[0];
      let padLength: any = _padLength;
      if (padArg >= 0) {
        padLength = padArg;
        padArg = -1;
      }
      else if (padLength === "*") {
        if (arg < 0) {
          throw new Exception("Non-negative number required");
        }
        padArg = arg;
        continue;
      }

      result += strParts[0];
      result += formatReplacement(arg, flags, padLength, precision, format, matches[0].isSingle);

      strParts.splice(0, 1);
      matches.splice(0, 1);
    }

    if (matches.length === 0) {
      result += strParts[0];
      return cont(result);
    } else {
      return createPrinter(cont, strParts, matches, result, padArg);
    }
  };
}

export function fsFormat(str: string, singles?: number[]) {
  return (cont: (...args: any[]) => any) => {
    fsFormatRegExp.lastIndex = 0;
    const strParts: string[] = [];
    const matches: FormatSpecifier[] = [];
    let strIdx = 0;
    let match: FormatSpecifier | null = fsFormatRegExp.exec(str);
    while (match) {
      match.isSingle = singles != null && singles.includes(matches.length);
      // The first group corresponds to the no-escape char (^|[^%]), the actual pattern starts in the next char
      // Note: we don't use negative lookbehind because some browsers don't support it yet
      const matchIndex = match.index + (match[1] || "").length;
      strParts.push(str.substring(strIdx, matchIndex).replace(/%%/g, "%"));
      matches.push(match)
      strIdx = fsFormatRegExp.lastIndex;
      // Likewise we need to move fsFormatRegExp.lastIndex one char behind to make sure we match the no-escape char next time
      fsFormatRegExp.lastIndex -= 1;
      match = fsFormatRegExp.exec(str);
    }
    if (strParts.length === 0) {
      return cont(str.replace(/%%/g, "%"));
    } else {
      strParts.push(str.substring(strIdx).replace(/%%/g, "%"))
      return createPrinter(cont, strParts, matches);
    }
  };
}

function splitIntAndDecimalPart(value: string) {
  let [repInt, repDecimal] = value.split(".");
  repDecimal === undefined && (repDecimal = "");
  return {
    integral: repInt,
    decimal: repDecimal
  }
}

// .NET rounds a percentage on the unscaled value, at precision + 2 decimals
function shiftPercent(value: string) {
  const sign = value.startsWith("-") ? "-" : "";
  const [integral, decimal = ""] = value.slice(sign.length).split(".");
  const shifted = (integral + decimal.slice(0, 2)).replace(/^0+(?=\d)/, "");
  return sign + shifted + (decimal.length > 2 ? "." + decimal.slice(2) : "");
}

function thousandSeparate(value: string) {
  return value.replace(/\B(?=(\d{3})+(?!\d))/g, ",");
}

function splitExponential(s: string): [string, number] {
  const eIdx = s.indexOf("e");
  return [s.slice(0, eIdx).replace(".", ""), Number(s.slice(eIdx + 1))];
}

const smallestNormalSingle = 1.1754943508222875e-38;
const singleContiguousIntegerLimit = 16777216;
const fixedNotationMin = 1e-4;
const fixedNotationLimitSingle = 1e9;
const fixedNotationLimitDouble = 1e17;

function roundTripsAsSingle(value: number, x: number): boolean {
  return Math.fround(value) === x;
}

// toExponential rounds a tie away from zero, .NET rounds it to even
function toExponentialRoundedTieToOdd(x: number, nearest: string, significantDigits: number): boolean {
  const lastDigitIsOdd = (nearest.charCodeAt(significantDigits) & 1) === 1;
  return lastDigitIsOdd && x.toExponential(significantDigits)[significantDigits + 1] === "5";
}

function nextDecimalUp(exponential: string): number {
  const [digits, exponent] = splitExponential(exponential);
  return Number((Number(digits) + 1) + "e" + (exponent - digits.length + 1));
}

function shortestSingleFast(x: number): number | undefined {
  if (x < smallestNormalSingle) {
    return undefined;
  }
  // A normal float32 has at most one decimal of 6 digits or less in its rounding interval
  const exponent = Math.floor(Math.log10(x)) - 5;
  const n = Math.round(x / 10 ** exponent);
  if (n <= 1000000) {
    const value = Number(n + "e" + exponent);
    if (roundTripsAsSingle(value, x)) {
      return value;
    }
  }
  for (let significantDigits = 6; significantDigits <= 9; significantDigits++) {
    const nearest = x.toExponential(significantDigits - 1);
    const value = Number(nearest);
    if (roundTripsAsSingle(value, x)) {
      if (significantDigits > 6 && toExponentialRoundedTieToOdd(x, nearest, significantDigits)) {
        return undefined;
      }
      return value;
    }
    // Below a power of 2 the rounding interval is half as wide as above it
    if (value < x) {
      const up = nextDecimalUp(nearest);
      if (roundTripsAsSingle(up, x)) {
        return up;
      }
    }
  }
  return undefined;
}

function shortestSingleExact(x: number): number {
  // 100 digits tell where a float32 lies between two candidates, and 9 digits always round-trip
  const [digits, exponent] = splitExponential(x.toExponential(99));
  for (let p = 1; ; p++) {
    const down = Number(digits.slice(0, p));
    const rest = digits.slice(p);
    const half = "5".padEnd(rest.length, "0");
    const roundUp = rest > half || rest === half && down % 2 === 1;
    for (const n of roundUp ? [down + 1, down] : [down, down + 1]) {
      const value = Number(n + "e" + (exponent - p + 1));
      if (roundTripsAsSingle(value, x)) {
        return value;
      }
    }
  }
}

function shortestSingle(x: number): number {
  return shortestSingleFast(x) ?? shortestSingleExact(x);
}

// .NET "G" and "R": fixed notation unless the exponent is below -4 or reaches the precision
function generalNotation(significand: string, exponent: number, precision: number, format: string) {
  const digits = significand.replace(/0+$/, "") || "0";
  if (exponent < -4 || exponent >= precision) {
    const mantissa = digits.length > 1 ? digits[0] + "." + digits.slice(1) : digits;
    const eChar = format === "G" || format === "R" ? "E" : "e";
    return mantissa + eChar + (exponent < 0 ? "-" : "+") + padLeft(String(Math.abs(exponent)), 2, "0");
  } else if (exponent < 0) {
    return "0." + "0".repeat(-exponent - 1) + digits;
  } else {
    const decimals = digits.slice(exponent + 1);
    return digits.slice(0, exponent + 1).padEnd(exponent + 1, "0") + (decimals ? "." + decimals : "");
  }
}

// The shortest digits have a precision of 17, or 9 for a float32
function formatGeneral(x: number, format: string, precision: number | null, isSingle = false) {
  if (!Number.isFinite(x)) {
    return String(x);
  }
  const sign = x < 0 || Object.is(x, -0) ? "-" : "";
  x = Math.abs(x);
  // R ignores the precision and G0 is G
  const p = format === "r" || format === "R" ? 0 : precision ?? 0;
  let rep: string | null = null;
  if (p === 0) {
    // A float32 integer below 2^24 has no shorter decimal in its rounding interval
    if (isSingle && !(x < singleContiguousIntegerLimit && Number.isInteger(x))) {
      x = shortestSingle(x);
    }
    // String gives the shortest digits of a float64, in fixed notation from 1e-6 to 1e21
    if (x === 0 || x >= fixedNotationMin && x < (isSingle ? fixedNotationLimitSingle : fixedNotationLimitDouble)) {
      return sign + String(x);
    }
  } else {
    // Up to 15 digits, the shortest digits of a double are also its rounded digits when they fit in the precision
    if (p <= 15 && x >= fixedNotationMin && x < 1e15 && hasShortBinaryFraction(x)) {
      const shortest = String(x);
      if (shortest.length - (shortest.indexOf(".") < 0 ? 0 : 1) <= p) {
        return sign + shortest;
      }
    }
    // Number.prototype.toPrecision takes 100 digits at most, and uses fixed notation from 1e-6
    rep = p <= 100 && x >= fixedNotationMin ? toPrecisionHalfEven(x, p) : toExponentialHalfEven(x, p - 1);
    if (rep.indexOf("e") < 0) {
      return sign + (rep.indexOf(".") < 0 ? rep : rep.replace(/\.?0+$/, ""));
    }
  }
  const [significand, exponent] = splitExponential(rep ?? x.toExponential());
  return sign + generalNotation(significand, exponent, p > 0 ? p : isSingle ? 9 : 17, format);
}

// Like formatGeneral, but the number can be a bigint or a decimal too
function formatGeneralNumeric(x: Numeric, format: string, precision: number | null, isSingle = false) {
  if (typeof x === "number") {
    return formatGeneral(x, format, precision, isSingle);
  }
  if (precision == null || typeof x === "bigint") {
    return String(x);
  }
  // G0 gives a decimal its 29 digits
  const p = precision || 29;
  const [significand, exponent] = splitExponential(toExponential(x, p - 1));
  const sign = significand.startsWith("-") ? "-" : "";
  return sign + generalNotation(significand.slice(sign.length), exponent, p, format);
}

// .NET always signs the exponent and pads it to at least three digits
function formatExponential(x: Numeric, format: string, precision: number) {
  const rep = toExponentialHalfEven(x, precision);
  const eIdx = rep.indexOf("e");
  return eIdx < 0 ? rep : rep.slice(0, eIdx) + format + rep[eIdx + 1] + padLeft(rep.slice(eIdx + 2), 3, "0");
}

export function formatSingle(str: string, x: number) {
  const m = /^\{0:([GgRr])(\d{0,2})\}$/.exec(str);
  return m != null ? formatGeneral(Math.fround(x), m[1], m[2] ? parseInt(m[2], 10) : null, true) : format(str, x);
}

export function float64ToString(x: number) {
  return formatGeneral(x, "R", null);
}

export function float32ToString(x: number) {
  return formatGeneral(Math.fround(x), "R", null, true);
}

export function format(str: string | object, ...args: any[]) {
  let str2: string;
  if (typeof str === "object") {
    // Called with culture info
    str2 = String(args[0]);
    args.shift();
  } else {
    str2 = str;
  }

  return str2.replace(formatRegExp, (match, idx: number, padLength, format, precision, pattern) => {
    if (match === "{{" || match === "}}") {
      return match[0];
    }
    if (idx < 0 || idx >= args.length) {
      throw new Exception("Index must be greater or equal to zero and less than the arguments' length.")
    }
    let rep = args[idx];
    let parts;
    if (isNumeric(rep)) {
      precision = precision == "" ? null : parseInt(precision, 10);
      switch (format) {
        case "b": case "B":
          if (!isIntegral(rep)) {
            throw new Exception("Format specifier was invalid.");
          }
          rep = (rep >>> 0).toString(2).replace(/^0+/, "").padStart(precision || 1, "0");
          break;
        case "c": case "C":
          const isNegative = isLessThan(rep, 0);
          if (isLessThan(rep, 0)) {
            rep = multiply(rep, -1);
          }
          precision = precision == null ? 2 : precision;
          rep = toFixedHalfEven(rep, precision);
          parts = splitIntAndDecimalPart(rep);
          if (precision > 0) {
            rep = "¤" + thousandSeparate(parts.integral) + "." + padRight(parts.decimal, precision, "0");
          } else {
            rep = "¤" + thousandSeparate(parts.integral);
          }
          if (isNegative) {
            rep = "(" + rep + ")";
          }
          break;
        case "d": case "D":
          if (!isIntegral(rep)) {
            throw new Exception("Format specifier was invalid.");
          }
          rep = String(rep);
          if (precision != null) {
            if (rep.startsWith("-")) {
              rep = "-" + padLeft(rep.substring(1), precision, "0");
            } else {
              rep = padLeft(rep, precision, "0");
            }
          }
          break;
        case "e": case "E":
          rep = formatExponential(rep, format, precision ?? 6);
          break;
        case "f": case "F":
          precision = precision != null ? precision : 2;
          rep = toFixedHalfEven(rep, precision);
          if (precision > 0) {
            parts = splitIntAndDecimalPart(rep);
            rep = parts.integral + "." + padRight(parts.decimal, precision, "0");
          }
          break;
        case "g": case "G":
        case "r": case "R":
          rep = formatGeneralNumeric(rep, format, precision);
          break;
        case "n": case "N":
          precision = precision != null ? precision : 2;
          rep = toFixedHalfEven(rep, precision);
          parts = splitIntAndDecimalPart(rep);
          if (precision > 0) {
            rep = thousandSeparate(parts.integral) + "." + padRight(parts.decimal, precision, "0");
          } else {
            rep = thousandSeparate(parts.integral);
          }
          break;
        case "p": case "P":
          precision = precision != null ? precision : 2;
          rep = typeof rep === "number" ? shiftPercent(toFixedHalfEven(rep, precision + 2)) : toFixed(multiply(rep, 100), precision);
          parts = splitIntAndDecimalPart(rep);
          if (precision > 0) {
            rep = thousandSeparate(parts.integral) + "." + padRight(parts.decimal, precision, "0") + " %";
          } else {
            rep = thousandSeparate(parts.integral) + " %";
          }
          break;
        case "x": case "X":
          if (!isIntegral(rep)) {
            throw new Exception("Format specifier was invalid.");
          }
          precision = precision != null ? precision : 1;
          rep = padLeft(toHex(rep), precision, "0");
          if (format === "X") {
            rep = rep.toUpperCase();
          }
          break;
        default:
          // If we have format and were not able to handle it throw
          // See: https://learn.microsoft.com/en-us/dotnet/standard/base-types/standard-numeric-format-strings#standard-format-specifiers
          if (format) {
            throw new Exception("Format specifier was invalid.");
          }

          if (pattern) {
            let sign = "";
            const patternStr = pattern as string;

            // Each `%` scales the value by 100 and is kept as a literal in the output
            const percents = (patternStr.match(/%/g) ?? []).length;
            if (percents > 0) {
              rep = multiply(rep, Math.pow(100, percents));
            }

            // .NET ignores commas placed after the decimal placeholders, hence the trailing group
            rep = patternStr.replace(/([0#,]+)(\.[0#]+)?(,*)/, (_, intPart: string, decimalPart: string) => {
              // Commas between the last integer placeholder and the decimal point scale the
              // value down by 1000 each; commas anywhere else only turn on digit grouping
              const scaleCommas = /,*$/.exec(intPart)![0].length;
              if (scaleCommas > 0) {
                intPart = intPart.substring(0, intPart.length - scaleCommas);
                rep = divide(rep, Math.pow(1000, scaleCommas));
              }
              if (isLessThan(rep, 0)) {
                rep = multiply(rep, -1);
                sign = "-";
              }
              decimalPart = decimalPart == null ? "" : decimalPart.substring(1);
              rep = toFixed(rep, Math.max(decimalPart.length, 0));

              let [repInt, repDecimal] = (rep as string).split(".");
              repDecimal ||= "";

              const leftZeroes = intPart.replace(/,/g, "").replace(/^#+/, "").length;
              repInt = padLeft(repInt, leftZeroes, "0");

              const rightZeros = decimalPart.replace(/#+$/, "").length;
              if (rightZeros > repDecimal.length) {
                repDecimal = padRight(repDecimal, rightZeros, "0");
              } else if (rightZeros < repDecimal.length) {
                repDecimal = repDecimal.substring(0, rightZeros) + repDecimal.substring(rightZeros).replace(/0+$/, "");
              }

              // Thousands separator
              if (intPart.indexOf(",") > 0) {
                const i = repInt.length % 3;
                const thousandGroups = Math.floor(repInt.length / 3);
                let thousands = i > 0 ? repInt.substr(0, i) + (thousandGroups > 0 ? "," : "") : "";
                for (let j = 0; j < thousandGroups; j++) {
                  thousands += repInt.substr(i + j * 3, 3) + (j < thousandGroups - 1 ? "," : "");
                }
                repInt = thousands;
              }

              return repDecimal.length > 0 ? repInt + "." + repDecimal : repInt;
            });
            rep = sign + rep;
          } else if (typeof rep === "number") {
            rep = formatGeneral(rep, "R", null);
          }
      }
    } else if (rep instanceof Date || isNetDateFormattable(rep)) {
      rep = formatDateLike(rep, pattern || format);
    } else {
      rep = rep == null ? "" : toString(rep);
    }
    padLength = parseInt((padLength || " ").substring(1), 10);
    if (!isNaN(padLength)) {
      rep = pad(String(rep), Math.abs(padLength), " ", padLength < 0);
    }
    return rep;
  });
}


export function initialize(n: number, f: (i: number) => string) {
  if (n < 0) {
    throw new Exception("String length must be non-negative");
  }
  const xs = new Array(n);
  for (let i = 0; i < n; i++) {
    xs[i] = f(i);
  }
  return xs.join("");
}

export function insert(str: string, startIndex: number, value: string) {
  if (startIndex < 0 || startIndex > str.length) {
    throw new Exception("startIndex is negative or greater than the length of this instance.");
  }
  return str.substring(0, startIndex) + value + str.substring(startIndex);
}

export function isNullOrEmpty(str: string | any) {
  return typeof str !== "string" || str.length === 0;
}

export function isNullOrWhiteSpace(str: string | any) {
  return typeof str !== "string" || /^\s*$/.test(str);
}

export function concat(...xs: any[]): string {
  return xs.map((x) => (x == null ? "" : String(x))).join("");
}

export function join<T>(delimiter: string, xs: Iterable<T>): string {
  if (Array.isArray(xs)) {
    return xs.join(delimiter ?? "");
  } else {
    return Array.from(xs).join(delimiter ?? "");
  }
}

export function joinWithIndices(delimiter: string, xs: string[], startIndex: number, count: number) {
  const endIndexPlusOne = startIndex + count;
  if (endIndexPlusOne > xs.length) {
    throw new Exception("Index and count must refer to a location within the buffer.");
  }
  return xs.slice(startIndex, endIndexPlusOne).join(delimiter ?? "");
}

function notSupported(name: string): never {
  throw new Exception("The environment doesn't support '" + name + "', please use a polyfill.");
}

export function toBase64String(inArray: ArrayLike<number>) {
  let str = "";
  for (let i = 0; i < inArray.length; i++) {
    str += String.fromCharCode(inArray[i]);
  }
  return typeof btoa === "function" ? btoa(str) : notSupported("btoa");
}

export function fromBase64String(b64Encoded: string): number[] {
  const binary = typeof atob === "function" ? atob(b64Encoded) : notSupported("atob");
  const bytes = new Uint8Array(binary.length);
  for (let i = 0; i < binary.length; i++) {
    bytes[i] = binary.charCodeAt(i);
  }
  return bytes as any as number[];
}

export function toHexString(inArray: ArrayLike<number>, offset?: number, length?: number): string {
  if (inArray == null) {
    throw ArgumentNullException_$ctor_Z721C83C5("inArray");
  }
  const start = offset ?? 0;
  const count = length ?? inArray.length - start;
  if (count < 0) {
    throw ArgumentOutOfRangeException_$ctor_Z384F8060("length", "Non-negative number required.");
  }
  if (start < 0) {
    throw ArgumentOutOfRangeException_$ctor_Z384F8060("offset", "Non-negative number required.");
  }
  if (start > inArray.length - count) {
    throw ArgumentOutOfRangeException_$ctor_Z721C83C5("offset");
  }
  let str = "";
  for (let i = start; i < start + count; i++) {
    str += inArray[i].toString(16).padStart(2, "0");
  }
  return str.toUpperCase();
}

export function toHexStringLower(inArray: ArrayLike<number>, offset?: number, length?: number): string {
  return toHexString(inArray, offset, length).toLowerCase();
}

export function fromHexString(s: string): number[] {
  if (s == null) {
    throw ArgumentNullException_$ctor_Z721C83C5("s");
  }
  if (s.length % 2 !== 0) {
    throw FormatException_$ctor_Z721C83C5("The input is not a valid hex string as its length is not a multiple of 2.");
  }
  if (!/^[0-9A-Fa-f]*$/.test(s)) {
    throw FormatException_$ctor_Z721C83C5("The input is not a valid hex string as it contains a non-hex character.");
  }
  const bytes = new Uint8Array(s.length / 2);
  for (let i = 0; i < bytes.length; i++) {
    bytes[i] = parseInt(s.substring(2 * i, 2 * i + 2), 16);
  }
  return bytes as any as number[];
}

function pad(str: string, len: number, ch?: string, isRight?: boolean) {
  ch = ch || " ";
  len = len - str.length;
  for (let i = 0; i < len; i++) {
    str = isRight ? str + ch : ch + str;
  }
  return str;
}

export function padLeft(str: string, len: number, ch?: string) {
  return pad(str, len, ch);
}

export function padRight(str: string, len: number, ch?: string) {
  return pad(str, len, ch, true);
}

export function remove(str: string, startIndex: number, count?: number) {
  if (startIndex === str.length && (count === undefined || count === 0)) {
    return str;
  }
  if (startIndex >= str.length) {
    throw new Exception("startIndex must be less than length of string");
  }
  if (typeof count === "number" && (startIndex + count) > str.length) {
    throw new Exception("Index and count must refer to a location within the string.");
  }
  return str.slice(0, startIndex) + (typeof count === "number" ? str.substr(startIndex + count) : "");
}

export function replace(str: string, search: string, replacement: string, comparison: boolean | number = StringComparison.Ordinal, _culture?: unknown) {
  if (search == null) {
    throw ArgumentNullException_$ctor_Z721C83C5("oldValue");
  }
  if (search.length === 0) {
    throw ArgumentException_$ctor_Z384F8060("The value cannot be an empty string.", "oldValue");
  }
  const comp = comparison as boolean | StringComparison;
  let result = "";
  let start = 0;
  let match = indexOf(str, search, comp);
  while (match >= 0) {
    result += str.slice(start, match) + (replacement ?? "");
    start = match + search.length;
    match = indexOf(str, search, comp, start);
  }
  return result + str.slice(start);
}

export function replicate(n: number, x: string) {
  return initialize(n, () => x);
}

export function getCharAtIndex(input: string, index: number) {
  if (index < 0 || index >= input.length) {
    throw new Exception("Index was outside the bounds of the array.");
  }
  return input[index];
}

export function getCharCodeAtIndex(input: string, index: number): number {
  const code = input.charCodeAt(index);
  if (Number.isNaN(code)) {
    throw new Exception("Index was outside the bounds of the array.");
  }
  return code;
}

export function split(str: string, splitters: string[], count?: number, options?: number) {
  count = typeof count === "number" ? count : undefined;
  options = typeof options === "number" ? options : 0;
  if (count && count < 0) {
    throw new Exception("Count cannot be less than zero");
  }
  if (count === 0) {
    return [];
  }

  const removeEmpty = (options & 1) === 1;
  const trim = (options & 2) === 2;

  splitters = splitters || [];
  splitters = splitters.filter(x => x).map(escape);
  splitters = splitters.length > 0 ? splitters : ["\\s"];

  const splits: string[] = [];
  const reg = new RegExp(splitters.join("|"), "g");

  let findSplits = true;
  let i = 0;
  do {
    const match = reg.exec(str);

    if (match === null) {
      const candidate = trim ? str.substring(i).trim() : str.substring(i);
      if (!removeEmpty || candidate.length > 0) {
        splits.push(candidate);
      }
      findSplits = false;
    } else {
      const candidate = trim ? str.substring(i, match.index).trim() : str.substring(i, match.index);
      if (!removeEmpty || candidate.length > 0) {
        if (count != null && splits.length + 1 === count) {
          splits.push(trim ? str.substring(i).trim() : str.substring(i));
          findSplits = false;
        } else {
          splits.push(candidate);
        }
      }

      i = reg.lastIndex;
    }
  } while (findSplits)

  return splits;
}

export function trim(str: string, ...chars: string[]) {
  if (chars.length === 0) {
    return str.trim();
  }
  const pattern = "[" + escape(chars.join("")) + "]+";
  return str.replace(new RegExp("^" + pattern), "").replace(new RegExp(pattern + "$"), "");
}

export function trimStart(str: string, ...chars: string[]) {
  return chars.length === 0
    ? (str as any).trimStart()
    : str.replace(new RegExp("^[" + escape(chars.join("")) + "]+"), "");
}

export function trimEnd(str: string, ...chars: string[]) {
  return chars.length === 0
    ? (str as any).trimEnd()
    : str.replace(new RegExp("[" + escape(chars.join("")) + "]+$"), "");
}

export function filter(pred: (char: string) => boolean, x: string) {
  return x.split("").filter((c) => pred(c)).join("");
}

export function substring(str: string, startIndex: number, length?: number) {
  if ((startIndex + (length || 0) > str.length)) {
    throw new Exception("Invalid startIndex and/or length");
  }
  return length != null ? str.substr(startIndex, length) : str.substr(startIndex);
}

export function toCharArray2(str: string, startIndex: number, length: number) {
  return substring(str, startIndex, length).split("")
}

interface FormattableString {
  strs: TemplateStringsArray,
  args: any[],
  fmts?: string[]
}

export function fmt(strs: TemplateStringsArray, ...args: any[]): FormattableString {
  return ({ strs, args });
}

export function fmtWith(fmts: string[]) {
  return (strs: TemplateStringsArray, ...args: any[]) => ({ strs, args, fmts } as FormattableString);
}

export function getFormat(s: FormattableString) {
  const strs = s.strs.map((value) => value.replace(/{/g, '{{').replace(/}/g, '}}'));

  return s.fmts
    ? strs
      .reduce((acc, newPart, index) => acc + `{${String(index - 1) + s.fmts![index - 1]}}` + newPart)
    : strs
      .reduce((acc, newPart, index) => acc + `{${index - 1}}` + newPart);
}
