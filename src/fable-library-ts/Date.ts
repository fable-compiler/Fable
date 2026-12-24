/**
 * DateTimeOffset functions.
 *
 * Note: Date instances are always DateObjects in local
 * timezone (because JS dates are all kinds of messed up).
 * A local date returns UTC epoch when `.getTime()` is called.
 *
 * Basically; invariant: date.getTime() always return UTC time.
 */

import { int64, toInt64, toFloat64 } from "./BigInt.ts";
import { FSharpRef } from "./Types.ts";
import { Exception, compareDates, DateTimeKind, dateOffset, IDateTime, IDateTimeOffset, padWithZeros } from "./Util.ts";
import { ArgumentException_$ctor_Z721C83C5, ArgumentNullException_$ctor_Z721C83C5, FormatException_$ctor_Z721C83C5 } from "./System.ts";

export type OffsetInMinutes = number;
export type Offset = "Z" | OffsetInMinutes | null;

const shortDays =
  [
    "Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat"
  ]

const longDays =
  [
    "Sunday", "Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday"
  ]

const shortMonths =
  [
    "Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"
  ]

const longMonths =
  [
    "January", "February", "March", "April", "May", "June", "July", "August", "September", "October", "November", "December"
  ]


function parseRepeatToken(format: string, pos: number, patternChar: string) {
  let tokenLength = 0;
  let internalPos = pos;
  while (internalPos < format.length && format[internalPos] === patternChar) {
    internalPos++;
    tokenLength++;
  }

  return tokenLength;
}

function parseNextChar(format: string, pos: number) {
  if (pos >= format.length - 1) {
    return -1
  }

  return format.charCodeAt(pos + 1);
}

function parseQuotedString(format: string, pos: number): [string, number] {
  let beginPos = pos;
  // Get the character used to quote the string
  const quoteChar = format[pos];

  let result = "";
  let foundQuote = false;

  while (pos < format.length) {
    pos++;
    const currentChar = format[pos];
    if (currentChar === quoteChar) {
      foundQuote = true;
      break;
    } else if (currentChar === "\\") {
      if (pos < format.length) {
        pos++;
        result += format[pos];
      } else {
        // This means that '\' is the last character in the string.
        throw new Exception("Invalid string format");
      }
    } else {
      result += currentChar;
    }
  }

  if (!foundQuote) {
    // We could not find the matching quote
    throw new Exception(`Invalid string format could not find matching quote for ${quoteChar}`);
  }

  return [result, pos - beginPos + 1];
}

function dateToStringWithCustomFormat(date: Date, format: string, utc: boolean) {
  let cursorPos = 0;
  let tokenLength = 0;
  let result = "";
  const localizedDate = utc ? DateTime(date.getTime(), DateTimeKind.Utc) : date;

  while (cursorPos < format.length) {
    const token = format[cursorPos];

    switch (token) {
      case "d":
        tokenLength = parseRepeatToken(format, cursorPos, "d");
        cursorPos += tokenLength;
        switch (tokenLength) {
          case 1:
            result += day(localizedDate);
            break;
          case 2:
            result += padWithZeros(day(localizedDate), 2);
            break;
          case 3:
            result += shortDays[dayOfWeek(localizedDate)];
            break;
          case 4:
          default:
            result += longDays[dayOfWeek(localizedDate)];
            break;
        }
        break;
      case "f":
        tokenLength = parseRepeatToken(format, cursorPos, "f");
        cursorPos += tokenLength;
        if (tokenLength <= 3) {
          const precision = 10 ** (3 - tokenLength);
          result += padWithZeros(Math.floor(millisecond(localizedDate) / precision), tokenLength);
        } else if (tokenLength <= 7) {
          // JavaScript Date only support precision to the millisecond
          // so we fill the rest of the precision with 0 as if the date didn't have
          // milliseconds provided to it.
          // This is to have the same behavior as .NET when doing:
          // DateTime(1, 2, 3, 4, 5, 6, DateTimeKind.Utc).ToString("fffff") => 00000
          result += ("" + millisecond(localizedDate)).padEnd(tokenLength, "0");
        } else {
          throw "Input string was not in a correct format.";
        }
        break;
      case "F":
        tokenLength = parseRepeatToken(format, cursorPos, "F");
        cursorPos += tokenLength;
        if (tokenLength <= 3) {
          const precision = 10 ** (3 - tokenLength);
          const value = Math.floor(millisecond(localizedDate) / precision)
          if (value != 0) {
            result += padWithZeros(value, tokenLength);
          }
        } else if (tokenLength <= 7) {
          // JavaScript Date only support precision to the millisecond
          // so we can't go beyond that.
          // We also need to pad start with 0 if the value is not 0
          const value = millisecond(localizedDate);
          if (value != 0) {
            result += padWithZeros(value, 3);
          }
        } else {
          throw "Input string was not in a correct format.";
        }
        break;
      case "g":
        tokenLength = parseRepeatToken(format, cursorPos, "g");
        cursorPos += tokenLength;
        result += "A.D.";
        break;
      case "h":
        tokenLength = parseRepeatToken(format, cursorPos, "h");
        cursorPos += tokenLength;
        switch (tokenLength) {
          case 1:
            const h1Value = hour(localizedDate) % 12;
            result += h1Value ? h1Value : 12;
            break;
          case 2:
          default:
            const h2Value = hour(localizedDate) % 12;
            result += padWithZeros(h2Value ? h2Value : 12, 2);
            break;
        }
        break;
      case "H":
        tokenLength = parseRepeatToken(format, cursorPos, "H");
        cursorPos += tokenLength;
        switch (tokenLength) {
          case 1:
            result += hour(localizedDate);
            break;
          case 2:
          default:
            result += padWithZeros(hour(localizedDate), 2);
            break;
        }
        break;
      case "K":
        tokenLength = parseRepeatToken(format, cursorPos, "K");
        cursorPos += tokenLength;
        switch (tokenLength) {
          case 1:
            switch (getKind(localizedDate)) {
              case DateTimeKind.Utc:
                result += "Z";
                break;
              case DateTimeKind.Local:
                result += dateOffsetToString(localizedDate.getTimezoneOffset() * -60_000);
                break;
              case DateTimeKind.Unspecified:
                break;
            }
            break;
          default:
            break;
        }
        break;
      case "m":
        tokenLength = parseRepeatToken(format, cursorPos, "m");
        cursorPos += tokenLength;
        switch (tokenLength) {
          case 1:
            result += minute(localizedDate);
            break;
          case 2:
          default:
            result += padWithZeros(minute(localizedDate), 2);
            break;
        }
        break;
      case "M":
        tokenLength = parseRepeatToken(format, cursorPos, "M");
        cursorPos += tokenLength;
        switch (tokenLength) {
          case 1:
            result += month(localizedDate);
            break;
          case 2:
            result += padWithZeros(month(localizedDate), 2);
            break;
          case 3:
            result += shortMonths[month(localizedDate) - 1];
            break;
          case 4:
          default:
            result += longMonths[month(localizedDate) - 1];
            break;
        }
        break;
      case "s":
        tokenLength = parseRepeatToken(format, cursorPos, "s");
        cursorPos += tokenLength;
        switch (tokenLength) {
          case 1:
            result += second(localizedDate);
            break;
          case 2:
          default:
            result += padWithZeros(second(localizedDate), 2);
            break;
        }
        break;
      case "t":
        tokenLength = parseRepeatToken(format, cursorPos, "t");
        cursorPos += tokenLength;
        switch (tokenLength) {
          case 1:
            result += localizedDate.getHours() < 12 ? "A" : "P";
            break;
          case 2:
          default:
            result += localizedDate.getHours() < 12 ? "AM" : "PM";
            break;
        }
        break;
      case "y":
        tokenLength = parseRepeatToken(format, cursorPos, "y");
        cursorPos += tokenLength;
        switch (tokenLength) {
          case 1:
            result += year(localizedDate) % 100;
            break;
          case 2:
            result += padWithZeros(year(localizedDate) % 100, 2);
            break;
          default:
            result += padWithZeros(year(localizedDate), tokenLength);
            break;
        }
        break;
      case "z":
        tokenLength = parseRepeatToken(format, cursorPos, "z");
        cursorPos += tokenLength;
        let utcOffsetText = "";

        switch (getKind(localizedDate)) {
          case DateTimeKind.Utc:
            utcOffsetText = "+00:00";
            break;
          case DateTimeKind.Local:
            utcOffsetText = dateOffsetToString(localizedDate.getTimezoneOffset() * -60_000);
            break;
          case DateTimeKind.Unspecified:
            utcOffsetText = dateOffsetToString(toLocalTime(localizedDate).getTimezoneOffset() * -60_000);
            break;
        }

        const sign = utcOffsetText[0] === "-" ? "-" : "+";
        const hours = parseInt(utcOffsetText.substring(1, 3), 10);
        const minutes = parseInt(utcOffsetText.substring(4, 6), 10);

        switch (tokenLength) {
          case 1:
            result += `${sign}${hours}`;
            break;
          case 2:
            result += `${sign}${padWithZeros(hours, 2)}`;
            break;
          default:
            result += `${sign}${padWithZeros(hours, 2)}:${padWithZeros(minutes, 2)}`;
            break;
        }
        break;
      case ":":
        result += ":";
        cursorPos++;
        break;
      case "/":
        result += "/";
        cursorPos++;
        break;
      case "'":
      case '"':
        const [quotedString, quotedStringLenght] = parseQuotedString(format, cursorPos);
        result += quotedString;
        cursorPos += quotedStringLenght;
        break;
      case "%":
        const nextChar = parseNextChar(format, cursorPos);
        if (nextChar >= 0 && nextChar !== "%".charCodeAt(0)) {
          cursorPos += 2;
          result += dateToStringWithCustomFormat(localizedDate, String.fromCharCode(nextChar), utc);
        } else {
          throw new Exception("Invalid format string");
        }
        break;
      case "\\":
        const nextChar2 = parseNextChar(format, cursorPos);
        if (nextChar2 >= 0) {
          cursorPos += 2;
          result += String.fromCharCode(nextChar2);
        } else {
          throw new Exception("Invalid format string");
        }
        break;
      default:
        cursorPos++;
        result += token;
        break;
    }
  }

  return result;
}

export function getKind(value: IDateTime): DateTimeKind {
  return value.kind ?? DateTimeKind.Unspecified;
}

export function unixEpochMillisecondsToTicks(ms: number, offset: number): int64 {
  return toInt64(((BigInt(ms) + 62135596800000n) + BigInt(offset)) * 10000n);
}

export function ticksToUnixEpochMilliseconds(ticks: number | bigint): number {
  return Number(((BigInt(ticks) / 10000n) - 62135596800000n));
}

export function dateOffsetToString(offset: number) {
  const isMinus = offset < 0;
  offset = Math.abs(offset);
  const hours = ~~(offset / 3600000);
  const minutes = (offset % 3600000) / 60_000;
  return (isMinus ? "-" : "+") +
    padWithZeros(hours, 2) + ":" +
    padWithZeros(minutes, 2);
}

function dateToISOString(d: IDateTime, utc: boolean) {
  if (utc) {
    return d.toISOString();
  } else {
    // JS Date is always local
    const printOffset = d.kind == null ? true : d.kind === DateTimeKind.Local;
    return padWithZeros(d.getFullYear(), 4) + "-" +
      padWithZeros(d.getMonth() + 1, 2) + "-" +
      padWithZeros(d.getDate(), 2) + "T" +
      padWithZeros(d.getHours(), 2) + ":" +
      padWithZeros(d.getMinutes(), 2) + ":" +
      padWithZeros(d.getSeconds(), 2) + "." +
      padWithZeros(d.getMilliseconds(), 3) +
      (printOffset ? dateOffsetToString(d.getTimezoneOffset() * -60_000) : "");
  }
}

function dateToISOStringWithOffset(dateWithOffset: Date, offset: number) {
  const str = dateWithOffset.toISOString();
  return str.substring(0, str.length - 1) + dateOffsetToString(offset);
}

function dateToStringWithOffset(date: IDateTimeOffset, format: string) {
  const d = DateTime(date.getTime() + (date.offset ?? 0), DateTimeKind.Utc);
  if (format.length === 1) {
    switch (format) {
      case "D": return dateToString_D(d);
      case "d": return dateToString_d(d);
      case "F": return dateToString_D(d) + " " + dateToString_T(d);
      case "f": return dateToString_D(d) + " " + dateToString_t(d);
      case "G": return dateToString_d(d) + " " + dateToString_T(d);
      case "g": return dateToString_d(d) + " " + dateToString_t(d);
      case "M": case "m": return dateToString_M(d);
      case "O": case "o": return dateToISOStringWithOffset(d, (date.offset ?? 0));
      case "R": case "r": return dateToString_R(date);
      case "s": return dateToString_s(toUniversalTime(d));
      case "T": return dateToString_T(toUniversalTime(d));
      case "t": return dateToString_t(toUniversalTime(d));
      case "u": return dateToString_u(date);
      case "U": {
        const utcDate = DateTime(date.getTime(), DateTimeKind.Utc);
        return dateToString_D(utcDate) + " " + dateToString_T(utcDate);
      }
      case "Y": case "y": return dateToString_Y(d);
      default: throw new Exception("Unrecognized Date print format");
    }
  } else {
    return dateToStringWithCustomFormat(d, format, true);
  }
}

function dateToString_D(date: IDateTime) {
  return longDays[dayOfWeek(date)]
    + ", " + padWithZeros(day(date), 2)
    + " " + longMonths[month(date) - 1]
    + " " + year(date);
}

function dateToString_d(date: IDateTime) {
  return padWithZeros(month(date), 2)
    + "/" + padWithZeros(day(date), 2)
    + "/" + padWithZeros(year(date), 4);
}

function dateToString_T(date: IDateTime) {
  return padWithZeros(hour(date), 2)
    + ":" + padWithZeros(minute(date), 2)
    + ":" + padWithZeros(second(date), 2);
}

function dateToString_t(date: IDateTime) {
  return padWithZeros(hour(date), 2)
    + ":" + padWithZeros(minute(date), 2);
}

// RFC 1123: "Thu, 01 Jan 2009 00:00:00 GMT" — always UTC
function dateToString_R(date: IDateTime) {
  const utcDate = toUniversalTime(date);
  return shortDays[dayOfWeek(utcDate)] + ", "
    + padWithZeros(day(utcDate), 2) + " "
    + shortMonths[month(utcDate) - 1] + " "
    + year(utcDate) + " "
    + padWithZeros(hour(utcDate), 2) + ":"
    + padWithZeros(minute(utcDate), 2) + ":"
    + padWithZeros(second(utcDate), 2) + " GMT";
}

// Sortable ISO 8601, no timezone: "2009-06-15T13:45:30"
function dateToString_s(date: IDateTime) {
  return padWithZeros(year(date), 4) + "-"
    + padWithZeros(month(date), 2) + "-"
    + padWithZeros(day(date), 2) + "T"
    + padWithZeros(hour(date), 2) + ":"
    + padWithZeros(minute(date), 2) + ":"
    + padWithZeros(second(date), 2);
}

// Universal sortable: "2009-06-15 13:45:30Z" — always UTC
function dateToString_u(date: IDateTime) {
  const utcDate = toUniversalTime(date);
  return padWithZeros(year(utcDate), 4) + "-"
    + padWithZeros(month(utcDate), 2) + "-"
    + padWithZeros(day(utcDate), 2) + " "
    + padWithZeros(hour(utcDate), 2) + ":"
    + padWithZeros(minute(utcDate), 2) + ":"
    + padWithZeros(second(utcDate), 2) + "Z";
}

// Month/day (InvariantCulture "MMMM dd"): "June 15"
function dateToString_M(date: IDateTime) {
  return longMonths[month(date) - 1] + " " + padWithZeros(day(date), 2);
}

// Year/month (InvariantCulture "yyyy MMMM"): "2009 June"
function dateToString_Y(date: IDateTime) {
  return year(date) + " " + longMonths[month(date) - 1];
}

function dateToStringWithKind(date: IDateTime, format: string) {
  const utc = date.kind === DateTimeKind.Utc;
  if (format.length === 1) {
    switch (format) {
      case "D": return dateToString_D(date);
      case "d": return dateToString_d(date);
      case "F": return dateToString_D(date) + " " + dateToString_T(date);
      case "f": return dateToString_D(date) + " " + dateToString_t(date);
      case "G": return dateToString_d(date) + " " + dateToString_T(date);
      case "g": return dateToString_d(date) + " " + dateToString_t(date);
      case "M": case "m": return dateToString_M(date);
      case "O": case "o": return dateToISOString(date, utc);
      case "R": case "r": return dateToString_R(date);
      case "s": return dateToString_s(date);
      case "T": return dateToString_T(date);
      case "t": return dateToString_t(date);
      case "u": return dateToString_u(date);
      case "U": return dateToString_D(toUniversalTime(date)) + " " + dateToString_T(toUniversalTime(date));
      case "Y": case "y": return dateToString_Y(date);
      default:
        throw new Exception("Unrecognized Date print format");
    }
  } else {
    return dateToStringWithCustomFormat(date, format, utc);
  }
}

export function toStringDefault(date: IDateTime | IDateTimeOffset) {
  const offset = (date as IDateTimeOffset).offset;
  if (offset != null) {
    const d = DateTime(date.getTime() + offset, DateTimeKind.Utc);
    return dateToString_d(d) + " " + dateToString_T(d) + " " + dateOffsetToString(offset);
  }
  return dateToString_d(date) + " " + dateToString_T(date);
}

export function toString(date: IDateTime | IDateTimeOffset, format?: string, _provider?: any) {
  if (typeof format !== "string") {
    return toStringDefault(date);
  }
  return (date as IDateTimeOffset).offset != null
    ? dateToStringWithOffset(date, format)
    : dateToStringWithKind(date, format);
}

export function DateTime(value: number, kind?: DateTimeKind) {
  const d = new Date(value) as IDateTime;
  d.kind = (kind == null ? DateTimeKind.Unspecified : kind);
  return d;
}

export function fromTicks(ticks: number | bigint, kind?: DateTimeKind) {
  kind = kind != null ? kind : DateTimeKind.Local; // better default than Unspecified
  let date = DateTime(ticksToUnixEpochMilliseconds(ticks), kind);

  // Ticks are local to offset (in this case, either UTC or Local/Unknown).
  // If kind is anything but UTC, that means that the tick number was not
  // in utc, thus getTime() cannot return UTC, and needs to be shifted.
  if (kind !== DateTimeKind.Utc) {
    date = DateTime(date.getTime() - dateOffset(date), kind);
  }

  return date;
}

export function fromDateTime(dateOnly: IDateTime, timeOnly: number, kind?: DateTimeKind) {
  const d = DateTime(dateOnly.getTime() + timeOnly, kind);
  return DateTime(d.getTime() - dateOffset(d), kind);
}

export function fromDateTimeOffset(date: IDateTimeOffset, kind: DateTimeKind) {
  switch (kind) {
    case DateTimeKind.Utc: return DateTime(date.getTime(), DateTimeKind.Utc);
    case DateTimeKind.Local: return DateTime(date.getTime(), DateTimeKind.Local);
    default:
      const d = DateTime(date.getTime() + (date.offset ?? 0), kind);
      return DateTime(d.getTime() - dateOffset(d), kind);
  }
}

export function getTicks(date: IDateTime | IDateTimeOffset) {
  return unixEpochMillisecondsToTicks(date.getTime(), dateOffset(date));
}

export function minValue() {
  // This is "0001-01-01T00:00:00.000Z", actual JS min value is -8640000000000000
  return DateTime(-62135596800000, DateTimeKind.Utc);
}

export function maxValue() {
  // This is "9999-12-31T23:59:59.999Z", actual JS max value is 8640000000000000
  return DateTime(253402300799999, DateTimeKind.Utc);
}

// The only date words .NET's invariant parser recognises: month names, weekday names,
// meridiem designators and zone markers (plus the ISO "T" separator). Anything else is
// rejected. Used to reject JS-permissive inputs (see `parseRaw`).
const recognizedDateWords = new Set([
  "january", "february", "march", "april", "may", "june",
  "july", "august", "september", "october", "november", "december",
  "jan", "feb", "mar", "apr", "jun", "jul", "aug", "sep", "sept", "oct", "nov", "dec",
  "monday", "tuesday", "wednesday", "thursday", "friday", "saturday", "sunday",
  "mon", "tue", "wed", "thu", "fri", "sat", "sun",
  "am", "pm", "gmt", "utc", "ut", "t", "z",
]);

export function parseRaw(input: string): [Date, Offset] {
  function fail() {
    throw new Exception(`The string is not a valid Date: ${input}`);
  }

  if (input == null || input.trim() === "") {
    fail();
  }

  if ((input.match(/[a-z]+/gi) ?? []).some(word => !recognizedDateWords.has(word.toLowerCase()))) {
    fail();
  }

  // ISO dates without TZ are parsed as UTC. Adding time without TZ keeps them local.
  if (input.length === 10 && input[4] === "-" && input[7] === "-") {
    input += "T00:00:00";
  }
  let date = new Date(input);
  let offset: Offset = null;

  if (isNaN(date.getTime())) {
    // Try to check strings JS Date cannot parse (see #1045, #1422)
    const m = /^\s*(\d+[^\w\s:]\d+[^\w\s:]\d+)?\s*(\d+:\d+(?::\d+(?:\.\d+)?)?)?\s*([AaPp][Mm])?\s*(Z|[+-]([01]?\d):?([0-5]?\d)?)?\s*$/.exec(input);
    if (m != null) {
      let baseDate: Date;
      let timeInSeconds = 0;
      if (m[2] != null) {
        const timeParts = m[2].split(":");
        const hourPart = parseInt(timeParts[0], 10);
        timeInSeconds =
          hourPart * 3600 +
          parseInt(timeParts[1] || "0", 10) * 60 +
          parseFloat(timeParts[2] || "0");
        if (m[3] != null && m[3].toUpperCase() === "PM" && hourPart < 12) {
          timeInSeconds += 12 * 3600;
        } else if (m[3] != null && m[3].toUpperCase() === "AM" && hourPart === 12) {
          timeInSeconds -= 12 * 3600;
        }
      }
      if (m[4] != null) { // There's an offset, parse as UTC
        if (m[1] != null) {
          baseDate = new Date(m[1] + " UTC");
        } else {
          const d = new Date();
          baseDate = new Date(d.getUTCFullYear() + "/" + (d.getUTCMonth() + 1) + "/" + d.getUTCDate());
        }
        if (m[4] === "Z") {
          offset = "Z";
        } else {
          let offsetInMinutes = parseInt(m[5], 10) * 60 + parseInt(m[6] || "0", 10);
          if (m[4][0] === "-") {
            offsetInMinutes *= -1;
          }
          offset = offsetInMinutes;
          timeInSeconds -= offsetInMinutes * 60;
        }
      } else {
        if (m[1] != null) {
          baseDate = new Date(m[1]);
        } else {
          const d = new Date();
          baseDate = new Date(d.getFullYear() + "/" + (d.getMonth() + 1) + "/" + d.getDate());
        }
      }
      date = new Date(baseDate.getTime() + timeInSeconds * 1000);
      // correct for daylight savings time
      date = new Date(date.getTime() + (date.getTimezoneOffset() - baseDate.getTimezoneOffset()) * 60_000);
    } else {
      fail();
    }

    // Check again the date is valid after transformations, see #2229
    if (isNaN(date.getTime())) {
      fail();
    }
  }

  return [date, offset];
}

export function parse(str: string, detectUTC = false): IDateTime {
  const [date, offset] = parseRaw(str);
  // .NET always parses DateTime as Local if there's offset info (even "Z")
  // Newtonsoft.Json uses UTC if the offset is "Z"
  const kind = offset != null
    ? (detectUTC && offset === "Z" ? DateTimeKind.Utc : DateTimeKind.Local)
    : DateTimeKind.Unspecified;
  return DateTime(date.getTime(), kind);
}

export function tryParse(v: string, defValue: FSharpRef<IDateTime>): boolean {
  try {
    defValue.contents = parse(v);
    return true;
  } catch (_err) {
    return false;
  }
}

// The DateTimeStyles flags parseExact reads
const AllowLeadingWhite = 1;
const AllowTrailingWhite = 2;
const AllowInnerWhite = 4;
const NoCurrentDateDefault = 8;
const AdjustToUniversal = 16;
const AssumeLocal = 32;
const AssumeUniversal = 64;
const RoundtripKind = 128;

// The invariant culture's patterns for the standard formats
const exactStandardFormats: Record<string, string> = {
  d: "MM/dd/yyyy",
  D: "dddd, dd MMMM yyyy",
  f: "dddd, dd MMMM yyyy HH:mm",
  F: "dddd, dd MMMM yyyy HH:mm:ss",
  g: "MM/dd/yyyy HH:mm",
  G: "MM/dd/yyyy HH:mm:ss",
  m: "MMMM dd",
  M: "MMMM dd",
  o: "yyyy'-'MM'-'dd'T'HH':'mm':'ss'.'fffffffK",
  O: "yyyy'-'MM'-'dd'T'HH':'mm':'ss'.'fffffffK",
  r: "ddd, dd MMM yyyy HH':'mm':'ss 'GMT'",
  R: "ddd, dd MMM yyyy HH':'mm':'ss 'GMT'",
  s: "yyyy'-'MM'-'dd'T'HH':'mm':'ss",
  t: "HH:mm",
  T: "HH:mm:ss",
  u: "yyyy'-'MM'-'dd HH':'mm':'ss'Z'",
  U: "dddd, dd MMMM yyyy HH:mm:ss",
  y: "yyyy MMMM",
  Y: "yyyy MMMM",
};

function isWhiteSpace(c: string | undefined) {
  return c != null && /\s/.test(c);
}

// The index of the longest of the names the input continues with at pos, ignoring case, and its length
function matchName(input: string, pos: number, names: string[]): [number, number] {
  let index = -1;
  let length = 0;
  names.forEach((name, i) => {
    if (name.length > length && input.slice(pos, pos + name.length).toLowerCase() === name.toLowerCase()) {
      index = i;
      length = name.length;
    }
  });
  return [index, length];
}

// Parses input against one custom or standard format the way .NET's DateTimeParse.ParseByFormat does
// for the invariant culture, returning why it doesn't match where .NET reports a format error
function parseExactFormat(input: string, format: string, styles: number): IDateTime | string {
  const notRecognized = `String '${input}' was not recognized as a valid DateTime.`;
  // "U" reads its date as UTC, like a "Z" read by "K"
  let utc = format === "U";
  let offset: number | null = utc ? 0 : null;
  if (format.length === 1) {
    const standard = exactStandardFormats[format];
    if (standard == null) {
      // Like .NET, an unknown standard format throws even from TryParseExact
      throw FormatException_$ctor_Z721C83C5("Input string was not in a correct format.");
    }
    format = standard;
  }

  const allowInnerWhite = (styles & AllowInnerWhite) !== 0;
  let str = input;
  if ((styles & AllowLeadingWhite) !== 0) {
    str = str.replace(/^\s+/, "");
  }
  if ((styles & AllowTrailingWhite) !== 0) {
    str = str.replace(/\s+$/, "");
  }

  const fields: Record<string, number> = {
    year: -1, month: -1, day: -1, hour: -1, minute: -1, second: -1, millisecond: -1, dayOfWeek: -1,
  };
  let twoDigitYear = false;
  let hour12 = false;
  let pm: boolean | null = null;
  let pos = 0;

  const skipWhiteSpace = () => {
    while (isWhiteSpace(str[pos])) {
      pos++;
    }
  };
  // A repeated field must read the same value every time
  const set = (field: string, value: number) => {
    if (value < 0 || (fields[field] !== -1 && fields[field] !== value)) {
      return false;
    }
    fields[field] = value;
    return true;
  };
  const digits = (min: number, max: number) => {
    const start = pos;
    while (pos - start < max && str[pos] >= "0" && str[pos] <= "9") {
      pos++;
    }
    return pos - start < min || pos === start ? -1 : parseInt(str.slice(start, pos), 10);
  };
  const literal = (text: string) => {
    for (const c of text) {
      if (c === " " && allowInnerWhite) {
        skipWhiteSpace();
      } else if (str[pos] === c) {
        pos++;
      } else {
        return false;
      }
    }
    return true;
  };
  const name = (names: string[]) => {
    const [index, length] = matchName(str, pos, names);
    pos += length;
    return index;
  };
  const setOffset = (value: number) => {
    if (offset !== null && offset !== value) {
      return false;
    }
    offset = value;
    return true;
  };
  // "z" reads 1-2 hour digits, "zz" 2 and "zzz" (and "K") hours, an optional ":" and 2 minute digits
  const timeZoneOffset = (count: number) => {
    const sign = str[pos] === "+" ? 1 : str[pos] === "-" ? -1 : 0;
    if (sign === 0) {
      return false;
    }
    pos++;
    const hours = digits(count === 2 ? 2 : 1, 2);
    let minutes = 0;
    if (count >= 3) {
      if (str[pos] === ":") {
        pos++;
      }
      minutes = digits(2, 2);
    }
    return hours >= 0 && minutes >= 0 && minutes < 60 && setOffset(sign * (hours * 60 + minutes));
  };

  let i = 0;
  while (i < format.length) {
    if (allowInnerWhite) {
      skipWhiteSpace();
    }
    const token = format[i];
    let ok = true;
    if ("dfFghHKmMstyz".includes(token)) {
      const count = parseRepeatToken(format, i, token);
      i += count;
      switch (token) {
        case "d":
          ok = count <= 2 ? set("day", digits(count, 2)) : set("dayOfWeek", name(count === 3 ? shortDays : longDays));
          break;
        case "f":
        case "F": {
          if (count > 7) {
            return notRecognized;
          }
          // "f" reads exactly as many digits as it repeats, "F" up to as many
          const start = pos;
          if (digits(token === "f" ? count : 1, count) >= 0) {
            ok = set("millisecond", parseInt((str.slice(start, pos) + "00").slice(0, 3), 10));
          } else {
            ok = token === "F" && pos === start;
          }
          break;
        }
        case "g":
          ok = name(["A.D.", "AD"]) >= 0;
          break;
        case "h":
          hour12 = true;
          ok = set("hour", digits(count === 1 ? 1 : 2, 2));
          break;
        case "H":
          ok = set("hour", digits(count === 1 ? 1 : 2, 2));
          break;
        case "K":
          if (str[pos] === "Z") {
            pos++;
            utc = true;
            ok = setOffset(0);
          } else if (str[pos] === "+" || str[pos] === "-") {
            ok = timeZoneOffset(3);
          }
          break;
        case "m":
          ok = set("minute", digits(count === 1 ? 1 : 2, 2));
          break;
        case "M":
          ok = count <= 2 ? set("month", digits(count, 2)) : set("month", name(count === 3 ? shortMonths : longMonths) + 1);
          break;
        case "s":
          ok = set("second", digits(count === 1 ? 1 : 2, 2));
          break;
        case "t": {
          const isPm = count === 1 ? name(["A", "P"]) : name(["AM", "PM"]);
          ok = isPm >= 0 && (pm === null || pm === (isPm === 1));
          pm = isPm === 1;
          break;
        }
        case "y":
          twoDigitYear = count <= 2;
          ok = set("year", count <= 2 ? digits(count, 2) : digits(count, count));
          break;
        case "z":
          ok = timeZoneOffset(count);
          break;
      }
    } else {
      switch (token) {
        case "'":
        case "\"": {
          let quoted: [string, number];
          try {
            quoted = parseQuotedString(format, i);
          } catch {
            return `Cannot find a matching quote character for the character '${token}'.`;
          }
          i += quoted[1];
          ok = literal(quoted[0]);
          break;
        }
        case "%":
          // "%d" reads one "d", and a format can't end in "%" or repeat it
          if (i + 1 >= format.length || format[i + 1] === "%") {
            return notRecognized;
          }
          i++;
          continue;
        case "\\":
          if (i + 1 >= format.length) {
            return notRecognized;
          }
          ok = literal(format[i + 1]);
          i += 2;
          break;
        case ".":
          // ".F" lets the fraction and its dot be left out entirely
          if (str[pos] === ".") {
            pos++;
          } else if (format[i + 1] === "F") {
            i += parseRepeatToken(format, i + 1, "F");
          } else {
            ok = false;
          }
          i++;
          break;
        default:
          ok = isWhiteSpace(token) && allowInnerWhite ? true : literal(token);
          i++;
          break;
      }
    }
    if (!ok) {
      return notRecognized;
    }
  }
  if (pos < str.length) {
    return notRecognized;
  }

  // Missing parts of the date come from today, or are 1 when any part is given or the styles say so
  const now = new Date();
  let year = fields.year;
  let month = fields.month;
  let day = fields.day;
  if (month === -1 && day === -1) {
    if (year === -1) {
      if ((styles & NoCurrentDateDefault) !== 0) {
        year = month = day = 1;
      } else {
        year = now.getFullYear();
        month = now.getMonth() + 1;
        day = now.getDate();
      }
    } else {
      month = day = 1;
    }
  } else {
    year = year === -1 ? now.getFullYear() : year;
    month = month === -1 ? 1 : month;
    day = day === -1 ? 1 : day;
  }
  // The invariant culture's two-digit years run from 1950 to 2049
  if (twoDigitYear && fields.year !== -1) {
    year += year > 49 ? 1900 : 2000;
  }

  let hour = Math.max(fields.hour, 0);
  if (hour12) {
    // A 12-hour clock without an AM/PM designator reads as AM
    if (hour > 12) {
      return notRecognized;
    }
    hour = pm === true ? (hour === 12 ? 12 : hour + 12) : (hour === 12 ? 0 : hour);
  } else if ((pm === false && hour >= 12) || (pm === true && hour < 12)) {
    return notRecognized;
  }
  const minute = Math.max(fields.minute, 0);
  const second = Math.max(fields.second, 0);
  const millisecond = Math.max(fields.millisecond, 0);
  if (year < 1 || year > 9999 || month < 1 || month > 12 || day < 1 || day > daysInMonth(year, month)
    || hour > 23 || minute > 59 || second > 59) {
    return `The DateTime represented by the string '${input}' is not supported in calendar 'System.Globalization.GregorianCalendar'.`;
  }
  const utcDate = create(year, month, day, hour, minute, second, millisecond, DateTimeKind.Utc);
  if (fields.dayOfWeek !== -1 && fields.dayOfWeek !== utcDate.getUTCDay()) {
    return `String '${input}' was not recognized as a valid DateTime because the day of week was incorrect.`;
  } else if (offset !== null && Math.abs(offset) > 14 * 60) {
    return `The time zone offset of string '${input}' must be within plus or minus 14 hours.`;
  }

  // A date read with an offset is converted to local time, or to UTC with AdjustToUniversal, and a "Z"
  // read by "K" stays UTC with RoundtripKind. The Assume styles say what a date without one is
  if (offset !== null) {
    const instant = utcDate.getTime() - offset * 60_000;
    const toUtc = (styles & AdjustToUniversal) !== 0 || ((styles & RoundtripKind) !== 0 && utc);
    return DateTime(instant, toUtc ? DateTimeKind.Utc : DateTimeKind.Local);
  } else if ((styles & AssumeUniversal) !== 0) {
    const toUtc = (styles & AdjustToUniversal) !== 0;
    return DateTime(utcDate.getTime(), toUtc ? DateTimeKind.Utc : DateTimeKind.Local);
  } else if ((styles & AssumeLocal) !== 0) {
    const local = create(year, month, day, hour, minute, second, millisecond, DateTimeKind.Local);
    return (styles & AdjustToUniversal) !== 0 ? DateTime(local.getTime(), DateTimeKind.Utc) : local;
  } else {
    return create(year, month, day, hour, minute, second, millisecond);
  }
}

function checkExactStyles(styles: number) {
  if ((styles & ~255) !== 0) {
    throw ArgumentException_$ctor_Z721C83C5("An undefined DateTimeStyles value is being used. (Parameter 'style')");
  } else if ((styles & AssumeLocal) !== 0 && (styles & AssumeUniversal) !== 0) {
    throw ArgumentException_$ctor_Z721C83C5(
      "The DateTimeStyles values AssumeLocal and AssumeUniversal cannot be used together. (Parameter 'style')");
  } else if ((styles & RoundtripKind) !== 0 && (styles & (AdjustToUniversal | AssumeLocal | AssumeUniversal)) !== 0) {
    throw ArgumentException_$ctor_Z721C83C5(
      "The DateTimeStyles value RoundtripKind cannot be used with the values AssumeLocal, AssumeUniversal or AdjustToUniversal. (Parameter 'style')");
  }
}

// The first of the formats the input matches, or why none does
function parseExactFormats(input: string, format: string | string[], styles: number): IDateTime | string {
  const formats = typeof format === "string" ? [format] : format;
  if (formats.length === 0) {
    return "No format specifiers were provided.";
  }
  let failure = "";
  for (const f of formats) {
    if (f == null || f.length === 0) {
      return "Format specifier '' was invalid.";
    }
    const result = parseExactFormat(input, f, styles);
    if (typeof result !== "string") {
      return result;
    }
    failure = formats.length === 1 ? result : `String '${input}' was not recognized as a valid DateTime.`;
  }
  return failure;
}

export function parseExact(input: string, format: string | string[], styles: number = 0): IDateTime {
  if (input == null) {
    throw ArgumentNullException_$ctor_Z721C83C5("s");
  } else if (format == null) {
    throw ArgumentNullException_$ctor_Z721C83C5("format");
  }
  checkExactStyles(styles);
  const result = parseExactFormats(input, format, styles);
  if (typeof result === "string") {
    throw FormatException_$ctor_Z721C83C5(result);
  }
  return result;
}

export function tryParseExact(input: string, format: string | string[], styles: number, defValue: FSharpRef<IDateTime>): boolean {
  checkExactStyles(styles);
  const result = input == null || format == null ? "" : parseExactFormats(input, format, styles);
  if (typeof result === "string") {
    return false;
  }
  defValue.contents = result;
  return true;
}

export function create(
  year: number, month: number, day: number,
  h: number = 0, m: number = 0, s: number = 0,
  ms: number = 0, kind?: DateTimeKind) {
  const date = kind === DateTimeKind.Utc
    ? new Date(Date.UTC(year, month - 1, day, h, m, s, ms))
    : new Date(year, month - 1, day, h, m, s, ms);
  if (year <= 99) {
    if (kind === DateTimeKind.Utc) {
      date.setUTCFullYear(year, month - 1, day);
    } else {
      date.setFullYear(year, month - 1, day);
    }
  }
  const dateValue = date.getTime();
  if (isNaN(dateValue)) {
    throw new Exception("The parameters describe an unrepresentable Date.");
  }
  return DateTime(dateValue, kind);
}

export function createWithMicroseconds(
  year: number, month: number, day: number,
  h: number, m: number, s: number,
  ms: number, us: number, kind?: DateTimeKind) {
  if (us < 0 || us > 999) {
    throw new Exception("Valid values are between 0 and 999, inclusive. (Parameter 'microsecond')");
  }
  return create(year, month, day, h, m, s, ms, kind);
}

export function now() {
  return DateTime(Date.now(), DateTimeKind.Local);
}

export function utcNow() {
  return DateTime(Date.now(), DateTimeKind.Utc);
}

export function today() {
  return date(now());
}

export function isLeapYear(year: number) {
  return year % 4 === 0 && year % 100 !== 0 || year % 400 === 0;
}

export function daysInMonth(year: number, month: number) {
  return month === 2
    ? (isLeapYear(year) ? 29 : 28)
    : (month >= 8 ? (month % 2 === 0 ? 31 : 30) : (month % 2 === 0 ? 30 : 31));
}

export function toUniversalTime(date: IDateTime) {
  return date.kind === DateTimeKind.Utc ? date : DateTime(date.getTime(), DateTimeKind.Utc);
}

export function toLocalTime(date: IDateTime) {
  return date.kind === DateTimeKind.Local ? date : DateTime(date.getTime(), DateTimeKind.Local);
}

export function specifyKind(d: IDateTime, kind: DateTimeKind) {
  return create(year(d), month(d), day(d), hour(d), minute(d), second(d), millisecond(d), kind);
}

export function timeOfDay(d: IDateTime) {
  return hour(d) * 3600000
    + minute(d) * 60_000
    + second(d) * 1000
    + millisecond(d);
}

export function date(d: IDateTime) {
  return create(year(d), month(d), day(d), 0, 0, 0, 0, d.kind);
}

export function day(d: IDateTime) {
  return d.kind === DateTimeKind.Utc ? d.getUTCDate() : d.getDate();
}

export function hour(d: IDateTime) {
  return d.kind === DateTimeKind.Utc ? d.getUTCHours() : d.getHours();
}

export function millisecond(d: IDateTime) {
  return d.kind === DateTimeKind.Utc ? d.getUTCMilliseconds() : d.getMilliseconds();
}

export function minute(d: IDateTime) {
  return d.kind === DateTimeKind.Utc ? d.getUTCMinutes() : d.getMinutes();
}

export function month(d: IDateTime) {
  return (d.kind === DateTimeKind.Utc ? d.getUTCMonth() : d.getMonth()) + 1;
}

export function second(d: IDateTime) {
  return d.kind === DateTimeKind.Utc ? d.getUTCSeconds() : d.getSeconds();
}

export function year(d: IDateTime) {
  return d.kind === DateTimeKind.Utc ? d.getUTCFullYear() : d.getFullYear();
}

export function dayOfWeek(d: IDateTime) {
  return d.kind === DateTimeKind.Utc ? d.getUTCDay() : d.getDay();
}

export function dayOfYear(d: IDateTime) {
  const _year = year(d);
  const _month = month(d);
  let _day = day(d);
  for (let i = 1; i < _month; i++) {
    _day += daysInMonth(_year, i);
  }
  return _day;
}

export function add(d: IDateTime, ts: number) {
  const newDate = DateTime(d.getTime() + ts, d.kind);
  if (d.kind !== DateTimeKind.Utc) {
    const oldTzOffset = d.getTimezoneOffset();
    const newTzOffset = newDate.getTimezoneOffset();
    return oldTzOffset !== newTzOffset
      ? DateTime(newDate.getTime() + (newTzOffset - oldTzOffset) * 60_000, d.kind)
      : newDate;
  } else {
    return newDate;
  }
}

export function addDays(d: IDateTime, v: number) {
  return add(d, v * 86400000);
}

export function addHours(d: IDateTime, v: number) {
  return add(d, v * 3600000);
}

export function addMinutes(d: IDateTime, v: number) {
  return add(d, v * 60_000);
}

export function addSeconds(d: IDateTime, v: number) {
  return add(d, v * 1000);
}

export function addMilliseconds(d: IDateTime, v: number) {
  return add(d, v);
}

export function addTicks(d: IDateTime, v: int64) {
  return add(d, toFloat64(v / 10000n));
}

export function addYears(d: IDateTime, v: number) {
  const newMonth = month(d);
  const newYear = year(d) + v;
  const _daysInMonth = daysInMonth(newYear, newMonth);
  const newDay = Math.min(_daysInMonth, day(d));
  return create(newYear, newMonth, newDay, hour(d), minute(d), second(d),
    millisecond(d), d.kind);
}

export function addMonths(d: IDateTime, v: number) {
  const totalMonths = month(d) + v;
  const newMonth = ((totalMonths - 1) % 12 + 12) % 12 + 1;
  const yearOffset = Math.floor((totalMonths - 1) / 12);
  const newYear = year(d) + yearOffset;
  const _daysInMonth = daysInMonth(newYear, newMonth);
  const newDay = Math.min(_daysInMonth, day(d));
  return create(newYear, newMonth, newDay, hour(d), minute(d), second(d),
    millisecond(d), d.kind);
}

export function subtract<Input extends number | IDateTime, Output = Input extends number ? IDateTime : number>(d: IDateTime, that: Input): Output {
  return typeof that === "number"
    ? add(d, -that) as Output
    : d.getTime() - that.getTime() as Output;
}

export function toLongDateString(d: IDateTime) {
  return d.toDateString();
}

export function toShortDateString(d: IDateTime) {
  return d.toLocaleDateString();
}

export function toLongTimeString(d: IDateTime) {
  return d.toLocaleTimeString();
}

export function toShortTimeString(d: IDateTime) {
  return d.toLocaleTimeString().replace(/:\d\d(?!:)/, "");
}

export function equals(d1: IDateTime, d2: IDateTime) {
  return d1.getTime() === d2.getTime();
}

export const compare = compareDates;
export const compareTo = compareDates;

export function op_Addition(x: IDateTime, y: number) {
  return add(x, y);
}

export function op_Subtraction<Input extends number | IDateTime, Output = Input extends number ? IDateTime : number>(x: IDateTime, y: Input): Output {
  return subtract(x, y);
}

export function isDaylightSavingTime(x: IDateTime) {
  const jan = new Date(x.getFullYear(), 0, 1);
  const jul = new Date(x.getFullYear(), 6, 1);
  return isDST(jan.getTimezoneOffset(), jul.getTimezoneOffset(), x.getTimezoneOffset());
}

function isDST(janOffset: number, julOffset: number, tOffset: number) {
  return Math.min(janOffset, julOffset) === tOffset;
}

export default DateTime;
