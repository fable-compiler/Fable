import { Exception, IComparable, IEquatable, IHashable, combineHashCode, combineHashCodes, compare, compareArrays, equalArrays, equals, getExceptionMessage, numberHash, structuralHash } from "./Util.ts";

// This type is only used internally for .ts files in the library
// F# Result type is in Choice.fs
export type Result<T> = { tag: "ok"; value: T } | { tag: "error"; error: string };

export function seqToString<T>(self: Iterable<T>): string {
  let count = 0;
  let str = "[";
  for (const x of self) {
    if (count === 0) {
      str += toStringQuoted(x);
    } else if (count === 100) {
      str += "; ...";
      break;
    } else {
      str += "; " + toStringQuoted(x);
    }
    count++;
  }
  return str + "]";
}

// Structured (%A-style) rendering of a value used as an element/field of a
// container. F#'s structured formatting (which records, unions, lists, etc.
// use in their ToString) quotes strings, e.g. `["a"; "b"]` and `{ Name = "John" }`.
function toStringQuoted(x: any, callStack = 0): string {
  return typeof x === "string" ? "\"" + x + "\"" : toString(x, callStack);
}

export function toString(x: any, callStack = 0): string {
  if (x != null && typeof x === "object") {
    if (typeof x.toString === "function" && x.toString !== Object.prototype.toString) {
      return x.toString();
    } else if (Symbol.iterator in x) {
      return seqToString(x);
    } else { // TODO: Date?
      const cons = Object.getPrototypeOf(x)?.constructor;
      return cons === Object && callStack < 10
        ? "{| " + Object.entries(x).map(([k, v]) => k + " = " + toStringQuoted(v, callStack + 1)).join("\n   ") + " |}"
        : cons?.name ?? "";
    }
  }
  return String(x);
}

export function toStringOrEmpty(x: any): string {
  return x == null ? "" : toString(x) ?? "";
}

export function unionToString(name: string, fields: any[]) {
  if (fields.length === 0) {
    return name;
  } else {
    let fieldStr;
    let withParens = true;
    if (fields.length === 1) {
      fieldStr = toStringQuoted(fields[0]);
      withParens = fieldStr.indexOf(" ") >= 0;
    } else {
      fieldStr = fields.map((x: any) => toStringQuoted(x)).join(", ");
    }
    return name + (withParens ? " (" : " ") + fieldStr + (withParens ? ")" : "");
  }
}

export type UnionField<Fields extends any[], Index extends string> = Index extends keyof Fields ? Fields[Index] : undefined;

// Not a member of Union, because a member `fields` of an F# union can override the getter
export function unionFields(x: any, count: number = x.$fieldCounts()[x.tag] ?? 0): any[] {
  switch (count) {
    case 0: return [];
    case 1: return [x.$f0];
    case 2: return [x.$f0, x.$f1];
    case 3: return [x.$f0, x.$f1, x.$f2];
    default: {
      const fields = [x.$f0, x.$f1, x.$f2, x.$f3];
      for (let i = 4; i < count; i++) {
        fields.push(x["$f" + i]);
      }
      return fields;
    }
  }
}

export abstract class Union<Tag extends number, Name extends string, Fields extends any[] = any[]> implements IEquatable<Union<Tag, Name>>, IComparable<Union<Tag, Name>> {
  abstract readonly tag: Tag;
  abstract cases(): string[];
  abstract $fieldCounts(): number[];

  public get fields(): Fields {
    return unionFields(this) as Fields;
  }

  public get name(): Name {
    return this.cases()[this.tag] as Name;
  }

  public toJSON() {
    const fields = unionFields(this);
    return fields.length === 0 ? this.name : [this.name].concat(fields);
  }

  public toString() {
    return unionToString(this.name, unionFields(this));
  }

  public GetHashCode() {
    let h = combineHashCode(0, numberHash(this.tag));
    const fields = unionFields(this);
    for (let i = 0; i < fields.length; i++) {
      h = combineHashCode(h, structuralHash(fields[i]));
    }
    return h;
  }

  public Equals(other: Union<Tag, Name>) {
    if (this === other) {
      return true;
    } else if (this.constructor !== other.constructor) {
      return false;
    } else if (this.tag === other.tag) {
      return equalArrays(unionFields(this), unionFields(other));
    } else {
      return false;
    }
  }

  public CompareTo(other: Union<Tag, Name>) {
    if (this === other) {
      return 0;
    } else if (this.constructor !== other.constructor) {
      return -1;
    } else if (this.tag === other.tag) {
      return compareArrays(unionFields(this), unionFields(other));
    } else {
      return this.tag < other.tag ? -1 : 1;
    }
  }
}

function recordToJSON<T>(self: T) {
  const o: any = {};
  const keys = Object.keys(self as any);
  for (let i = 0; i < keys.length; i++) {
    o[keys[i]] = (self as any)[keys[i]];
  }
  return o;
}

const recordsBeingFormatted = new Set<any>();

// FSharp.Core prints "..." for a value that is already being formatted
function recordToString<T>(self: T) {
  if (recordsBeingFormatted.has(self)) {
    return "...";
  }
  recordsBeingFormatted.add(self);
  try {
    return "{ " + Object.entries(self as any).map(([k, v]) => k + " = " + toStringQuoted(v)).join("\n  ") + " }";
  } finally {
    recordsBeingFormatted.delete(self);
  }
}

function recordGetHashCode<T>(self: T) {
  // Snapshot all values before calling any user-defined hash functions.
  const values = Object.values(self as any);
  let hash = 0;
  for (let i = 0; i < values.length; i++) {
    hash = combineHashCode(hash, structuralHash(values[i]));
  }
  return hash;
}

const hasOwn = Object.prototype.hasOwnProperty;

function recordEquals<T>(self: T, other: T) {
  if (self === other) {
    return true;
  } else if ((self as any).constructor !== (other as any).constructor) {
    return false;
  } else {
    for (const k in self) {
      if (!hasOwn.call(self, k)) {
        continue;
      }
      const a = (self as any)[k];
      const b = (other as any)[k];
      if (a !== b && !equals(a, b)) {
        return false;
      }
    }
    return true;
  }
}

function recordCompareTo<T>(self: T, other: T) {
  if (self === other) {
    return 0;
  } else if ((self as any).constructor !== (other as any).constructor) {
    return -1;
  } else {
    for (const k in self) {
      if (!hasOwn.call(self, k)) {
        continue;
      }
      const a = (self as any)[k];
      const b = (other as any)[k];
      if (a !== b) {
        const result = compare(a, b);
        if (result !== 0) {
          return result;
        }
      }
    }
    return 0;
  }
}

export abstract class Record implements IEquatable<Record>, IComparable<Record>, IHashable {
  toJSON() { return recordToJSON(this); }
  toString() { return recordToString(this); }
  GetHashCode() { return recordGetHashCode(this); }
  Equals(other: Record) { return recordEquals(this, other); }
  CompareTo(other: Record) { return recordCompareTo(this, other); }
}

export class FSharpRef<T> {
  private readonly getter: (() => T) | undefined;
  private readonly setter: ((v: T) => void) | undefined;
  private value: T | undefined;

  get contents() {
    return this.getter === undefined ? this.value as T : this.getter();
  }

  set contents(v) {
    if (this.setter === undefined) {
      this.value = v;
    } else {
      this.setter(v);
    }
  }

  // Same field layout on both paths so every cell shares one hidden class
  constructor(contentsOrGetter: T | (() => T), setter?: (v: T) => void) {
    if (typeof setter === "function") {
      this.getter = contentsOrGetter as () => T;
      this.setter = setter;
      this.value = undefined;
    } else {
      this.getter = undefined;
      this.setter = undefined;
      this.value = contentsOrGetter as T;
    }
  }
}

// EXCEPTIONS

export abstract class FSharpException extends Exception
  implements IEquatable<FSharpException>, IComparable<FSharpException> {
  toJSON() { return recordToJSON(this); }
  toString() {
    return typeof (this as any)["System.Exception.get_Message"] === "function"
      ? getExceptionMessage(this)
      : recordToString(this);
  }
  GetHashCode() { return recordGetHashCode(this); }
  Equals(other: FSharpException) { return recordEquals(this, other); }
  CompareTo(other: FSharpException) { return recordCompareTo(this, other); }
}

export class MatchFailureException extends FSharpException {
  public arg1: string;
  public arg2: number;
  public arg3: number;

  constructor(arg1: string, arg2: number, arg3: number) {
    super();
    this.arg1 = arg1;
    this.arg2 = arg2 | 0;
    this.arg3 = arg3 | 0;
    this.message = "The match cases were incomplete";
  }
}

export class Attribute {
}
