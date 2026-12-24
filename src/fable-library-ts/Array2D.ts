import {
  ArgumentException_$ctor_Z384F8060 as ArgumentException,
  IndexOutOfRangeException_$ctor as IndexOutOfRangeException,
  NullReferenceException_$ctor as NullReferenceException,
} from "./System.ts";
import { toString } from "./Types.ts";
import {
  arrayHash,
  combineHashCodes,
  compare,
  compareArrays,
  equalArrays,
  equalArraysWith,
  hashByReference,
  IComparable,
  IHashable,
  isArrayLike,
  MutableArray,
  Nullable,
} from "./Util.ts";

type ArrayCons<T> = new (length: number) => MutableArray<T>;

export class Array2D<T> implements Iterable<T>, IComparable<Array2D<T>>, IHashable {
  public readonly data: MutableArray<T>;
  public readonly length1: number;
  public readonly length2: number;

  constructor(data: MutableArray<T>, length1: number, length2: number) {
    this.data = data;
    this.length1 = length1;
    this.length2 = length2;
  }

  public get [hashByReference](): boolean {
    return true;
  }

  public get length(): number {
    return this.data.length;
  }

  public [Symbol.iterator](): Iterator<T> {
    return this.data[Symbol.iterator]();
  }

  public Equals(other: Array2D<T>): boolean {
    return other instanceof Array2D
      && this.length1 === other.length1
      && this.length2 === other.length2
      && equalArrays(this.data, other.data);
  }

  public CompareTo(other: Array2D<T>): number {
    return compare(this.length1, other.length1)
      || compare(this.length2, other.length2)
      || compareArrays(this.data, other.data);
  }

  public GetHashCode(): number {
    return combineHashCodes([this.length1, this.length2, arrayHash(this.data)]);
  }

  public toString(): string {
    const rows: string[] = [];
    for (let i = 0; i < this.length1; i++) {
      const items: string[] = [];
      for (let j = 0; j < this.length2; j++) {
        const item = this.data[i * this.length2 + j];
        items.push(typeof item === "string" ? `"${item}"` : toString(item));
      }
      rows.push(`[${items.join("; ")}]`);
    }
    return `[${rows.join("\n ")}]`;
  }
}

export function isSystemArray(x: unknown): boolean {
  return isArrayLike(x) || x instanceof Array2D;
}

export function equalsWith<T>(equals: (x: T, y: T) => boolean, source1: Nullable<Array2D<T>>, source2: Nullable<Array2D<T>>): boolean {
  if (source1 == null) { return source2 == null; }
  if (source2 == null) { return false; }
  return source1.length1 === source2.length1
    && source1.length2 === source2.length2
    && equalArraysWith(source1.data, source2.data, equals);
}

function checkLength(name: string, length: number) {
  if (length < 0) {
    throw ArgumentException(`The input must be non-negative.\n${name} = ${length}`, name);
  }
}

function allocate<T>(length1: number, length2: number, cons?: ArrayCons<T>): MutableArray<T> {
  checkLength("length1", length1);
  checkLength("length2", length2);
  const length = length1 * length2;
  return cons != null ? new cons(length) : new Array<T>(length);
}

export function create<T>(length1: number, length2: number, value: T, cons?: ArrayCons<T>): Array2D<T> {
  const data = allocate(length1, length2, cons);
  for (let i = 0; i < data.length; i++) {
    data[i] = value;
  }
  return new Array2D(data, length1, length2);
}

export const zeroCreate: <T>(length1: number, length2: number, zero: T, cons?: ArrayCons<T>) => Array2D<T> = create;

export function initialize<T>(length1: number, length2: number, f: (i: number, j: number) => T, cons?: ArrayCons<T>): Array2D<T> {
  const data = allocate(length1, length2, cons);
  let index = 0;
  for (let i = 0; i < length1; i++) {
    for (let j = 0; j < length2; j++) {
      data[index++] = f(i, j);
    }
  }
  return new Array2D(data, length1, length2);
}

export function ofRows<T>(rows: Iterable<Iterable<T>>, cons?: ArrayCons<T>): Array2D<T> {
  const items = Array.from(rows, (row) => Array.from(row));
  const length2 = items.length > 0 ? items[0].length : 0;
  if (items.some((row) => row.length !== length2)) {
    throw ArgumentException("The arrays have different lengths.", "vals");
  }
  return initialize(items.length, length2, (i, j) => items[i][j], cons);
}

export function length<T>(source: Array2D<T>): number {
  return source.data.length;
}

export function length1<T>(source: Array2D<T>): number {
  return source.length1;
}

export function length2<T>(source: Array2D<T>): number {
  return source.length2;
}

export function rank<T>(source: Nullable<Array2D<T>>): number {
  if (source == null) { throw NullReferenceException(); }
  return 2;
}

export function getLength<T>(source: Array2D<T>, dimension: number): number {
  switch (dimension) {
    case 0: return source.length1;
    case 1: return source.length2;
    default: throw IndexOutOfRangeException();
  }
}

export function getLowerBound<T>(source: Array2D<T>, dimension: number): number {
  getLength(source, dimension);
  return 0;
}

export function getUpperBound<T>(source: Array2D<T>, dimension: number): number {
  return getLength(source, dimension) - 1;
}

function indexOf<T>(source: Array2D<T>, i: number, j: number): number {
  if (i < 0 || i >= source.length1 || j < 0 || j >= source.length2) {
    throw IndexOutOfRangeException();
  }
  return i * source.length2 + j;
}

export function getItem<T>(source: Array2D<T>, i: number, j: number): T {
  return source.data[indexOf(source, i, j)];
}

export function setItem<T>(target: Array2D<T>, i: number, j: number, value: T): void {
  target.data[indexOf(target, i, j)] = value;
}

export function iterate<T>(f: (x: T) => void, source: Array2D<T>): void {
  const data = source.data;
  for (let i = 0; i < data.length; i++) {
    f(data[i]);
  }
}

export function iterateIndexed<T>(f: (i: number, j: number, x: T) => void, source: Array2D<T>): void {
  for (let i = 0; i < source.length1; i++) {
    for (let j = 0; j < source.length2; j++) {
      f(i, j, source.data[i * source.length2 + j]);
    }
  }
}

export function map<T, U>(f: (x: T) => U, source: Array2D<T>, cons?: ArrayCons<U>): Array2D<U> {
  const data = allocate(source.length1, source.length2, cons);
  for (let i = 0; i < data.length; i++) {
    data[i] = f(source.data[i]);
  }
  return new Array2D(data, source.length1, source.length2);
}

export function mapIndexed<T, U>(f: (i: number, j: number, x: T) => U, source: Array2D<T>, cons?: ArrayCons<U>): Array2D<U> {
  return initialize(source.length1, source.length2, (i, j) => f(i, j, source.data[i * source.length2 + j]), cons);
}

export function copy<T>(source: Array2D<T>): Array2D<T> {
  return new Array2D(source.data.slice(), source.length1, source.length2);
}

export function copyTo<T>(
  source: Array2D<T>, sourceIndex1: number, sourceIndex2: number,
  target: Array2D<T>, targetIndex1: number, targetIndex2: number,
  count1: number, count2: number,
): void {
  const check = (name: string, index: number, count: number, length: number) => {
    if (index < 0 || count < 0 || index + count > length) {
      throw ArgumentException("The index is outside the legal range.", name);
    }
  };
  check("count1", sourceIndex1, count1, source.length1);
  check("count2", sourceIndex2, count2, source.length2);
  check("count1", targetIndex1, count1, target.length1);
  check("count2", targetIndex2, count2, target.length2);
  for (let i = 0; i < count1; i++) {
    for (let j = 0; j < count2; j++) {
      setItem(target, targetIndex1 + i, targetIndex2 + j, getItem(source, sourceIndex1 + i, sourceIndex2 + j));
    }
  }
}

function getRange(start: Nullable<number>, finish: Nullable<number>, length: number): [number, number] {
  const first = Math.max(start ?? 0, 0);
  return [first, Math.max(Math.min(finish ?? length - 1, length - 1) - first + 1, 0)];
}

function getTargetRange(start: Nullable<number>, finish: Nullable<number>, length: number): [number, number] {
  const first = start ?? 0;
  return [first, Math.max((finish ?? length - 1) - first + 1, 0)];
}

function newData<T>(source: Array2D<T>, length: number): MutableArray<T> {
  return new (source.data.constructor as ArrayCons<T>)(length);
}

export function getSlice<T>(source: Array2D<T>, start1: Nullable<number>, finish1: Nullable<number>, start2: Nullable<number>, finish2: Nullable<number>): Array2D<T> {
  const [first1, count1] = getRange(start1, finish1, source.length1);
  const [first2, count2] = getRange(start2, finish2, source.length2);
  const data = newData(source, count1 * count2);
  for (let i = 0; i < count1; i++) {
    for (let j = 0; j < count2; j++) {
      data[i * count2 + j] = getItem(source, first1 + i, first2 + j);
    }
  }
  return new Array2D(data, count1, count2);
}

export function getSliceFixed1<T>(source: Array2D<T>, index1: number, start2: Nullable<number>, finish2: Nullable<number>): MutableArray<T> {
  const [first, count] = getRange(start2, finish2, source.length2);
  const data = newData(source, count);
  for (let j = 0; j < count; j++) {
    data[j] = getItem(source, index1, first + j);
  }
  return data;
}

export function getSliceFixed2<T>(source: Array2D<T>, start1: Nullable<number>, finish1: Nullable<number>, index2: number): MutableArray<T> {
  const [first, count] = getRange(start1, finish1, source.length1);
  const data = newData(source, count);
  for (let i = 0; i < count; i++) {
    data[i] = getItem(source, first + i, index2);
  }
  return data;
}

function getSourceItem<T>(source: MutableArray<T>, index: number): T {
  if (index >= source.length) {
    throw IndexOutOfRangeException();
  }
  return source[index];
}

export function setSlice<T>(target: Array2D<T>, start1: Nullable<number>, finish1: Nullable<number>, start2: Nullable<number>, finish2: Nullable<number>, source: Array2D<T>): void {
  const [first1, count1] = getTargetRange(start1, finish1, target.length1);
  const [first2, count2] = getTargetRange(start2, finish2, target.length2);
  for (let i = 0; i < count1; i++) {
    for (let j = 0; j < count2; j++) {
      setItem(target, first1 + i, first2 + j, getItem(source, i, j));
    }
  }
}

export function setSliceFixed1<T>(target: Array2D<T>, index1: number, start2: Nullable<number>, finish2: Nullable<number>, source: MutableArray<T>): void {
  const [first, count] = getRange(start2, finish2, target.length2);
  for (let j = 0; j < count; j++) {
    setItem(target, index1, first + j, getSourceItem(source, j));
  }
}

export function setSliceFixed2<T>(target: Array2D<T>, start1: Nullable<number>, finish1: Nullable<number>, index2: number, source: MutableArray<T>): void {
  const [first, count] = getRange(start1, finish1, target.length1);
  for (let i = 0; i < count; i++) {
    setItem(target, first + i, index2, getSourceItem(source, i));
  }
}
