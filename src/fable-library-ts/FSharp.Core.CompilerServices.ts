import { disposeSafe, getEnumerator, isArrayLike } from "./Util.ts";
import { empty, FSharpList } from "./List.ts";
import { class_type, TypeInfo } from "./Reflection.ts";

export function Collector_addToArray<T>(values: Iterable<T>, array: T[]): void {
  if (isArrayLike(values)) {
    for (let i = 0; i < values.length; i++) {
      array.push(values[i]);
    }
  } else if (values instanceof FSharpList) {
    let node: FSharpList<T> = values;
    while (node.tail != null) {
      array.push(node.head);
      node = node.tail as FSharpList<T>;
    }
  } else {
    const enumerator = getEnumerator(values);
    try {
      while (enumerator["System.Collections.IEnumerator.MoveNext"]()) {
        array.push(enumerator["System.Collections.Generic.IEnumerator`1.get_Current"]());
      }
    } finally {
      disposeSafe(enumerator);
    }
  }
}

const chainLength = 64;

export class ListCollector$1<T> {
  private first: FSharpList<T> | undefined = undefined;
  private last: FSharpList<T> | undefined = undefined;
  // Adds left in the current chain; 1 makes the next Add start a chain
  private left = 1;
  // V8 scavenges a long chain of young list nodes on one thread
  private links: FSharpList<T>[] | undefined = undefined;

  public Add(value: T): void {
    const node = new FSharpList<T>(value, undefined);
    if (--this.left !== 0) this.last!.tail = node; else this.startChain(node);
    this.last = node;
  }

  public AddMany(values: Iterable<T>): void {
    if (isArrayLike(values)) {
      for (let i = 0; i < values.length; i++) {
        this.Add(values[i]);
      }
    } else if (values instanceof FSharpList) {
      let node: FSharpList<T> = values;
      while (node.tail != null) {
        this.Add(node.head);
        node = node.tail as FSharpList<T>;
      }
    } else {
      const enumerator = getEnumerator(values);
      try {
        while (enumerator["System.Collections.IEnumerator.MoveNext"]()) {
          this.Add(enumerator["System.Collections.Generic.IEnumerator`1.get_Current"]());
        }
      } finally {
        disposeSafe(enumerator);
      }
    }
  }

  public AddManyAndClose(values: Iterable<T>): FSharpList<T> {
    if (values instanceof FSharpList) {
      return this.closeWith(values);
    }
    this.AddMany(values);
    return this.Close();
  }

  public Close(): FSharpList<T> {
    return this.closeWith(empty<T>());
  }

  private startChain(node: FSharpList<T>): void {
    const last = this.last;
    if (last === undefined) {
      this.first = node;
    } else {
      const links = this.links ??= [];
      links.push(last, node);
    }
    this.left = chainLength;
  }

  private linkChains(links: FSharpList<T>[]): void {
    for (let i = 0; i < links.length; i += 2) {
      links[i].tail = links[i + 1];
    }
    this.links = undefined;
  }

  private closeWith(tail: FSharpList<T>): FSharpList<T> {
    const last = this.last;
    if (last === undefined) {
      return tail;
    }
    if (this.links !== undefined) {
      this.linkChains(this.links);
    }
    last.tail = tail;
    const res = this.first!;
    this.first = undefined;
    this.last = undefined;
    this.left = 1;
    return res;
  }
}

export function ListCollector$1_$reflection(gen0: TypeInfo): TypeInfo {
  return class_type("Microsoft.FSharp.Core.CompilerServices.ListCollector`1", [gen0], ListCollector$1);
}

export function ListCollector$1_$ctor<T>(): ListCollector$1<T> {
  return new ListCollector$1<T>();
}
