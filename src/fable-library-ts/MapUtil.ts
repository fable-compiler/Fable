import { Exception, equals, IMap, IMapOrWeakMap, ISet } from "./Util.ts";
import { FSharpRef, Union, unionFields } from "./Types.ts";
import { ArgumentException_$ctor_Z721C83C5 } from "./System.ts";
import { KeyNotFoundException_$ctor_Z721C83C5 } from "./System.Collections.Generic.ts";

const CaseRules = {
  None: 0,
  LowerFirst: 1,
  SnakeCase: 2,
  SnakeCaseAllCaps: 3,
  KebabCase: 4,
  LowerAll: 5,
};

function dashify(str: string, separator: string) {
  return str.replace(/[a-z]?[A-Z]/g, (m) => m.length === 1
    ? m.toLowerCase()
    : m.charAt(0) + separator + m.charAt(1).toLowerCase());
}

function changeCase(str: string, caseRule: number) {
  switch (caseRule) {
    case CaseRules.LowerFirst:
      return str.charAt(0).toLowerCase() + str.slice(1);
    case CaseRules.SnakeCase:
      return dashify(str, "_");
    case CaseRules.SnakeCaseAllCaps:
      return dashify(str, "_").toUpperCase();
    case CaseRules.KebabCase:
      return dashify(str, "-");
    case CaseRules.LowerAll:
      return str.toLowerCase();
    case CaseRules.None:
    default:
      return str;
  }
}

export function keyValueList(fields: Iterable<any>, caseRule = CaseRules.None) {
  const obj: { [k: string]: any } = {};
  const definedCaseRule = caseRule;

  function fail(kvPair: any) {
    throw new Exception("Cannot infer key and value of " + String(kvPair));
  }
  function assign(key: string, caseRule: number, value: any) {
    key = changeCase(key, caseRule);
    obj[key] = value;
  }

  for (let kvPair of fields) {
    let caseRule = CaseRules.None;
    if (kvPair == null) {
      fail(kvPair);
    }
    // Deflate unions and use the defined case rule
    if (kvPair instanceof Union) {
      const name = kvPair.cases()[kvPair.tag];
      const caseFields = unionFields(kvPair);
      kvPair = caseFields.length === 0 ? name : [name].concat(caseFields);
      caseRule = definedCaseRule;
    }
    if (Array.isArray(kvPair)) {
      switch (kvPair.length) {
        case 0:
          fail(kvPair);
          break;
        case 1:
          assign(kvPair[0], caseRule, true);
          break;
        case 2:
          const value = kvPair[1];
          assign(kvPair[0], caseRule, value);
          break;
        default:
          assign(kvPair[0], caseRule, kvPair.slice(1));
      }
    } else if (typeof kvPair === "string") {
      assign(kvPair, caseRule, true);
    } else {
      fail(kvPair);
    }
  }
  return obj;
}

// TODO: Move these methods to Map and Set modules
export function containsValue<K, V>(v: V, map: IMap<K, V>) {
  for (const kv of map) {
    if (equals(v, kv[1])) {
      return true;
    }
  }
  return false;
}

export function tryGetValue<K, V>(map: IMapOrWeakMap<K, V>, key: K, defaultValue: FSharpRef<V>): boolean {
  if (map.has(key)) {
    defaultValue.contents = map.get(key) as V;
    return true;
  }
  return false;
}

export function addToSet<T>(v: T, set: ISet<T>) {
  if (set.has(v)) {
    return false;
  }
  set.add(v);
  return true;
}

export function tryAddToDict<K, V>(dict: IMapOrWeakMap<K, V>, k: K, v: V) {
  if (dict.has(k)) {
    return false;
  }
  dict.set(k, v);
  return true;
}

function keyToString<K>(k: K): string {
  return typeof k === "boolean" ? (k ? "True" : "False") : String(k);
}

function duplicateKeyError<K>(k: K) {
  return ArgumentException_$ctor_Z721C83C5("An item with the same key has already been added. Key: " + keyToString(k));
}

function keyNotFoundError<K>(key: K) {
  return KeyNotFoundException_$ctor_Z721C83C5(`The given key '${keyToString(key)}' was not present in the dictionary.`);
}

export function addToDict<K, V>(dict: IMapOrWeakMap<K, V>, k: K, v: V) {
  if (dict.has(k)) {
    throw duplicateKeyError(k);
  }
  dict.set(k, v);
}

export function dictionaryOfSeq<K, V>(pairs: Iterable<[K, V]>): Map<K, V> {
  const dict = new Map<K, V>();
  for (const [k, v] of pairs) {
    addToDict(dict, k, v);
  }
  return dict;
}

const nativeMapGet = Map.prototype.get;

export function getItemFromDict<K, V = any>(map: IMap<K, V>, key: K) {
  // A `get` other than the native one can have side effects for a missing key, for example to create the value
  if (map.get === nativeMapGet) {
    const value = map.get(key);
    if (value !== undefined || map.has(key)) {
      return value as V;
    }
  } else if (map.has(key)) {
    return map.get(key) as V;
  }
  throw keyNotFoundError(key);
}

export function getItemFromDictOrCreate<K, V>(map: IMapOrWeakMap<K, V>, key: K, createValue: (key: K) => V) {
  if (map.has(key)) {
    return map.get(key) as V;
  }
  const value = createValue(key);
  map.set(key, value);
  return value;
}

export function setItemsInDict<K, V, D extends IMapOrWeakMap<K, V>>(dict: D, pairs: Iterable<[K, V]>): D {
  for (const [k, v] of pairs) {
    dict.set(k, v);
  }
  return dict;
}

interface IStructuralDictionary<K, V> extends IMap<K, V> {
  findPair(key: K): [K, V] | undefined;
  tryAdd(key: K, value: V): boolean;
}

interface IStructuralHashSet<T> extends ISet<T> {
  tryAdd(item: T): boolean;
}

// Interop code can give a native Map or Set to the functions below
function isStructuralDictionary<K, V>(map: IMap<K, V>): map is IStructuralDictionary<K, V> {
  return typeof (map as IStructuralDictionary<K, V>).findPair === "function";
}

export function tryGetValueStructural<K, V>(map: IMap<K, V>, key: K, defaultValue: FSharpRef<V>): boolean {
  if (!isStructuralDictionary(map)) {
    return tryGetValue(map, key, defaultValue);
  }
  const pair = map.findPair(key);
  if (pair != null) {
    defaultValue.contents = pair[1];
    return true;
  }
  return false;
}

export function getItemFromDictStructural<K, V = any>(map: IMap<K, V>, key: K): V {
  if (!isStructuralDictionary(map)) {
    return getItemFromDict(map, key);
  }
  const pair = map.findPair(key);
  if (pair == null) {
    throw keyNotFoundError(key);
  }
  return pair[1];
}

export function tryAddToDictStructural<K, V>(dict: IMap<K, V>, k: K, v: V): boolean {
  return isStructuralDictionary(dict) ? dict.tryAdd(k, v) : tryAddToDict(dict, k, v);
}

export function addToDictStructural<K, V>(dict: IMap<K, V>, k: K, v: V) {
  if (!tryAddToDictStructural(dict, k, v)) {
    throw duplicateKeyError(k);
  }
}

export function addToSetStructural<T>(v: T, set: ISet<T>): boolean {
  const structural = set as IStructuralHashSet<T>;
  return typeof structural.tryAdd === "function" ? structural.tryAdd(v) : addToSet(v, set);
}
