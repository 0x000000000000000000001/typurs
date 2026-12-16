interface Entity { label: string }
export interface Container<T extends Entity = Entity> { value: T }
export class Holder<T extends Entity = Entity> {
  value: T;
  constructor(value: T) { this.value = value; }
  get<U extends T = T>(other: U): U { return other }
}
export function identify<T extends Entity>(value:T): T { return value; }
export type List<T extends Entity = Entity> = Container<T>[];
export interface Builder { new(label:string): Entity }
export interface Transform { <T>(value:T): T }
export interface Cache<T> { [name:string]: T }
export function read<T extends object, K extends keyof T>(obj:T, key:K):T[K] { return obj[key] }
