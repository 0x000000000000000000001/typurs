interface Entry { key: number; key: number }
interface Name { value: string }
interface Name { value: number }
interface Action { run(): void }
interface Action { run: string }
interface Overloads { read(): string; read?(input: number): string }
type Choice = { id?: number; id: number };
var handlers: { fire: () => void; fire: (flag: boolean) => void };
type First = { (input: number): number; (input: string): string };
type Second = { (input: string): string; (input: number): number };
var overloaded: First;
var overloaded: Second;
var byIndex: { [key: string]: boolean };
var byIndex: { [key: number]: boolean };
var callable: { new(): string };
var callable: { (): string };
interface Early { field: string }
class Early { field = 1; }
class Late { size = 1; }
interface Late { size: boolean }
interface Hybrid { read: number }
class Hybrid { read() {} }
