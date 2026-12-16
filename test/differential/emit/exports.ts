export interface Product { price: number; quantity: number; }
export type Currency = "EUR" | "USD";
function identity<T>(value: T): T { return value; }
const multiply = (p: Product): number => p.price * p.quantity;
const order = { price: 6, quantity: 7 } satisfies Product;
export const total: number = multiply(identity<Product>(order));
export const currency: Currency = "EUR" as Currency;
export const note: string = "🚀 /* keep: number */";
