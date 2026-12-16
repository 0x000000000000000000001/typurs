import { type Line as Item, subtotal } from "./price.mjs"

type Currency = "EUR" | "USD"
interface Invoice<T> {
  amount: T
  currency: Currency
}

const line: Item = { quantity: 3, unitPrice: 15, discount: 3 }
const format = (invoice: Invoice<number>): string =>
  invoice.amount + " " + invoice.currency

export const receipt = format({ amount: subtotal(line), currency: "EUR" })
