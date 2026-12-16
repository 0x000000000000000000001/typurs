export interface Line {
  quantity: number
  unitPrice: number
  discount?: number
}

export function subtotal(item: Line): number {
  return item.quantity * item.unitPrice - (item.discount ?? 0)
}
