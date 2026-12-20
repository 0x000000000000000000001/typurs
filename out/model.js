
export function describe(item, limit) {
  return item.amount > limit ? item.label : "low";
}
