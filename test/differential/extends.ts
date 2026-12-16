interface Entity<T> { id: T }
interface HasName { name: string }
interface Product extends Entity<number>, HasName { price: number }
const product: Product = { price: 2, id: 5, name: "cup" };
const identifier: number = product.id;
