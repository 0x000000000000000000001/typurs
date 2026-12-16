interface Items<T> { [name: string]: T }
interface Labels extends Items<string> { text: string }
interface Extra { count: number }
interface Counts extends Items<number>, Extra {}
interface Bag { [key: string]: number | string }
interface Bag { [key: number]: number; label: string }
interface Narrow { [key: string]: 1 }
interface Small extends Narrow, Items<number> {}
interface Alpha { id: string }
interface Beta { id: string }
interface Both extends Alpha, Beta {}
interface Generic { f<T>(x: T): T }
interface Renamed { f<U>(x: U): U }
interface Compatible extends Generic, Renamed {}
interface Sequences { [key: string]: { length: number } }
interface Sequences { [index: number]: string }
interface Inherited extends Sequences { title: string }
