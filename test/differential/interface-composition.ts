interface Properties { x: string; y: string }
interface Dictionary { [s: string]: number }
interface Combined extends Dictionary, Properties {}
interface NewIndex extends Properties { [s: string]: number }
interface NewMember extends Dictionary { x: string }
interface NewNumber extends Dictionary { [s: number]: string }
interface NumberMap { [s: number]: string }
interface NewString extends NumberMap { [s: string]: number }
interface FromBases extends Dictionary, NumberMap {}
interface Duplicate { [s: string]: number }
interface Duplicate { [s: string]: number }
interface Split extends Dictionary {}
interface Split { y: string }
interface First { x: string }
interface Second { x: number }
interface Reopened extends First {}
interface Reopened extends Second {}
interface Override extends First, Second { x: string }
interface Pair<T> { value: T }
interface Ambiguous extends Pair<string>, Pair<number> {}
interface SplitMap { [s: number]: string; label: boolean }
interface SplitMap { [s: string]: number }
interface Incompatible { [s: string]: string }
interface BadBases extends Dictionary, Incompatible {}
interface StrictSequences { [key: string]: { length: string } }
interface StrictSequences { [index: number]: string }
interface Inherited extends Dictionary { a: string }
interface Inherited extends Dictionary { a: string }
interface Required { value: number }
interface Optional { value?: number }
interface Mixed extends Required, Optional {}
interface Erased { f(x: any): any }
interface Identity { f<T>(x: T): T }
interface AmbiguousMethod extends Erased, Identity {}
