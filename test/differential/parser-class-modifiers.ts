export class Tokens {
  static public(value: number) { return value; }
  public private() { return 1; }
  protected static readonly handler = Tokens.public;
  readonly class = "class";
  function() { return this.class; }
}
const value = Tokens.public(new Tokens().private());
const label = new Tokens().function();

interface Described { readonly label: string }
interface Sized { size: number }
interface Entry extends Described, Sized {}
class Size { size = 0 }
class Row extends Size implements Entry, Described { label = "row" }
const entry: Entry = new Row();
