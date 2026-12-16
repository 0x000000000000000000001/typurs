type Factory = undefined | new (key:string) => number;
type Mapper = string & (n:number) => string;
type Setter = | (value:string) => void;
type Constructor = & new () => object;
type Generic = string | /* comment */ <T>(x:T) => T;
type Split = number |
  () => number;
type Good = string | ((value:string) => number);
type GoodFactory = string & (new () => object);
type Explicit = string | {new (): number};
