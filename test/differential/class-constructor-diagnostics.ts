class Generic { constructor<T>(arg: T) {} }
class Annotated { constructor(): number {} }
class Receiver { constructor(this: Receiver) {} }
class Static { static constructor() {} }
class Named { "constructor" = 1; }
class Computed { ["constructor"] = 1; }
class InvalidReturn {
  value = 1;
  constructor(flag: boolean) {
    if (flag) return "bad";
    return {value: false};
  }
}
declare class Ambient { constructor() {} }
