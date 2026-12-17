class Early extends Later.Base {}
const read = Later.Nested.Other;
namespace First {
  export class Child extends Later.Base {}
  export class Local extends Parent {}
}
declare class AmbientChild extends Later.Base {}
class Initializers {
  instance = Later.Base;
  static eager = Later.Base;
}
function delayed() {
  class Safe extends Later.Base {}
  return Safe;
}
class Parent {}
namespace Later {
  export class Base {}
  export namespace Nested {
    export class Other {}
  }
}
class After extends Later.Nested.Other {}
declare namespace Types {
  class Ambient {}
}
class External extends Types.Ambient {}
