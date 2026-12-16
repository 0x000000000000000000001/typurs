class Task {
  field = () => "task";
  run() { return this.field(); }
  static label = "work";
}
class ChildTask extends Task {
  constructor(flag: boolean) {
    const early = this.run();
    super.run();
    if (flag) super();
    this.run();
  }
  inspect() {
    super.field();
    super();
    function nested() {
      this.run();
      super.run();
    }
  }
}
class Root { constructor() { super(); } }
class NoBase {
  inspect() { super.run(); super["run"](); }
}
class Detached extends null {
  constructor() { super(); }
  static read() { return super.field; }
}
