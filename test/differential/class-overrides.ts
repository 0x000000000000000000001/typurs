class Original {
  action = () => 1;
  value = 2;
  get count() { return 3; }
  get run() { return () => 4; }
  work() { return 5; }
}
class Modified extends Original {
  action() { return 1; }
  value!: number;
  count = 3;
  run() { return 4; }
  get work() { return () => 5; }
}
class Alternate extends Original {
  get value() { return 2; }
}
class Dictionary { [k: string]: number; }
class InvalidEntry extends Dictionary { name = "task"; }
class Existing { [Symbol.toStringTag]() { return "tag"; } }
class InvalidIndex extends Existing { [key: symbol]: number; }
class First extends Second {}
class Second extends First {}
class Unrelated extends Second {}
class Secret extends Original { private value: number; }
interface Extra { x: number }
interface Combined extends Extra {}
class Combined { y = 2; }
class Inherits extends Combined { x!: number; y!: number; }
