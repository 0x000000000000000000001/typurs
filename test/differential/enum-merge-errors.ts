enum Mark { First }
enum Mark { Second = 8 }
enum Mark { Third }
enum Mark { Fourth }
const wrong: Mark.Second = Mark.First;
const invalid: Mark = 100;
const missing = Mark.Absent;
Mark = Mark;

enum Tag { Same = 1 }
enum Tag { Same = 2 }
enum Color { Red = 1 }
export enum Color { Green = 2 }
interface Conflict { label: string }
enum Conflict { Ready }

function readBefore(n: number) {
  switch (n) {
    case 0:
      return Layer.B;
    case 1:
      enum Layer { A = 4 }
    case 2:
      enum Layer { B = A + 1 }
      return Layer.Bad;
  }
}

declare enum Ambient { A }
declare enum Ambient { B }
enum First { A }
enum First { B = 2 }
interface First { unrelated: string }
