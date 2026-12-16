declare const obj: { name: string; enabled: boolean; count?: number };
const { name: label, count = 0, ...flags } = obj;
const wrongLabel: number = label;
const wrongCount: string = count;
const wrongFlag: string = flags.enabled;
flags.name;
const { invalid } = obj;
const { a, ...b } = 1;
const [first, ...others] = [1, "x", "y"];
const wrongFirst: string = first;
const wrongRest: number[] = others;
const [invalidFirst] = false;
const [one, two] = [1];
const [a1, ...invalidRest, last] = [1, 2];
const { ...invalidObject, enabled } = obj;
const [head, ...trailing,] = [1, 2];
const [x,x] = [1,2];
const {missing};
const fn = ({ n }, [m]) => n + m;
function wrong({ n }: { n: number }, [text]: string[]) {
  const num: number = text;
  const str: string = n;
}
