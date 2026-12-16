interface Mapper {
  id<T>(value: T): T;
  sum(first: number, ...more: number[]): number;
}
const logic: Mapper = {
  id<T>(value: T) { return value; },
  sum(first: number, ...more: number[]) {
    return more.reduce((sum, n) => sum + n, first);
  }
};
const copy: <T>(value: T) => T = function<T>(value: T) { return value; };
const doubled = [1, 2, 3].map(function(n) { return n * 2; });
const total: number = logic.sum(copy(1), logic.id(2), doubled[0]);
function items<T>(...args: T[]): T[] { return args; }
const names: string[] = items("a", "b", "c");
