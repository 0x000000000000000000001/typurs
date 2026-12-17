interface Features {
  plugins?: { register: (name: string) => void }[];
  observers?: { update: (count: number) => void }[];
}
declare function init<T, K extends keyof T>(target: T, key: K, build: () => T[K]): void;
declare const app: Features;

init(app, "plugins", () => [{ register: name => name.trim() }]);
init(app, "observers", () => [{ update: count => count.toFixed() }]);
init(app, "plugins", () => [{ register: name => name.missing() }]);

declare function pair<T, U>(items: [T, U]): [U, T];
const wrong: [string, number] = pair(["x", 1]);
declare function put<E, B extends E>(items: E[], item: B): B;
put([] as [string, number][], ["x", "bad"]);
