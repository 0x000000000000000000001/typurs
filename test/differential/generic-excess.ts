declare function readOne<T>(input: { value: T }): T;
const invalid = readOne({value: 1, missing: "hi"});
const key = Symbol();
declare function readKey<T>(input: { [key]: T }): T;
const valid = readKey({ [key]: 5 });
const invalid2 = readKey({ [key]: 5, [Symbol.match]: true });
