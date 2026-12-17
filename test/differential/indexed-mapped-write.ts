type Values<T> = { [K in keyof T]: string | undefined };
type Tagged<T> = Values<T> & { flag: boolean };
type Key<T> = keyof T;
type Value<T> = Tagged<T>[Key<T>];

function copy<T>(source: Tagged<T>, plain: Values<T>, value: Value<T>) {
    let target!: Tagged<T>, key!: Key<T>;
    const read: string | undefined = source[key];
    target[key] = source[key];
    target[key] = value;
    target[key] = undefined;
    target[key] = "text";
    plain[key] = undefined;
    plain[key] = "text";
    plain[key] = 123;
}
