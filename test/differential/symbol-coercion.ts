declare let token: symbol, mixed: symbol | string;
declare let text: string, value: number, input: any;
text += (token);
token += text;
const join = (token) + text;
const combine = text + (mixed || text);
const compare = value > (token);
const other = (mixed) <= token;
const numeric = token + value;
const dynamic = input + token;
function keyOf<T extends string | symbol>(key: T) {
    return `key ${key}`;
}
function asNumber<S extends symbol>(key: S) {
    const value = +key;
    return key + "";
}
