type Format = (n: number) => string;
const accept: Iterable<Format> = [x=>x.toFixed()];
const bad: Iterable<Format> = [x=>x.trim()];
const wrong: Iterable<Format> = [x=>x];
const wrongValue: Iterable<string> = [1,2,3];
const normal: string[] = [1,2,3];
const literals: Iterable<"a" | "b"> = ["a","b"];
const object: Iterable<{ run: Format }> = [{run: x => x.toFixed()}];
