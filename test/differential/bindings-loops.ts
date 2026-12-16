let items = [1];
for (const items of items) {}
for (let field in field) {}
for (const key in "hello") {}
for (let key in null) {}
for (const key: Missing of [1]) {}
for (const key of [1]) { var key; }
for (let i = 0; i < 10; i++) { var i = 0; }
{ let alias; { var alias = 1; } }
var entry: string;
for (var entry of [1, 2]) {}
for (var pending of [1]) {}
pending;
var recursive = { value: recursive };
const self = self;
let count: number = count;
