interface Entry { interface: string; let: number; static: boolean; }
const row: Entry = { interface: "ok", let: 1, static: true };
const count: number = row.let;
class Access { private(): string { return row.interface; } }
const myself: string = new Access().private();
