class CalendarDay extends Date {}
class Instant extends (Date) {}
class EventDate extends (Date as typeof Date) {}
const DateAlias = Date;
class Copy extends DateAlias {}

const day: number = new CalendarDay(2026, 11, 12).getDate();
const text: string = new Instant(0).toISOString();
const hour: number = new EventDate("2026").getHours();
const copy: Date = new Copy(new Date());
const stamp: number = Instant.now();
const current: Date = new Instant();

class Parser extends (RegExp) {}
class Label extends (String) {}
class Row extends (Object) {}
const ok: boolean = new Parser("abc", "g").test("abc");
