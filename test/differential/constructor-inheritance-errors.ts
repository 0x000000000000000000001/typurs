class Instant extends (Date) {}
const DateAlias = Date;
class Day extends DateAlias {}

new Instant(true);
new Day("x", 2);
new Instant(1).nonexistent();
const wrong: string = Day.now();
