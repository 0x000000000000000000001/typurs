type Digit = 0 | 1 | 2 | 3 | 4 | 5 | 6 | 7 | 8 | 9;
type Room = `R${Digit}${Digit}${Digit}${Digit}`;
type Huge = `R${Digit}${Digit}${Digit}${Digit}${Digit}`;
type Empty = `${Digit}${Digit}${Digit}${Digit}${Digit}${never}`;
