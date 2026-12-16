const nested = `x=${`v=${4 as number}`} | ${{ count: 3 }.count}`;
const bad: string = `answer=${missingNumber}`;
