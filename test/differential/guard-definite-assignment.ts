declare function isNumber(n: unknown): n is number;

function inspect() {
  let item: number | string;
  if (typeof item === "number") {
    item.toFixed();
    item.trim();
  } else {
    item.trim();
  }
  if (isNumber(item)) {
    item.toFixed();
    item.trim();
  } else {
    item.trim();
  }
  item;
}

function read() {
  let label: string;
  if (label) {
    label.toUpperCase();
    const later = () => label;
    function shared() { return label; }
  } else {
    label;
  }
  if (!label) return;
  label;
}

function missing() {
  let data: { name: string };
  if (data.name) data;
  let amount: number;
  if (typeof amount === "undefined") amount;
}
