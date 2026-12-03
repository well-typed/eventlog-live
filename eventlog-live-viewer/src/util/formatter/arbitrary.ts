import { format, Formatter } from "../formatter";

const arbitraryBaseAndUnit = [
  "",
  "K",
  "M",
  "G",
  "T",
  "P",
  "E",
  "Z",
  "Y",
  "R",
  "Q",
]
  .entries()
  .map(([exponent, unit]): [number, string] => [1000 ** exponent, unit])
  .toArray()
  .reverse();

const arbitraryFormatter: Formatter = (value) => {
  if (value === null) {
    return "--";
  } else {
    const absValue = Math.abs(value);
    for (const [base, unit] of arbitraryBaseAndUnit) {
      if (absValue >= base) return `${format(value / base, 3)}${unit}`;
    }
    return `${value}`;
  }
};

export default arbitraryFormatter;
