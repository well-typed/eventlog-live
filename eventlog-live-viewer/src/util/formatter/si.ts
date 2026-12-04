import { format, Formatter } from "../formatter";
import * as z from "../z";

const siPrefixList = [
  "q",
  "r",
  "y",
  "z",
  "a",
  "f",
  "p",
  "n",
  "μ",
  "m",
  "",
  "k",
  "M",
  "G",
  "T",
  "P",
  "E",
  "Z",
  "Y",
  "R",
  "Q",
];

const siPrefix = z.literal(siPrefixList);

export type SIPrefix = z.infer<typeof siPrefix>;

const siPrefixAndBaseList = siPrefixList
  .entries()
  .map(([i, prefix]): [SIPrefix, number] => [prefix, (i - 10) * 3])
  .toArray()
  .reverse();

function exponentFor(prefix: SIPrefix) {
  const [_prefix, exponent] = siPrefixAndBaseList.find(
    ([prefix_, _exponent]) => prefix === prefix_,
  )!;
  return exponent;
}

const siFormatter = (basePrefix?: SIPrefix, unit?: string): Formatter => {
  if (basePrefix === undefined) basePrefix = "";
  if (unit === undefined) unit = "";
  const normalisingExponent = -exponentFor(basePrefix);
  return (value) => {
    if (value === null) {
      return "--";
    } else {
      const absValue = Math.abs(value);
      for (const [prefix, exponent] of siPrefixAndBaseList) {
        const adjExponent = exponent + normalisingExponent;
        const adjBase = 10 ** adjExponent;
        if (absValue >= adjBase) {
          return `${format(value / adjBase, 3)}${prefix}${unit}`;
        }
      }
      return "";
    }
  };
};

export default siFormatter;
