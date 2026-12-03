export type Formatter = (value: number | null) => string;

/**
 * Format a number to a given number of digits.
 */
export function format(n: number, digits: number): string {
  const ndigits = Math.floor(Math.max(0, Math.log10(Math.abs(n)))) + 1;
  const precision = Math.max(0, digits - ndigits);
  const nstring = n.toFixed(precision);
  return precision <= 0 ? nstring : nstring.replace(/\.?0+$/, "");
}
