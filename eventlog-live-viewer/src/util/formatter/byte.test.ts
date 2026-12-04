import { describe, expect, test } from "@jest/globals";
import format from "./byte";

describe("byte formatter", () => {
  test.each([
    { bytes: 1_200, expected: "1.2kB" },
    { bytes: 1_200_000, expected: "1.2MB" },
    { bytes: 1_200_000_000, expected: "1.2GB" },
  ])("format bytes", ({ bytes, expected }) => {
    expect(format(bytes)).toBe(expected);
  });
});
