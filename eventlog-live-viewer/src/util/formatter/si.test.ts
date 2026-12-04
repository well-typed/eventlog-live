import { describe, expect, test } from "@jest/globals";
import siFormatter from "./si";

describe("SI formatter", () => {
  test("null", () => expect(siFormatter("", "s")(null)).toBe("--"));
  test("0.0001", () => expect(siFormatter("", "s")(0.0001)).toBe("100μs"));
  test("0.001", () => expect(siFormatter("", "s")(0.001)).toBe("1ms"));
  test("0.01", () => expect(siFormatter("", "s")(0.01)).toBe("10ms"));
  test("0.1", () => expect(siFormatter("", "s")(0.1)).toBe("100ms"));
  test("1", () => expect(siFormatter("", "s")(1)).toBe("1s"));
  test("10", () => expect(siFormatter("", "s")(10)).toBe("10s"));
  test("100", () => expect(siFormatter("", "s")(100)).toBe("100s"));
  test("1000", () => expect(siFormatter("", "s")(1000)).toBe("1ks"));
  test("10000", () => expect(siFormatter("", "s")(10000)).toBe("10ks"));
  test("100000", () => expect(siFormatter("", "s")(100000)).toBe("100ks"));
  test("1000000", () => expect(siFormatter("", "s")(1000000)).toBe("1Ms"));
  test("10000000", () => expect(siFormatter("", "s")(10000000)).toBe("10Ms"));
  test("100000000", () =>
    expect(siFormatter("", "s")(100000000)).toBe("100Ms"));
  test("1000000000", () =>
    expect(siFormatter("", "s")(1000000000)).toBe("1Gs"));
  test("10000000000", () =>
    expect(siFormatter("", "s")(10000000000)).toBe("10Gs"));

  test("0.0001", () => expect(siFormatter("n", "s")(0.0001)).toBe("100fs"));
  test("0.001", () => expect(siFormatter("n", "s")(0.001)).toBe("1ps"));
  test("0.01", () => expect(siFormatter("n", "s")(0.01)).toBe("10ps"));
  test("0.1", () => expect(siFormatter("n", "s")(0.1)).toBe("100ps"));
  test("1", () => expect(siFormatter("n", "s")(1)).toBe("1ns"));
  test("10", () => expect(siFormatter("n", "s")(10)).toBe("10ns"));
  test("100", () => expect(siFormatter("n", "s")(100)).toBe("100ns"));
  test("1000", () => expect(siFormatter("n", "s")(1000)).toBe("1μs"));
  test("10000", () => expect(siFormatter("n", "s")(10000)).toBe("10μs"));
  test("100000", () => expect(siFormatter("n", "s")(100000)).toBe("100μs"));
  test("1000000", () => expect(siFormatter("n", "s")(1000000)).toBe("1ms"));
  test("10000000", () => expect(siFormatter("n", "s")(10000000)).toBe("10ms"));
  test("100000000", () =>
    expect(siFormatter("n", "s")(100000000)).toBe("100ms"));
  test("1000000000", () =>
    expect(siFormatter("n", "s")(1000000000)).toBe("1s"));
  test("10000000000", () =>
    expect(siFormatter("n", "s")(10000000000)).toBe("10s"));
});
