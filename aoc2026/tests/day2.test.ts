import { test, expect, describe } from "bun:test";
import { solve } from "../days/day2";

describe("day02", () => {
  test("part1 - roygbv", async () => {
    const result = solve("roygbv");
    expect(result[0]).toBe(11);
  });

  test("part1 - obbvb", async () => {
    const result = solve("obbvb");
    expect(result[0]).toBe(16);
  });

  test("part1 - vbgyor", async () => {
    const result = solve("vbgyor");
    expect(result[0]).toBe(30);
  });

  test("part1 - vvvvvv", async () => {
    const result = solve("vvvvvv");
    expect(result[0]).toBe(35);
  });

  test("part2 - rybryb", async () => {
    const result = solve("rybryb");
    expect(result[1]).toBe(32);
  });

  test("part2 - vrvbvg", async () => {
    const result = solve("vrvbvg");
    expect(result[1]).toBe(33);
  });

  test("part2 - groovyyoyo", async () => {
    const result = solve("groovyyoyo");
    expect(result[1]).toBe(55);
  });

  test("part2 - roygbvroygbvroygbv", async () => {
    const result = solve("roygbvroygbvroygbv");
    expect(result[1]).toBe(103);
  });
});
