import { test, expect, describe } from "bun:test";
import { solve } from "../days/day1";
import { readInput } from "../utils/file";

describe("day01", () => {
  test("part1", async () => {
    const input = await readInput(1, true);
    const result = solve(input);
    expect(result[0]).toBe(186276);
  });

  test("part2", async () => {
    const input = await readInput(1, true);
    const result = solve(input);
    expect(result[1]).toBe(193050);
  });
});
