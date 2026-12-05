import { test, expect, describe } from "bun:test";
import { solve } from "../days/day3";

describe("day03", () => {
  test("part1 - large square", async () => {
    const input = `#...#
.....
.....
.....
#...#`;
    const result = solve(input);
    expect(result[0]).toBe(1);
  });

  test("part1 - upper right medium square", async () => {
    const input = `.#..#
.....
.....
.#..#
.....`;
    const result = solve(input);
    expect(result[0]).toBe(1);
  });

  test("part1 - all squares", async () => {
    const input = `#####
#####
#####
#####
#####`;
    const result = solve(input);
    expect(result[0]).toBe(30);
  });

  test("part1 - five squares", async () => {
    const input = `#.#.#
.....
#.#.#
.....
#.#.#`;
    const result = solve(input);
    expect(result[0]).toBe(5);
  });

  test("part2 - rotated once", async () => {
    const input = `.#...
....#
.....
#....
...#.`;
    const result = solve(input);
    expect(result[1]).toBe(1);
  });

  test("part2 - rotated twice", async () => {
    const input = `..#..
.....
#...#
.....
..#..`;
    const result = solve(input);
    expect(result[1]).toBe(1);
  });

  test("part2 - rotated twice", async () => {
    const input = `#.###
.##.#
##.##
.#.#.
.##.#`;
    const result = solve(input);
    expect(result[1]).toBe(5);
  });

  test("part2 - filled grid", async () => {
    const input = `#######
#######
#######
#######
#######
#######
#######`;
    const result = solve(input);
    expect(result[1]).toBe(196);
  });
});
