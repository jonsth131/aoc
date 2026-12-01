const createFrequencyMap = (items: number[]): Map<number, number> => {
  const frequencies = new Map<number, number>();

  for (const item of items) {
    frequencies.set(item, (frequencies.get(item) || 0) + 1);
  }

  return frequencies;
};

const productOfTopThree = (
  frequencies: Map<number, number>,
  highest: boolean = true,
): number => {
  const entries = [...frequencies.entries()].sort((a, b) =>
    highest ? b[1] - a[1] : a[1] - b[1],
  );

  return entries.slice(0, 3).reduce((product, [value]) => product * value, 1);
};

export function solve(input: string): [number, number] {
  const lines = input
    .trim()
    .split("\n")
    .map((line) => Number(line));

  const frequencies = createFrequencyMap(lines);

  return [
    productOfTopThree(frequencies, true),
    productOfTopThree(frequencies, false),
  ];
}
