const calculateDistance = (input: string): number => {
  const pattern = "roygbv";
  let position = 0;
  let loops = 0;

  for (const char of input) {
    const index = pattern.indexOf(char);

    if (index <= position) {
      loops++;
    }

    position = index;
  }

  return loops * pattern.length + position;
};

const rearrange = (input: string): string => {
  const pattern = "rvbgyo";
  const counts = new Map<string, number>();

  for (const char of input) {
    counts.set(char, (counts.get(char) ?? 0) + 1);
  }

  return [...pattern]
    .map((char) => char.repeat(counts.get(char) ?? 0))
    .join("");
};

export function solve(input: string): [number, number] {
  return [calculateDistance(input), calculateDistance(rearrange(input))];
}
