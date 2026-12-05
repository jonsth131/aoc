type Point = {
  x: number;
  y: number;
};

const findSquareCount = (
  values: number[][],
  includeRotated = false,
): number => {
  const height = values.length;
  const width = values[0]?.length ?? 0;

  if (height === 0 || width === 0) return 0;

  const points: Point[] = [];
  const marked = new Set<string>();

  for (let y = 0; y < height; y++) {
    for (let x = 0; x < width; x++) {
      if (values[y]?.[x] === 1) {
        points.push({ x, y });
        marked.add(`${x},${y}`);
      }
    }
  }

  const hasPoint = (x: number, y: number) =>
    x >= 0 && x < width && y >= 0 && y < height && marked.has(`${x},${y}`);

  const squares = new Set<string>();

  for (let i = 0; i < points.length; i++) {
    const a = points[i]!;

    for (let j = i + 1; j < points.length; j++) {
      const b = points[j]!;
      const dx = b.x - a.x;
      const dy = b.y - a.y;

      if (!includeRotated && dx !== 0 && dy !== 0) continue;

      for (const direction of [-1, 1]) {
        const rx = -direction * dy;
        const ry = direction * dx;

        const c = { x: a.x + rx, y: a.y + ry };
        const d = { x: b.x + rx, y: b.y + ry };

        if (!hasPoint(c.x, c.y) || !hasPoint(d.x, d.y)) continue;

        const key = [a, b, c, d]
          .map(({ x, y }) => `${x},${y}`)
          .sort()
          .join("|");

        squares.add(key);
      }
    }
  }

  return squares.size;
};

export function solve(input: string): [number, number] {
  const lines = input.trim().split("\n");
  const values = lines.map((line) =>
    line.split("").map((c) => (c === "#" ? 1 : 0)),
  );

  return [findSquareCount(values), findSquareCount(values, true)];
}
