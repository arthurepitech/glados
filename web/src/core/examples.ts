/** The example programs of the repository (examples/), with the standard input of those that read it. */

export interface Example {
  name: string;
  source: string;
  input: string;
}

const sources: Record<string, string> = import.meta.glob("../../../examples/glados/*.gld", { query: "?raw", import: "default", eager: true });
const inputs: Record<string, string> = import.meta.glob("../../../examples/glados/*.in", { query: "?raw", import: "default", eager: true });

/** The order a visitor meets them in. */
const ORDER = ["hello", "factorial", "operators", "closures", "lists", "quicksort", "primes", "strings", "tailcalls", "input", "division"];

export function examples(): Example[] {
  const byName = (path: string) => path.slice(path.lastIndexOf("/") + 1).replace(/\.(gld|in)$/, "");
  const all = Object.entries(sources).map(([path, source]) => {
    const name = byName(path);
    const input = Object.entries(inputs).find(([inputPath]) => byName(inputPath) === name)?.[1] ?? "";
    return { name, source, input };
  });
  const rank = (name: string) => (ORDER.includes(name) ? ORDER.indexOf(name) : ORDER.length);
  return all.sort((a, b) => rank(a.name) - rank(b.name) || a.name.localeCompare(b.name));
}
