/**
 * The SBOM of what the site ships, as CycloneDX 1.6 JSON, from the third-party.json the build
 * writes (itself taken from the bundle). actions/attest only accepts a CycloneDX document with
 * a bomFormat, a specVersion and a serialNumber; CI also validates it with cyclonedx-cli.
 *
 * Usage: node scripts/sbom.ts dist/third-party.json OUTPUT.json (GITHUB_SHA names the commit)
 */
import { createHash } from "node:crypto";
import { readFileSync, writeFileSync } from "node:fs";
import { pathToFileURL } from "node:url";

export interface ShippedComponent {
  name: string;
  version: string;
  licence: string;
  url: string;
  part: string;
  purl: string;
}

/** The namespace RFC 4122 gives to URLs, for name-based UUIDs. */
const URL_NAMESPACE = "6ba7b811-9dad-11d1-80b4-00c04fd430c8";
const SITE = "glados-web";

/** A name-based UUID (version 5, SHA-1): the same name always gives the same UUID. */
export function uuidV5(name: string, namespace: string = URL_NAMESPACE): string {
  const hash = createHash("sha1").update(Buffer.from(namespace.replace(/-/g, ""), "hex")).update(name).digest();
  hash.writeUInt8((hash.readUInt8(6) & 0x0f) | 0x50, 6);
  hash.writeUInt8((hash.readUInt8(8) & 0x3f) | 0x80, 8);
  const hex = hash.subarray(0, 16).toString("hex");
  return [hex.slice(0, 8), hex.slice(8, 12), hex.slice(12, 16), hex.slice(16, 20), hex.slice(20)].join("-");
}

/** The SBOM of COMMIT, the same document for the same commit and components. */
export function cycloneDx(components: readonly ShippedComponent[], commit: string) {
  return {
    bomFormat: "CycloneDX",
    specVersion: "1.6",
    serialNumber: `urn:uuid:${uuidV5(`https://github.com/arthurepitech/glados/commit/${commit}`)}`,
    version: 1,
    metadata: {
      component: { type: "application", "bom-ref": SITE, name: SITE, version: commit, purl: `pkg:github/arthurepitech/glados@${commit}` },
    },
    components: components.map((component) => ({
      type: "library",
      "bom-ref": component.purl,
      name: component.name,
      version: component.version,
      description: component.part,
      licenses: [{ expression: component.licence }],
      purl: component.purl,
      externalReferences: [{ type: "website", url: component.url }],
    })),
    dependencies: [{ ref: SITE, dependsOn: components.map((component) => component.purl) }],
  };
}

function isShipped(value: unknown): value is ShippedComponent {
  if (typeof value !== "object" || value === null) return false;
  const entry = value as Record<string, unknown>;
  return ["name", "version", "licence", "url", "part", "purl"].every((key) => typeof entry[key] === "string");
}

function main(input: string | undefined, output: string | undefined): void {
  if (input === undefined || output === undefined) throw new Error("usage: node scripts/sbom.ts THIRD-PARTY.json OUTPUT.json");
  const components: unknown = JSON.parse(readFileSync(input, "utf8"));
  if (!Array.isArray(components) || components.length === 0 || !components.every(isShipped)) throw new Error(`${input}: not a list of shipped components`);
  writeFileSync(output, `${JSON.stringify(cycloneDx(components, process.env.GITHUB_SHA ?? "unknown"), null, 2)}\n`);
  console.log(`${output}: ${components.length} components`);
}

if (process.argv[1] !== undefined && import.meta.url === pathToFileURL(process.argv[1]).href) main(process.argv[2], process.argv[3]);
