import { describe, expect, it } from "vitest";
import { cycloneDx, uuidV5, type ShippedComponent } from "../../scripts/sbom";

const COMMIT = "0123456789abcdef0123456789abcdef01234567";
const shipped: ShippedComponent[] = [
  { name: "GHC runtime system", version: "9.10", licence: "BSD-3-Clause", url: "https://www.haskell.org/ghc/", part: "The runtime", purl: "pkg:generic/ghc-rts@9.10" },
  { name: "@fontsource/jetbrains-mono", version: "5.3.0", licence: "OFL-1.1", url: "https://github.com/fontsource/font-files", part: "Font files", purl: "pkg:npm/%40fontsource/jetbrains-mono@5.3.0" },
];

/** The test actions/attest applies (src/sbom.ts of actions/attest v4.1.0) before it attests a CycloneDX SBOM. */
const attestAcceptsCycloneDx = (sbom: { bomFormat?: string; serialNumber?: string; specVersion?: string }) =>
  !!(sbom.bomFormat && sbom.serialNumber && sbom.specVersion);

describe("uuidV5", () => {
  it("gives the UUID of RFC 4122 for a known name", () => {
    expect(uuidV5("www.example.com", "6ba7b810-9dad-11d1-80b4-00c04fd430c8")).toBe("2ed6657d-e927-568b-95e1-2665a8aea6a2");
  });

  it("is a version 5 UUID, the same for the same name", () => {
    expect(uuidV5("a")).toMatch(/^[0-9a-f]{8}-[0-9a-f]{4}-5[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$/);
    expect(uuidV5("a")).toBe(uuidV5("a"));
    expect(uuidV5("a")).not.toBe(uuidV5("b"));
  });
});

describe("cycloneDx", () => {
  const sbom = cycloneDx(shipped, COMMIT);

  it("is a document actions/attest accepts", () => {
    expect(attestAcceptsCycloneDx(sbom)).toBe(true);
    expect(sbom).toMatchObject({ bomFormat: "CycloneDX", specVersion: "1.6", version: 1 });
    expect(sbom.serialNumber).toMatch(/^urn:uuid:[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$/);
  });

  it("is the same for the same commit, another for another commit", () => {
    expect(cycloneDx(shipped, COMMIT)).toEqual(sbom);
    expect(cycloneDx(shipped, "f".repeat(40)).serialNumber).not.toBe(sbom.serialNumber);
  });

  it("names each component once, with its licence and package URL, under the site", () => {
    expect(sbom.metadata.component).toMatchObject({ type: "application", name: "glados-web", version: COMMIT });
    expect(sbom.components.map((component) => component["bom-ref"])).toEqual(["pkg:generic/ghc-rts@9.10", "pkg:npm/%40fontsource/jetbrains-mono@5.3.0"]);
    expect(sbom.components[1]).toMatchObject({ name: "@fontsource/jetbrains-mono", version: "5.3.0", licenses: [{ expression: "OFL-1.1" }] });
    expect(sbom.dependencies).toEqual([{ ref: "glados-web", dependsOn: sbom.components.map((component) => component["bom-ref"]) }]);
  });
});
