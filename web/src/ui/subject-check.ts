import { shortSha, summary, type Package, type Recording, type RulesCheck } from "../subject/recording";
import { h } from "./dom";

const ACTIONS_URL = "https://github.com/arthurepitech/glados/actions/workflows/ci.yml";

const BADGES: Record<RulesCheck["state"], string> = {
  verified: "Verified",
  failed: "Check failed",
  stale: "Not this version",
  missing: "Not recorded",
};

function reason(check: RulesCheck): string {
  switch (check.state) {
    case "verified":
      return `Recorded by CI on commit ${shortSha(check.recording.commit)}, the commit this site is built from.`;
    case "failed":
      return "The last recording found a parsing library, a parsing import, a Makefile rule or an error status the subject does not allow.";
    case "stale":
      return check.build === ""
        ? `This site was built outside CI, so it cannot tell whether the recording of commit ${shortSha(check.recording.commit)} matches its code.`
        : `This recording comes from commit ${shortSha(check.recording.commit)}, the site from commit ${shortSha(check.build)}: it does not prove this version.`;
    case "missing":
      return "This build carries no recording of the check: it was built outside CI, or the recording could not be read.";
  }
}

function packageItem(p: Package): HTMLElement {
  return h(
    "li",
    { class: `fn ${p.parsing ? "fn--refused" : "fn--allowed"}` },
    h("code", { class: "fn__name" }, `${p.name} ${p.version}`),
    h("span", { class: "fn__only" }, p.shipsWithGhc ? "ships with GHC" : "from Stackage"),
    h("span", { class: "fn__verdict" }, p.parsing ? "a parsing library" : "no parsing"),
  );
}

function details(recording: Recording): HTMLElement[] {
  const image = recording.image === "" ? "" : ` in ${recording.image.split("@")[0]} (pinned by digest)`;
  return [
    h("p", { class: "check__meta" }, `glados and glados-vm, built with the project's Makefile on ${recording.runner}${image}: ${recording.compiler}, Stack ${recording.stack}, snapshot ${recording.snapshot}.`),
    h("p", { class: "check__summary" }, `${summary(recording)}.`),
    h("ul", { class: "check__functions", "aria-label": "Packages of the build" }, ...recording.packages.map(packageItem)),
    h("h4", {}, "The sources"),
    h(
      "p",
      { class: "check__note" },
      recording.findings.length === 0
        ? `${recording.files} Haskell files of src/ and app/ scanned: no import of a parsing module (Text.Read and Text.ParserCombinators.ReadP included), no call of read or its relatives, no derived Read. ${recording.buildTools.length === 0 ? "No parser generator as a build tool." : ""}`
        : `${recording.findings.length} findings in ${recording.files} files: ${recording.findings.map((f) => `${f.file}:${f.line} ${f.what}`).join("; ")}.`,
    ),
    h("h4", {}, "Makefile rules, each run in CI"),
    h("ul", { class: "check__rules", "aria-label": "Makefile rules" }, ...recording.makefile.map((rule) => h("li", { class: `fn ${rule.works ? "fn--allowed" : "fn--refused"}` }, h("code", { class: "fn__name" }, rule.rule), h("span", { class: "fn__verdict" }, rule.works ? "works" : "fails")))),
    h("h4", {}, "Every kind of error exits with 84"),
    h(
      "ul",
      { class: "cases", "aria-label": "Error statuses" },
      ...recording.errors.map((e) =>
        h(
          "li",
          { class: `cases__row ${e.ok ? "cases__row--ok" : "cases__row--refused"}` },
          h("span", { class: "cases__name" }, e.name),
          e.message === "" ? h("span", { class: "cases__message cases__message--none" }, "nothing on the error output") : h("code", { class: "cases__message" }, e.message),
          h("span", { class: "cases__status" }, `status ${e.status}`),
        ),
      ),
    ),
  ];
}

/** The "Checked on every push" card: what CI recorded, and how far it proves this page. */
export function renderRulesCheck(check: RulesCheck): HTMLElement {
  const tone = check.state === "verified" ? "ok" : check.state === "failed" ? "error" : "warn";
  return h(
    "div",
    { class: `check check--${tone}`, "data-state": check.state },
    h("p", { class: "check__status" }, h("span", { class: "check__badge" }, BADGES[check.state]), h("span", {}, reason(check))),
    ...(check.state === "missing" ? [] : details(check.recording)),
    check.state === "verified" ? null : h("a", { class: "check__link", href: ACTIONS_URL, target: "_blank", rel: "noopener noreferrer" }, "See the checks of the latest commits"),
  );
}
