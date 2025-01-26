import { expect, test, type Page } from "@playwright/test";

const SUBJECT_URL = "https://github.com/Studio-17/Epitech-Subjects/blob/main/Semester-5/B-FUN-500/GlaDOS/GlaDOS/B-FUN-500_GLaDOS.pdf";
const subjectLink = (page: Page) => page.getByRole("list", { name: "Elsewhere" }).getByRole("link").first();
const lisp = (page: Page) => page.locator("#lisp-app");
const language = (page: Page) => page.locator("#language-app");
const ours = (page: Page) => lisp(page).locator(".compare__side").first();
const verdict = (page: Page) => lisp(page).locator(".verdict");
const outcome = (page: Page) => language(page).locator(".language__outcome .outcome");

/** Picks a program of part 1 as a visitor would: by typing part of its name, then choosing it. */
async function pickProgram(page: Page, name: string): Promise<void> {
  const label = name.replace(/^(subject|difference)-/, "");
  await lisp(page).getByRole("combobox", { name: "Program" }).fill(label);
  await lisp(page).getByRole("option", { name: label, exact: true }).click();
}

async function pickExample(page: Page, name: string): Promise<void> {
  await language(page).getByRole("combobox", { name: "Example" }).click();
  await language(page).getByRole("option", { name: `${name}.gld`, exact: true }).click();
}

async function ready(page: Page): Promise<void> {
  await expect(verdict(page).locator(".badge")).toBeVisible({ timeout: 20_000 });
  await expect(outcome(page)).toBeVisible({ timeout: 20_000 });
}

test.beforeEach(async ({ page }) => {
  await page.goto("/");
  await ready(page);
});

test.describe("part 1, next to Chez Scheme", () => {
  test("opens on the subject's first example, identical to Chez", async ({ page }) => {
    await expect(lisp(page).locator("#lisp-source")).toHaveValue("(define foo 21)\n(* foo 2)\n");
    await expect(ours(page).locator(".outcome__stdout")).toHaveText("42\n");
    await expect(verdict(page)).toContainText("Identical");
  });

  test("shows an error with the subject's message and status 84, as Chez's", async ({ page }) => {
    await pickProgram(page, "subject-error");
    await expect(ours(page).locator(".outcome__stderr")).toHaveText("*** ERROR : variable foo is not bound.\n");
    await expect(ours(page).locator(".outcome__status")).toHaveText("exit status 84");
    await expect(verdict(page)).toContainText("Identical");
  });

  test("explains a difference on purpose", async ({ page }) => {
    await pickProgram(page, "difference-decimal");
    await expect(verdict(page)).toContainText("Different on purpose: Part 1's numbers are integers");
    await expect(verdict(page).locator(".badge")).toHaveText("Differs on purpose");
  });

  test("runs an edited program, and no longer compares it", async ({ page }) => {
    await lisp(page).locator("#lisp-source").fill("(define (sq x) (* x x))\n(sq 12)\n");
    await expect(verdict(page).locator(".badge")).toHaveText("Edited");
    await lisp(page).getByRole("button", { name: "Run" }).click();
    await expect(ours(page).locator(".outcome__stdout")).toHaveText("144\n");
  });
});

test.describe("part 2, the language", () => {
  test("runs the first example on the virtual machine", async ({ page }) => {
    await expect(outcome(page).locator(".outcome__stdout")).toHaveText("Hello from GLaDOS!\nWelcome to the Enrichment Center - 21 characters\n");
    await expect(outcome(page).locator(".outcome__status")).toHaveText("exit status 0");
  });

  test("feeds the standard input of the page to input()", async ({ page }) => {
    await pickExample(page, "input");
    await expect(outcome(page).locator(".outcome__stdout")).toContainText("Hello, Chell!");
    await language(page).getByLabel("Standard input, read by input()").fill("Wheatley\n3\n");
    await language(page).getByRole("button", { name: "Run" }).click();
    await expect(outcome(page).locator(".outcome__stdout")).toContainText("In ten years you will be 13");
  });

  test("shows a runtime error with its place and status 84", async ({ page }) => {
    await pickExample(page, "division");
    await expect(outcome(page).locator(".outcome__stderr")).toHaveText("program.gld:3:20: runtime error: division by zero\n");
    await expect(outcome(page).locator(".outcome__status")).toHaveText("exit status 84");
  });

  test("stops a program that prints forever", async ({ page }) => {
    await language(page).locator("#language-source").fill("while True:\n    print('cake')\n");
    await language(page).getByRole("button", { name: "Run" }).click();
    await expect(outcome(page).locator(".outcome__status")).toHaveText("stopped after 1024 KiB of output");
  });

  test("shows the tokens, the tree, the bytecode and its file", async ({ page }) => {
    const tab = (name: string) => language(page).getByRole("tab", { name, exact: true });
    const panel = language(page).getByRole("tabpanel");
    await tab("Tokens").click();
    await expect(panel.locator("tbody tr").first()).toContainText("print");
    await tab("Syntax tree").click();
    await expect(panel.getByRole("list", { name: "Syntax tree" })).toContainText("call");
    await tab("Bytecode").click();
    await expect(panel).toContainText("function 0 <main>");
    await expect(panel).toContainText("LOAD_GLOBAL");
    await tab("Bytecode file").click();
    await expect(panel.locator(".hex")).toContainText("47 4c 41 44 4f 53 01");
  });

  test("walks the machine one instruction at a time", async ({ page }) => {
    await language(page).getByRole("tab", { name: "Step by step" }).click();
    const counter = language(page).locator(".stepper__counter");
    await expect(counter).toContainText("Step 1 of");
    await language(page).getByRole("button", { name: "Next step" }).click();
    await expect(counter).toContainText("Step 2 of");
    await language(page).getByRole("button", { name: "Last step" }).click();
    await expect(language(page).locator(".stepper__box", { hasText: "Output so far" })).toContainText("Hello from GLaDOS!");
    await expect(language(page).locator(".listing__line--current")).toHaveCount(1);
  });

  test("moves between the tabs with the arrow keys", async ({ page }) => {
    await language(page).getByRole("tab", { name: "Step by step" }).focus();
    await page.keyboard.press("ArrowRight");
    await expect(language(page).getByRole("tab", { name: "Tokens" })).toBeFocused();
    await expect(language(page).getByRole("tab", { name: "Tokens" })).toHaveAttribute("aria-selected", "true");
  });
});

test.describe("the language reference", () => {
  test("has the grammar and the priorities of the operators", async ({ page }) => {
    const reference = page.locator("#reference-text");
    await expect(reference.getByRole("heading", { name: "Grammar" })).toBeVisible();
    await expect(reference).toContainText('program     = { statement } EOF ;');
    await expect(reference.getByRole("heading", { name: "Operators and their priorities" })).toBeVisible();
    await expect(page.locator("#reference").getByRole("link", { name: "API reference" })).toHaveAttribute("href", "./api/index.html");
  });
});

test.describe("the subject's rules", () => {
  test("come first, right after the introduction", async ({ page }) => {
    const sections = await page.locator("main > section.section").evaluateAll((all) => all.map((section) => section.id));
    expect(sections[0]).toBe("rules");
    expect(sections.indexOf("lisp")).toBeGreaterThan(0);
  });

  test("the header links to the subject first, in a new tab", async ({ page }) => {
    const link = subjectLink(page);
    await expect(link).toHaveAccessibleName("The Epitech subject: PDF in Studio-17/Epitech-Subjects on GitHub");
    await expect(link).toHaveAttribute("href", SUBJECT_URL);
    await expect(link).toHaveAttribute("target", "_blank");
    await expect(link).toHaveAttribute("rel", "noopener noreferrer");
    expect((await link.boundingBox())?.height).toBe(44);
    const links = page.getByRole("list", { name: "Elsewhere" }).getByRole("link");
    await expect(links.nth(1)).toHaveAttribute("href", "https://github.com/arthurepitech/glados");
    await expect(links.nth(2)).toHaveAttribute("href", "https://www.linkedin.com/in/arthur-dossantos-tech/");
  });

  test("never claim an unproven check", async ({ page }) => {
    const check = page.locator("#subject-check .check");
    const state = await check.getAttribute("data-state");
    if (state !== "verified") await expect(check.locator(".check__badge")).not.toHaveText("Verified");
    else await expect(check).toContainText("none of them a parsing library");
  });

  test("show the team without names, and the school year", async ({ page }) => {
    const card = page.getByRole("region", { name: "About the project" });
    await expect(card).toContainText("Team of 4");
    await expect(card).toContainText("2024 and 2025");
  });
});

test.describe("on a phone", () => {
  test.skip(({ isMobile }) => !isMobile, "phones only");

  test("shows only the icon of the Subject button, with its full name kept", async ({ page }) => {
    await page.setViewportSize({ width: 360, height: 780 });
    const box = await subjectLink(page).boundingBox();
    expect(box?.width).toBe(44);
    await expect(subjectLink(page)).toHaveAccessibleName("The Epitech subject: PDF in Studio-17/Epitech-Subjects on GitHub");
  });

  test("never scrolls sideways, the stepper and the reference included", async ({ page }) => {
    await language(page).getByRole("tab", { name: "Bytecode", exact: true }).click();
    for (const width of [320, 360, 393]) {
      await page.setViewportSize({ width, height: 800 });
      expect(await page.evaluate(() => document.documentElement.scrollWidth - window.innerWidth)).toBeLessThanOrEqual(0);
    }
  });
});

// The policy of the production server: no inline script or style, nothing from elsewhere.
const CSP =
  "default-src 'self'; script-src 'self' 'wasm-unsafe-eval'; style-src 'self'; img-src 'self' data:; font-src 'self'; " +
  "connect-src 'self'; object-src 'none'; base-uri 'none'; form-action 'none'; frame-ancestors 'none'";

/** Serves every response with the server's policy, and collects what the browser refuses. */
async function underServerPolicy(page: Page): Promise<string[]> {
  const violations: string[] = [];
  page.on("console", (message) => {
    if (/Content Security Policy|Refused to/.test(message.text())) violations.push(message.text());
  });
  await page.route("**/*", async (route) => {
    const response = await route.fetch();
    await route.fulfill({ response, headers: { ...response.headers(), "content-security-policy": CSP } });
  });
  return violations;
}

test("works under the Content Security Policy of the server", async ({ page }) => {
  const violations = await underServerPolicy(page);
  await page.goto("/");
  await ready(page);
  await expect(outcome(page).locator(".outcome__status")).toHaveText("exit status 0");
  expect(violations).toEqual([]);
});

test.describe("the API reference", () => {
  test("is linked from the page, and lists the modules of glados", async ({ page }) => {
    await page.locator("#reference").getByRole("link", { name: "API reference" }).click();
    await expect(page).toHaveURL(/\/api\/index\.html$/);
    await expect(page.locator('a[href="Glados-Lang-Parser.html"]').first()).toHaveText("Glados.Lang.Parser");
  });

  test("loads nothing from elsewhere and works under the server's policy, from a module to its source", async ({ page, baseURL }) => {
    const violations = await underServerPolicy(page);
    const elsewhere: string[] = [];
    page.on("request", (request) => {
      if (baseURL === undefined || !request.url().startsWith(baseURL)) elsewhere.push(request.url());
    });
    await page.goto("/api/Glados-Lang-Parser.html");
    await expect(page).toHaveTitle(/Glados\.Lang\.Parser/);
    await page.getByRole("link", { name: "Source", exact: true }).first().click();
    await expect(page).toHaveURL(/\/api\/src\/Glados\.Lang\.Parser\.html/);
    await expect(page.locator("body")).toContainText("parseTokens");
    expect(violations).toEqual([]);
    expect(elsewhere).toEqual([]);
  });
});

test.describe("the figures of the tests", () => {
  test("are those of the CI run that built the page, and a local build shows none", async ({ page }) => {
    const count = process.env.CI ? /^\d+$/ : /^…$/;
    const share = process.env.CI ? /^\d+ ?%$/ : /^…$/;
    for (const name of ["unit", "integration"]) await expect(page.locator(`[data-metric="${name}"]`)).toHaveText(count);
    for (const name of ["lines", "branches"]) await expect(page.locator(`[data-metric="${name}"]`)).toHaveText(share);
  });
});

test.describe("third-party software", () => {
  const headerLinks = (page: Page) =>
    page.getByRole("list", { name: "Elsewhere" }).getByRole("link").evaluateAll((links) => links.map((link) => [link.getAttribute("href"), link.getAttribute("aria-label")]));

  test("the footer links to what the page ships, with the licence texts", async ({ page }) => {
    await page.getByRole("contentinfo").getByRole("link", { name: "Third-party software" }).click();
    await expect(page).toHaveURL(/third-party\.html$/);
    await expect(page.getByRole("heading", { level: 1 })).toHaveText("Third-party software");
    for (const name of ["GHC runtime system and libraries", "GMP", "Haddock", "Preact", "Fuse.js", "browser-pack", "@bjorn3/browser_wasi_shim", "@fontsource/jetbrains-mono", "vite"])
      await expect(page.getByRole("main").getByRole("link", { name, exact: true })).toBeVisible();
    await expect(page.locator("#fontsource-jetbrains-mono pre")).toContainText("SIL OPEN FONT LICENSE");
    await expect(page.locator("#fuse-js pre")).toContainText("Apache License");
    await expect(page.locator("#haddock pre")).toContainText("Simon Marlow");
  });

  test("renders the header with the home page's fonts, without a script", async ({ page }) => {
    const header = async (path: string) => {
      await page.goto(path);
      await page.evaluate(() => document.fonts.ready);
      return page.locator(".brand__name").evaluate((name) => {
        const style = getComputedStyle(name);
        const loaded = [...document.fonts].filter((face) => face.status === "loaded").map((face) => face.family.replace(/"/g, ""));
        return { family: style.fontFamily, size: style.fontSize, weight: style.fontWeight, width: name.getBoundingClientRect().width, inter: loaded.includes("Inter Variable") };
      });
    };
    const home = await header("/");
    expect(home.inter).toBe(true);
    expect(await header("/third-party.html")).toEqual(home);
    await expect(page.locator("script")).toHaveCount(0);
  });

  test("keeps the full header, and the back row under it at the left of the content", async ({ page }) => {
    const home = await headerLinks(page);
    await page.goto("/third-party.html");
    expect(await headerLinks(page)).toEqual(home);
    const back = page.getByRole("link", { name: "Back to GLaDOS" });
    await expect(page.locator(".page > *").first()).toHaveClass("back-row");
    const [header, button, content] = await Promise.all([page.locator(".topbar").boundingBox(), back.boundingBox(), page.getByRole("main").boundingBox()]);
    expect(button?.x).toBe(content?.x);
    expect(button?.y).toBeGreaterThan((header?.y ?? 0) + (header?.height ?? 0));
    expect(button?.y).toBeLessThan(content?.y ?? 0);
    expect(button?.height).toBe(44);
  });
});

test.describe("third-party software on small screens", () => {
  for (const width of [360, 320]) {
    test.describe(`${width} px wide`, () => {
      test.use({ viewport: { width, height: 740 } });

      test("shows the header, the back row, and no sideways scrolling", async ({ page }) => {
        await page.goto("/third-party.html");
        for (const name of [/The Epitech subject/, /Source code on GitHub/, /on LinkedIn/]) await expect(page.getByRole("link", { name })).toBeVisible();
        const back = page.getByRole("link", { name: "Back to GLaDOS" });
        await expect(back).toBeVisible();
        expect((await back.boundingBox())?.height).toBe(44);
        expect(await page.evaluate(() => document.documentElement.scrollWidth - window.innerWidth)).toBeLessThanOrEqual(0);
      });
    });
  }
});

test("the header stays opaque over the content scrolling under it", async ({ page }) => {
  for (const path of ["/", "/third-party.html"]) {
    await page.goto(path);
    await page.evaluate(() => window.scrollTo(0, 900));
    const alpha = await page.locator(".topbar").evaluate((header) => {
      const color = getComputedStyle(header).backgroundColor;
      const parts = color.match(/[\d.]+/g) ?? [];
      return parts.length === 4 ? Number(parts[3]) : parts.length === 3 ? 1 : 0;
    });
    expect(alpha).toBe(1);
  }
});
