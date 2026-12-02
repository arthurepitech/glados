import AxeBuilder from "@axe-core/playwright";
import { expect, test, type Page } from "@playwright/test";

// The widths the page is checked at, each with the device the visitor would hold.
const SCREENS = [
  { width: 360, height: 740, isMobile: true, hasTouch: true },
  { width: 390, height: 844, isMobile: true, hasTouch: true },
  { width: 768, height: 1024, isMobile: true, hasTouch: true },
  { width: 1024, height: 768, isMobile: false, hasTouch: true },
  { width: 1440, height: 900, isMobile: false, hasTouch: false },
];

async function ready(page: Page): Promise<void> {
  await expect(page.locator("#lisp-app .verdict .badge")).toBeVisible({ timeout: 20_000 });
  await expect(page.locator("#language-app .language__outcome .outcome")).toHaveAttribute("data-status", /\d+/, { timeout: 20_000 });
}

/** What is wider than the screen, or a control smaller than a finger, as text for the report. */
function problems(page: Page): Promise<string[]> {
  return page.evaluate(() => {
    const found: string[] = [];
    if (document.documentElement.scrollWidth > window.innerWidth) found.push(`the page scrolls sideways: ${document.documentElement.scrollWidth}px for ${window.innerWidth}px`);
    // Links inside a sentence follow the text; every other control is a target of 44px at least.
    const controls = document.querySelectorAll<HTMLElement>("button, [role=combobox], [role=tab], .topbar a, .site-footer a, .toc__list a, .hero__actions a, .check__link");
    for (const control of controls) {
      const box = control.getBoundingClientRect();
      if (box.width === 0 || control.closest("[hidden]") !== null) continue;
      if (box.height < 44) found.push(`${control.tagName.toLowerCase()} "${(control.getAttribute("aria-label") ?? control.textContent ?? "").trim().slice(0, 40)}" is ${Math.round(box.height)}px high`);
    }
    return found;
  });
}

for (const screen of SCREENS) {
  test.describe(`at ${screen.width}px`, () => {
    test.use({ viewport: { width: screen.width, height: screen.height }, isMobile: screen.isMobile, hasTouch: screen.hasTouch, reducedMotion: "reduce" });

    test("nothing is wider than the screen, every control can be pressed, and the lists open inside it", async ({ page }, info) => {
      test.skip(info.project.name !== "desktop", "the widths are set here, one project is enough");
      await page.goto("/");
      await ready(page);
      expect(await problems(page)).toEqual([]);
      for (const field of ["#lisp-program", "#language-program"]) {
        await page.locator(field).scrollIntoViewIfNeeded();
        await page.locator(field).click();
        const popup = page.locator(`${field}-list`).locator("..");
        await expect(popup).toBeVisible();
        const box = await popup.boundingBox();
        expect(box).not.toBeNull();
        if (box === null) return;
        expect(box.x).toBeGreaterThanOrEqual(0);
        expect(box.x + box.width).toBeLessThanOrEqual(screen.width);
        expect(box.y).toBeGreaterThanOrEqual(0);
        expect(box.y + box.height).toBeLessThanOrEqual(screen.height);
        await page.keyboard.press("Escape");
        await expect(popup).toBeHidden();
      }
      await page.locator("#stages-tab-file").click();
      expect(await problems(page)).toEqual([]);
    });
  });
}

test.describe("accessibility, checked by axe", () => {
  // No transition caught half way: axe judges the colours the page settles on.
  test.use({ reducedMotion: "reduce" });

  const check = (page: Page, within?: string) => {
    const builder = new AxeBuilder({ page }).withTags(["wcag2a", "wcag2aa", "wcag21a", "wcag21aa", "wcag22aa"]);
    return (within === undefined ? builder : builder.include(within)).analyze();
  };

  test("the page, its lists open and each stage shown", async ({ page }) => {
    test.setTimeout(120_000);
    await page.goto("/");
    await ready(page);
    const violations = (await check(page)).violations;
    await page.locator("#language-program").click();
    violations.push(...(await check(page, "#language-app .play__controls")).violations);
    await page.keyboard.press("Escape");
    await page.locator("#lisp-program").fill("arity");
    violations.push(...(await check(page, "#lisp-app .play__controls")).violations);
    await page.keyboard.press("Escape");
    for (const stage of ["tokens", "tree", "bytecode", "file"]) {
      await page.locator(`#stages-tab-${stage}`).click();
      violations.push(...(await check(page, "#language-app .stages")).violations);
    }
    expect(violations.map((v) => `${v.id}: ${v.nodes.map((n) => n.target.join(" ")).slice(0, 3).join(", ")}`)).toEqual([]);
  });

  test("the third-party page", async ({ page }) => {
    await page.goto("/third-party.html");
    const violations = (await check(page)).violations;
    expect(violations.map((v) => `${v.id}: ${v.nodes.map((n) => n.target.join(" ")).slice(0, 3).join(", ")}`)).toEqual([]);
  });
});
