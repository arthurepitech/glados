import { expect, test, type Locator, type Page } from "@playwright/test";

const lisp = (page: Page) => page.locator("#lisp-app");
const language = (page: Page) => page.locator("#language-app");
const program = (page: Page) => lisp(page).getByRole("combobox", { name: "Program" });
const example = (page: Page) => language(page).getByRole("combobox", { name: "Example" });
const programs = (page: Page) => page.locator("#lisp-program-list");
const examples = (page: Page) => page.locator("#language-program-list");
const outcome = (page: Page) => language(page).locator(".language__outcome .outcome");

async function ready(page: Page): Promise<void> {
  await expect(lisp(page).locator(".verdict .badge")).toBeVisible({ timeout: 20_000 });
  await expect(outcome(page)).toHaveAttribute("data-status", /\d+/, { timeout: 20_000 });
}

/** The option the combobox points at with aria-activedescendant. */
async function active(field: Locator): Promise<string> {
  const id = await field.getAttribute("aria-activedescendant");
  return id === null ? "" : ((await field.page().locator(`[id="${id}"]`).textContent()) ?? "");
}

test.describe("the program list of part 1, an editable combobox", () => {
  test.beforeEach(async ({ page }) => {
    await page.goto("/");
    await ready(page);
  });

  test("shows every program in groups on a press, and takes one", async ({ page, isMobile }) => {
    if (isMobile) await program(page).tap();
    else await program(page).click();
    await expect(programs(page)).toBeVisible();
    await expect(program(page)).toHaveAttribute("aria-expanded", "true");
    for (const group of ["The subject's examples", "Errors", "More of Chez Scheme", "Different on purpose"]) await expect(programs(page).getByRole("group", { name: group })).toBeVisible();
    await expect(programs(page).getByRole("option")).toHaveCount(87);
    const factorial = programs(page).getByRole("option", { name: "factorial", exact: true });
    if (isMobile) await factorial.tap();
    else await factorial.click();
    await expect(programs(page)).toBeHidden();
    await expect(program(page)).toHaveValue("factorial");
    await expect(program(page)).toBeFocused();
    await expect(lisp(page).locator("#lisp-source")).toHaveValue(/fact/);
  });

  test("filters by name or group as one types, and says when nothing matches", async ({ page }) => {
    await program(page).fill("arity");
    const shown = programs(page).getByRole("option");
    await expect(shown).toHaveCount(5);
    await expect(programs(page).getByRole("group", { name: "Errors" })).toBeVisible();
    await expect(programs(page).getByRole("group", { name: "The subject's examples" })).toHaveCount(0);
    await expect(lisp(page).locator(".combo > [role=status]")).toHaveText("5 programs");
    await program(page).fill("no such program");
    await expect(lisp(page).locator(".popup__empty")).toHaveText("No program matches “no such program”.");
  });

  test("moves with the arrows, Home and End, and takes the active option with Enter", async ({ page }) => {
    await program(page).focus();
    await page.keyboard.press("ArrowDown");
    await expect(programs(page)).toBeVisible();
    expect(await active(program(page))).toBe("foo");
    await page.keyboard.press("ArrowDown");
    expect(await active(program(page))).toBe("error");
    await page.keyboard.press("End");
    expect(await active(program(page))).toBe("set");
    await page.keyboard.press("Home");
    expect(await active(program(page))).toBe("foo");
    await page.keyboard.press("PageDown");
    expect(await active(program(page))).toBe("builtins1");
    await page.keyboard.press("Enter");
    await expect(programs(page)).toBeHidden();
    await expect(program(page)).toHaveValue("builtins1");
    await expect(program(page)).toBeFocused();
    await expect(lisp(page).locator("#lisp-source")).not.toHaveValue("(define foo 21)\n(* foo 2)\n");
  });

  test("closes on Escape and on a press outside, showing the program in use again", async ({ page }) => {
    await program(page).fill("lambda");
    await expect(programs(page)).toBeVisible();
    await page.keyboard.press("Escape");
    await expect(programs(page)).toBeHidden();
    await expect(program(page)).toHaveValue("foo");
    await program(page).fill("tail");
    await expect(programs(page)).toBeVisible();
    await page.locator("#lisp-title").click();
    await expect(programs(page)).toBeHidden();
    await expect(program(page)).toHaveAttribute("aria-expanded", "false");
    await expect(program(page)).toHaveValue("foo");
  });

  test("lets Tab leave without a change", async ({ page }) => {
    await program(page).focus();
    await page.keyboard.press("ArrowDown");
    await page.keyboard.press("ArrowDown");
    await page.keyboard.press("Tab");
    await expect(programs(page)).toBeHidden();
    await expect(program(page)).toHaveValue("foo");
    await expect(lisp(page).getByRole("button", { name: "Run" })).toBeFocused();
  });
});

test.describe("the example list of part 2, a select-only combobox", () => {
  test.beforeEach(async ({ page }) => {
    await page.goto("/");
    await ready(page);
  });

  test("opens on the example in use, moves, and chooses with Enter", async ({ page }) => {
    await example(page).focus();
    await page.keyboard.press("ArrowDown");
    await expect(examples(page)).toBeVisible();
    expect(await active(example(page))).toBe("hello.gld");
    await page.keyboard.press("ArrowDown");
    await page.keyboard.press("Enter");
    await expect(examples(page)).toBeHidden();
    await expect(example(page)).toHaveText("factorial.gld");
    await expect(example(page)).toBeFocused();
    await expect(outcome(page).locator(".outcome__stdout")).toContainText("3628800");
  });

  test("jumps to an example by its first letters, and ends there with Home and End", async ({ page }) => {
    await example(page).focus();
    await page.keyboard.type("q");
    await expect(examples(page)).toBeVisible();
    expect(await active(example(page))).toBe("quicksort.gld");
    await page.keyboard.press("Home");
    expect(await active(example(page))).toBe("hello.gld");
    await page.keyboard.press("End");
    expect(await active(example(page))).toBe("division.gld");
    await page.keyboard.press("Escape");
    await expect(examples(page)).toBeHidden();
    await expect(example(page)).toHaveText("hello.gld");
  });

  test("chooses the active example with Tab and moves on", async ({ page }) => {
    await example(page).focus();
    await page.keyboard.press("ArrowDown");
    await page.keyboard.press("ArrowDown");
    await page.keyboard.press("Tab");
    await expect(example(page)).toHaveText("factorial.gld");
    await expect(language(page).getByRole("button", { name: "Run" })).toBeFocused();
  });

  test("opens and chooses with the mouse or a finger, and closes on a press outside", async ({ page, isMobile }) => {
    const press = (target: Locator) => (isMobile ? target.tap() : target.click());
    await press(example(page));
    await expect(examples(page)).toBeVisible();
    await press(examples(page).getByRole("option", { name: "primes.gld" }));
    await expect(example(page)).toHaveText("primes.gld");
    await expect(example(page)).toBeFocused();
    await press(example(page));
    await expect(examples(page)).toBeVisible();
    await press(page.locator("#language-title"));
    await expect(examples(page)).toBeHidden();
    await expect(example(page)).toHaveText("primes.gld");
  });

  test("opens above the field when there is no room below, inside the screen", async ({ page }) => {
    await example(page).scrollIntoViewIfNeeded();
    const viewport = page.viewportSize();
    if (viewport === null) throw new Error("no viewport");
    // The field near the bottom of the screen: the list cannot open below it.
    await example(page).evaluate((field) => {
      const box = field.getBoundingClientRect();
      window.scrollBy({ top: box.bottom - (window.innerHeight - 24), behavior: "instant" });
    });
    await example(page).click();
    await expect(page.locator(".popup--above")).toBeVisible();
    const popup = await examples(page).locator("..").boundingBox();
    expect(popup?.y ?? -1).toBeGreaterThanOrEqual(0);
    expect((popup?.y ?? 0) + (popup?.height ?? 0)).toBeLessThanOrEqual(viewport.height);
    expect((popup?.x ?? -1) >= 0 && (popup?.x ?? 0) + (popup?.width ?? 0) <= viewport.width).toBe(true);
  });
});

test.describe("the stages of part 2, as tabs", () => {
  test("show what each stage will hold before the first run, and the Run button says it is running", async ({ page }) => {
    let release = () => {};
    const held = new Promise<void>((resolve) => (release = resolve));
    await page.route(/\/assets\/worker-[^/]*\.js$/, async (route) => {
      await held;
      await route.continue();
    });
    await page.goto("/");
    const panel = language(page).getByRole("tabpanel");
    await expect(panel).toContainText("Run the program to follow the virtual machine, one instruction at a time.");
    await language(page).getByRole("tab", { name: "Tokens" }).click();
    await expect(panel).toContainText("Run the program to see the tokens of the lexer.");
    const run = language(page).getByRole("button", { name: "Running…" });
    await expect(run).toHaveAttribute("aria-disabled", "true");
    release();
    await expect(language(page).getByRole("button", { name: "Run", exact: true })).toHaveAttribute("aria-disabled", "false", { timeout: 20_000 });
    await expect(panel.locator("tbody tr").first()).toContainText("print");
  });

  test.describe("once the page has run its example", () => {
    test.beforeEach(async ({ page }) => {
      await page.goto("/");
      await ready(page);
    });

    test("move with the arrow keys, Home and End, wrapping around, one panel shown", async ({ page }) => {
      const tab = (name: string) => language(page).getByRole("tab", { name, exact: true });
      await tab("Step by step").focus();
      await page.keyboard.press("ArrowLeft");
      await expect(tab("Bytecode file")).toBeFocused();
      await expect(tab("Bytecode file")).toHaveAttribute("aria-selected", "true");
      await page.keyboard.press("ArrowRight");
      await expect(tab("Step by step")).toHaveAttribute("aria-selected", "true");
      await page.keyboard.press("End");
      await expect(tab("Bytecode file")).toBeFocused();
      await page.keyboard.press("Home");
      await expect(tab("Step by step")).toBeFocused();
      await expect(language(page).getByRole("tabpanel")).toHaveCount(1);
      await expect(language(page).getByRole("tabpanel")).toHaveAttribute("aria-labelledby", "stages-tab-steps");
      await expect(tab("Tokens")).toHaveAttribute("tabindex", "-1");
    });

    test("say where a program stops, and when it changed since its run", async ({ page }) => {
      await language(page).locator("#language-source").fill("x = (1 +\n");
      await expect(language(page).getByText("The program has changed since this run")).toBeVisible();
      await language(page).getByRole("button", { name: "Run", exact: true }).click();
      await expect(language(page).getByText("The program has changed since this run")).toBeHidden();
      await language(page).getByRole("tab", { name: "Syntax tree" }).click();
      const panel = language(page).getByRole("tabpanel");
      await expect(panel.locator(".notice__title")).toHaveText("Not reached: the parser stopped first");
      await expect(panel.locator(".notice__text")).toContainText("program.gld:1:5: syntax error");
    });
  });
});

test.describe("the code editors", () => {
  test.beforeEach(async ({ page }) => {
    await page.goto("/");
    await ready(page);
  });

  const source = (page: Page) => language(page).locator("#language-source");

  test("indent with Tab and outdent with Shift+Tab, by four columns in part 2", async ({ page }) => {
    await source(page).fill("if True:\n");
    await source(page).press("ControlOrMeta+End");
    await page.keyboard.press("Tab");
    await page.keyboard.type("print(1)");
    await expect(source(page)).toHaveValue("if True:\n    print(1)");
    await page.keyboard.press("Shift+Tab");
    await expect(source(page)).toHaveValue("if True:\nprint(1)");
    await expect(source(page)).toBeFocused();
  });

  test("indent and outdent every line of a selection", async ({ page }) => {
    await source(page).fill("a = 1\nb = 2\n");
    await source(page).press("ControlOrMeta+a");
    await page.keyboard.press("Tab");
    await expect(source(page)).toHaveValue("    a = 1\n    b = 2\n");
    await page.keyboard.press("Shift+Tab");
    await expect(source(page)).toHaveValue("a = 1\nb = 2\n");
  });

  test("indent by two columns in part 1, and run with Ctrl+Enter", async ({ page }) => {
    const lispSource = lisp(page).locator("#lisp-source");
    await lispSource.fill("(define (f x)\n");
    await lispSource.press("ControlOrMeta+End");
    await page.keyboard.press("Tab");
    await page.keyboard.type("(* x 3))\n(f 14)");
    await expect(lispSource).toHaveValue("(define (f x)\n  (* x 3))\n(f 14)");
    await page.keyboard.press("Control+Enter");
    await expect(lisp(page).locator(".compare__side").first().locator(".outcome__stdout")).toHaveText("42\n");
  });

  test("are left with Escape then Tab, as the hint under them says", async ({ page }) => {
    await expect(source(page)).toHaveAttribute("aria-describedby", "language-source-hint");
    await expect(page.locator("#language-source-hint")).toContainText("To leave the editor, press Esc then Tab.");
    await source(page).focus();
    await page.keyboard.press("Escape");
    await page.keyboard.press("Tab");
    await expect(source(page)).not.toBeFocused();
    await expect(language(page).locator("#language-input")).toBeFocused();
  });

  test("grow with their text up to a height, with no resize handle", async ({ page }) => {
    const rows = async () => Number(await source(page).getAttribute("rows"));
    await source(page).fill("print(1)\n".repeat(12));
    expect(await rows()).toBe(13);
    await source(page).fill("print(1)\n".repeat(60));
    expect(await rows()).toBe(26);
    expect(await source(page).evaluate((element) => getComputedStyle(element).resize)).toBe("none");
    await expect(language(page).locator(".code__gutter").first()).toContainText("61");
  });
});

test.describe("the sections of the language reference", () => {
  test.beforeEach(async ({ page }) => {
    await page.goto("/");
    await ready(page);
  });

  test("stay beside the reference on a wide screen, and mark the section being read", async ({ page, isMobile }) => {
    test.skip(isMobile, "wide screens only");
    await page.setViewportSize({ width: 1440, height: 900 });
    const contents = page.getByRole("navigation", { name: "Sections of the language reference" });
    await expect(contents.getByRole("button", { name: "Sections" })).toBeHidden();
    await contents.getByRole("link", { name: "Grammar" }).click();
    await expect(page).toHaveURL(/#reference-grammar$/);
    await expect(contents).toBeInViewport();
    await expect(contents.getByRole("link", { name: "Grammar" })).toHaveAttribute("aria-current", "true");
  });

  test("fold above the reference on a phone, behind a button", async ({ page, isMobile }) => {
    test.skip(!isMobile, "phones only");
    const contents = page.getByRole("navigation", { name: "Sections of the language reference" });
    const toggle = contents.getByRole("button", { name: "Sections" });
    await expect(toggle).toHaveAttribute("aria-expanded", "false");
    await expect(contents.getByRole("link", { name: "Grammar" })).toBeHidden();
    await toggle.tap();
    await expect(toggle).toHaveAttribute("aria-expanded", "true");
    await contents.getByRole("link", { name: "Grammar" }).tap();
    await expect(page).toHaveURL(/#reference-grammar$/);
    await expect(toggle).toHaveAttribute("aria-expanded", "false");
  });
});
