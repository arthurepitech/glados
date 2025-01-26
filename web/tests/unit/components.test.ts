import { describe, expect, it } from "vitest";
import { slug, withContents } from "../../scripts/reference";
import { goldenCases } from "../../src/core/golden";
import { indentEdit, type Edit } from "../../src/ui/editor";
import { TypeBuffer, filterChoices, fold, isPrintable, moveFor, moveIndex, typeAhead } from "../../src/ui/keys";
import { placement } from "../../src/ui/listbox";
import { programChoices } from "../../src/ui/lisp-view";

/** The text after an edit, with the selection marked by [ and ]. */
function after(value: string, edit: Edit): string {
  const text = value.slice(0, edit.from) + edit.text + value.slice(edit.to);
  return `${text.slice(0, edit.start)}[${text.slice(edit.start, edit.end)}]${text.slice(edit.end)}`;
}

describe("the keys of the components", () => {
  it("move tabs sideways and lists up and down, by pages too", () => {
    expect(moveFor("ArrowRight", "horizontal")).toBe("next");
    expect(moveFor("ArrowRight", "vertical")).toBeNull();
    expect(moveFor("ArrowDown", "vertical")).toBe("next");
    expect(moveFor("ArrowUp", "horizontal")).toBeNull();
    expect(moveFor("Home", "horizontal")).toBe("first");
    expect(moveFor("End", "vertical")).toBe("last");
    expect(moveFor("PageDown", "vertical")).toBe("pageNext");
    expect(moveFor("PageUp", "horizontal")).toBeNull();
    expect(moveFor("a", "vertical")).toBeNull();
  });

  it("wrap around in tabs and stop at the ends of a list", () => {
    expect(moveIndex(4, "next", 5, true)).toBe(0);
    expect(moveIndex(0, "previous", 5, true)).toBe(4);
    expect(moveIndex(4, "next", 5, false)).toBe(4);
    expect(moveIndex(0, "previous", 5, false)).toBe(0);
    expect(moveIndex(3, "pageNext", 30, false)).toBe(13);
    expect(moveIndex(25, "pageNext", 30, false)).toBe(29);
    expect(moveIndex(5, "pagePrevious", 30, false)).toBe(0);
    expect(moveIndex(7, "first", 30, false)).toBe(0);
    expect(moveIndex(7, "last", 30, false)).toBe(29);
  });

  it("start from the right end when nothing is active, and give nothing for an empty list", () => {
    expect(moveIndex(-1, "next", 5, false)).toBe(0);
    expect(moveIndex(-1, "previous", 5, false)).toBe(4);
    expect(moveIndex(-1, "pageNext", 5, false)).toBe(0);
    expect(moveIndex(2, "next", 0, false)).toBe(-1);
  });

  it("type ahead, cycling through the labels of one initial, matching a longer word", () => {
    const labels = ["hello.gld", "factorial.gld", "operators.gld", "primes.gld", "quicksort.gld", "printing.gld"];
    expect(typeAhead(labels, "p", 0)).toBe(3);
    expect(typeAhead(labels, "p", 3)).toBe(5);
    expect(typeAhead(labels, "pp", 5)).toBe(3);
    expect(typeAhead(labels, "prin", 3)).toBe(5);
    expect(typeAhead(labels, "Q", -1)).toBe(4);
    expect(typeAhead(labels, "z", 0)).toBe(-1);
    expect(typeAhead([], "a", 0)).toBe(-1);
  });

  it("make one search of letters typed together, and a new one after a pause", () => {
    const typed = new TypeBuffer(600);
    expect(typed.push("p", 0)).toBe("p");
    expect(typed.push("r", 200)).toBe("pr");
    expect(typed.push("q", 1000)).toBe("q");
  });

  it("listen to printable keys only, without shortcuts", () => {
    const key = (k: string, mods: Partial<Record<"ctrlKey" | "metaKey" | "altKey", boolean>> = {}) => ({ key: k, ctrlKey: false, metaKey: false, altKey: false, ...mods });
    expect(isPrintable(key("a"))).toBe(true);
    expect(isPrintable(key(" "))).toBe(false);
    expect(isPrintable(key("Enter"))).toBe(false);
    expect(isPrintable(key("a", { metaKey: true }))).toBe(false);
  });

  it("filter choices by label or group, case and accents aside", () => {
    const choices = [
      { value: "a", label: "Arity", group: "Errors" },
      { value: "b", label: "lambda", group: "More" },
      { value: "c", label: "Élan", group: "More" },
    ];
    expect(fold("Élan")).toBe("elan");
    expect(filterChoices(choices, "ARITY").map((c) => c.value)).toEqual(["a"]);
    expect(filterChoices(choices, "errors").map((c) => c.value)).toEqual(["a"]);
    expect(filterChoices(choices, "elan").map((c) => c.value)).toEqual(["c"]);
    expect(filterChoices(choices, "  ").map((c) => c.value)).toEqual(["a", "b", "c"]);
  });
});

describe("where a list opens", () => {
  const room = { fieldTop: 300, fieldBottom: 344, viewTop: 64, viewBottom: 900, wanted: 500 };

  it("opens below the field when it fits, never taller than 320 pixels", () => {
    expect(placement(room)).toEqual({ above: false, maxHeight: 320 });
    expect(placement({ ...room, wanted: 200 })).toEqual({ above: false, maxHeight: 320 });
  });

  it("opens above when the room below is short and there is more above", () => {
    expect(placement({ ...room, fieldTop: 800, fieldBottom: 844 })).toEqual({ above: true, maxHeight: 320 });
    expect(placement({ ...room, fieldTop: 300, fieldBottom: 344, viewBottom: 500 })).toEqual({ above: true, maxHeight: 220 });
  });

  it("stays below with a short list that fits there, and inside the screen when it is small", () => {
    expect(placement({ ...room, fieldTop: 700, fieldBottom: 744, wanted: 120 })).toEqual({ above: false, maxHeight: 140 });
    expect(placement({ fieldTop: 100, fieldBottom: 144, viewTop: 64, viewBottom: 260, wanted: 400 })).toEqual({ above: false, maxHeight: 100 });
  });
});

describe("Tab and Shift+Tab in the editors", () => {
  it("indent a caret to the next stop", () => {
    expect(after("x", indentEdit("x", 0, 0, 4, false))).toBe("    []x");
    expect(after("ab", indentEdit("ab", 2, 2, 4, false))).toBe("ab  []");
    expect(after("(f\n", indentEdit("(f\n", 3, 3, 2, false))).toBe("(f\n  []");
  });

  it("indent every line of a selection, blank lines left as they are", () => {
    const value = "a = 1\n\nb = 2\n";
    expect(after(value, indentEdit(value, 0, value.length, 4, false))).toBe("[    a = 1\n\n    b = 2\n]");
    expect(after(value, indentEdit(value, 2, 9, 4, false))).toBe("    a [= 1\n\n    b ]= 2\n");
  });

  it("outdent to the previous stop, the caret kept on its line", () => {
    expect(after("      x", indentEdit("      x", 7, 7, 4, true))).toBe("    x[]");
    expect(after("    x", indentEdit("    x", 2, 2, 4, true))).toBe("[]x");
    expect(after("x", indentEdit("x", 1, 1, 4, true))).toBe("x[]");
    const value = "    a\n    b\nc";
    expect(after(value, indentEdit(value, 0, value.length, 4, true))).toBe("[a\nb\nc]");
  });
});

describe("the programs of part 1, as choices", () => {
  it("come in their groups, under their short names", () => {
    const choices = programChoices(goldenCases());
    expect(choices).toHaveLength(goldenCases().length);
    expect(choices[0]).toEqual({ value: "subject-foo", label: "foo", group: "The subject's examples" });
    expect([...new Set(choices.map((c) => c.group))]).toEqual(["The subject's examples", "Errors", "More of Chez Scheme", "Different on purpose"]);
    expect(choices.at(-1)?.value).toBe("difference-set");
    expect(new Set(choices.map((c) => c.label)).size).toBe(choices.length);
  });
});

describe("the sections of the language reference", () => {
  it("give each heading an id and list it in order", () => {
    expect(slug("Operators and their <code>priorities</code>")).toBe("reference-operators-and-their-priorities");
    const { html, contents } = withContents("<h3>Lexical structure</h3><p>x</p><h3>Bytecode &amp; machine</h3>");
    expect(html).toBe('<h3 id="reference-lexical-structure">Lexical structure</h3><p>x</p><h3 id="reference-bytecode-machine">Bytecode &amp; machine</h3>');
    expect(contents).toBe('<li><a href="#reference-lexical-structure">Lexical structure</a></li>\n<li><a href="#reference-bytecode-machine">Bytecode &amp; machine</a></li>');
  });
});
