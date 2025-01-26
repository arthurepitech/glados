type Child = Node | string | null | undefined | false;

/** Builds DOM nodes with textContent only: no HTML string ever reaches the page. */
export function h<K extends keyof HTMLElementTagNameMap>(
  tag: K,
  attributes: Record<string, string> = {},
  ...children: Child[]
): HTMLElementTagNameMap[K] {
  const element = document.createElement(tag);
  for (const [name, value] of Object.entries(attributes)) element.setAttribute(name, value);
  for (const child of children) {
    if (child === null || child === undefined || child === false) continue;
    element.append(typeof child === "string" ? document.createTextNode(child) : child);
  }
  return element;
}

/**
 * The Run button of a playground while glados runs: it says so and refuses a second press, but
 * keeps the focus (aria-disabled, not disabled), so that the keyboard does not lose its place.
 */
export function setRunning(button: HTMLButtonElement, running: boolean): void {
  button.textContent = running ? "Running…" : "Run";
  button.setAttribute("aria-disabled", String(running));
}

export const isRunning = (button: HTMLButtonElement): boolean => button.getAttribute("aria-disabled") === "true";
