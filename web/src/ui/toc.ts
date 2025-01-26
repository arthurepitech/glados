/**
 * The table of contents of the language reference: beside it on a wide screen, where it stays
 * in view and marks the section being read; folded above it on a phone, behind a button.
 */
export function bindContents(nav: HTMLElement): void {
  const toggle = nav.querySelector<HTMLButtonElement>(".toc__toggle");
  const links = [...nav.querySelectorAll<HTMLAnchorElement>(".toc__list a")];
  const fold = (open: boolean) => {
    toggle?.setAttribute("aria-expanded", String(open));
    nav.classList.toggle("toc--open", open);
  };
  toggle?.addEventListener("click", () => fold(toggle.getAttribute("aria-expanded") !== "true"));
  for (const link of links) link.addEventListener("click", () => fold(false));
  const sections = links.map((link) => document.getElementById(decodeURIComponent(link.hash.slice(1)))).filter((heading): heading is HTMLElement => heading !== null);
  if (sections.length === 0 || !("IntersectionObserver" in window)) return;
  const visible = new Set<Element>();
  const mark = () => {
    const first = sections.find((s) => visible.has(s));
    if (first === undefined) return;
    for (const link of links) {
      if (link.hash === `#${first.id}`) link.setAttribute("aria-current", "true");
      else link.removeAttribute("aria-current");
    }
  };
  const observer = new IntersectionObserver(
    (entries) => {
      for (const entry of entries) {
        if (entry.isIntersecting) visible.add(entry.target);
        else visible.delete(entry.target);
      }
      mark();
    },
    { rootMargin: "-80px 0px -60% 0px" },
  );
  for (const section of sections) observer.observe(section);
}
