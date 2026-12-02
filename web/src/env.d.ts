interface ImportMetaEnv {
  /** The commit the site is built from, set by CI, so the page can match it with the check. */
  readonly VITE_COMMIT?: string;
}
