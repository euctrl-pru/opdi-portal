# Vendored JavaScript

Copied unchanged from npm, so the site loads nothing from other servers.

| Folder | Package | Version | Licence | Copied from |
|---|---|---|---|---|
| `hyparquet/` | [hyparquet](https://github.com/hyparam/hyparquet) | 1.34.3 | MIT | `src/` of the npm package, without `node.js` (Node only) |
| `fzstd/` | [fzstd](https://github.com/101arrowz/fzstd) | 0.1.1 | MIT | `esm/index.mjs`, as `index.js` |

Used by `assets/js/release-live.js` to read the public release catalogue
(`opdi/<release>/catalogue.parquet`, ZSTD-compressed) in the browser.

To update: `npm pack hyparquet@<version> fzstd@<version>`, copy the same
files, and change the versions above.
