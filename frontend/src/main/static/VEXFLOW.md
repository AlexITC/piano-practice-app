# Vendored: VexFlow

- **File:** `vexflow.js` (unmodified, minified UMD bundle, global `VexFlow`)
- **Version:** 5.9.0
- **Source:** npm package `vexflow@5.9.0`, file `package/build/cjs/vexflow.js` (https://registry.npmjs.org/vexflow/-/vexflow-5.9.0.tgz; also served by jsDelivr at https://cdn.jsdelivr.net/npm/vexflow@5.9.0/build/cjs/vexflow.js)
- **Size:** 1,374,204 bytes
- **SHA-512 (hex) of `vexflow.js`:**
  `1d503cd06f3c1a82262e48a0b906761c1023d53a715041ec52f38613eb49033b29f32e9cd54f9f5c25cd5b6fee24687e30f6caed71bc1a572517b3428eae1bb9`
- **npm tarball integrity (sha512, base64):**
  `mQo5qayq8rRmRJUDpcAnBNDnzNLfWOtm0a+FOUk3Tmf6iGrIWNorJJhIc3w/of4J3f2QRr0gXivHFioKXbAm/w==`
- **Licence:** MIT (per the npm registry metadata and the VexFlow repository README, https://github.com/vexflow/vexflow). The full licence text ships in the npm package's `LICENSE`.

## Verify or update

Download the tarball into a fresh empty directory, confirm its integrity matches `npm view vexflow@<version> dist.integrity`, extract `package/build/cjs/vexflow.js`, and compare `shasum -a 512` against the value above. Update this file whenever the bundle changes.

Used by `frontend/.../notation/` (see ADR-001). Loaded by a `<script>` tag in `frontend/src/main/static/index.html` before `main.js`. The bundle embeds its fonts; the app never calls `loadFonts`, so no request goes to a CDN at runtime (checked in Chrome).
