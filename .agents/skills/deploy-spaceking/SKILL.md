---
name: deploy-spaceking
description: >-
  Build and deploy SpaceKing (OCaml js_of_ocaml static PWA) to Firebase Hosting
  (`https://spaceking-6f085.web.app`). Use when the user asks to deploy, publish,
  ship, or release SpaceKing updates to production.
---

# Deploy SpaceKing to Firebase Hosting

SpaceKing deploys as pure static files from `dist/` to the free Firebase Spark plan (no Docker, no backend).

- **Firebase Project ID:** `spaceking-6f085`
- **Live URL:** https://spaceking-6f085.web.app
- **Config files:** `firebase.json` (serves `dist/`, `no-cache` on `index.html`, `sw.js`, `manifest.webmanifest`) and `.firebaserc`

## Steps

1. **Bump the service worker cache version** in `web/sw.js` by incrementing `CACHE_NAME` (e.g. `'spaceking-ocaml-v8'` → `'spaceking-ocaml-v9'`) so installed PWAs and returning browsers fetch the updated build.

2. **Build the release bundle:**
   ```bash
   make build
   ```
   - In sandboxed environments, run with `BypassSandbox: true` because `~/.opam` lives outside the sandbox.
   - Verify the build finishes with exit code `0` and zero warnings/errors. It writes `dist/spaceking.js` and copies `web/*` into `dist/`.

3. **Confirm `dist/` is intact** (contains `index.html`, `styles.css`, `spaceking.js`, `manifest.webmanifest`, `sw.js`, `icons/`, and `assets/`).

4. **Deploy to Firebase Hosting:**
   ```bash
   npx --yes firebase-tools deploy --only hosting --project spaceking-6f085
   ```
   - Run with `BypassSandbox: true` (needs network and Firebase CLI auth).
   - **If authentication fails** (`Failed to authenticate, have you run firebase login?`):
     1. Run `npx --yes firebase-tools login` — in a non-interactive shell it prints a session ID and sign-in URL.
     2. Ask the user to open the URL and paste back the authorization code.
     3. Run `npx --yes firebase-tools login <authorizationCode>`, then re-run the deploy command.

5. **Verify the live release:**
   - Confirm `https://spaceking-6f085.web.app` returns HTTP `200` and `https://spaceking-6f085.web.app/sw.js` contains the new `CACHE_NAME`.
   - Report the live URL and deployed cache version to the user.
