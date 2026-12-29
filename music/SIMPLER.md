# SIMPLER

A single static web site for composing: Csound (official browser WASM), CsoundAC WASM, a text editor, optional cloud-5-style components, and in-page AI. No paid app server. Syncthing syncs piece files across devices. Older repos (cloud-5 as the composing UI, agent-only studio loops, etc.) are deprecated once this is in daily use.

## Goals

- End product of a piece: one **self-contained** `.csd` that includes everything needed to run the piece again (orchestra/instruments, score, samples, prompts, scripts, and other deps), plus a **required** companion MIDI file of all note events.
- Default playback: real-time Csound audio. Also offline render to soundfile (target 48 kHz, 24-bit stereo).
- **MIDI download is required**, not optional. The tight edit (or prompt) / render / play loop is faster when you can hear structure via MIDI (in-page and/or “Open with…” an external app) without waiting on a full Csound render every time.
- Pieces live in versioned directories on the user’s filesystem; work can start on one device (e.g. macOS) and continue on another (e.g. Android) via file sync.
- Same app on macOS, Linux, Windows, and Android browsers.
- UI closer to cloud-7, with editing of prompts **and** `.csd` files, and AI prompts/responses in the page (no separate agent window required).
- **Cursor and the web editor are both first-class.** The same on-disk piece (plain `.csd` / folder under Syncthing) can be edited in Cursor or in the browser; neither owns a private format.

## Architecture decisions

| Choice | Decision |
| --- | --- |
| Hosting | Static site only (GitHub Pages / local static server). Not a PWA for v1. |
| Csound | `@csound/browser` only. |
| CsoundAC | csound-ac-wasm CsoundAC WASM, loaded when needed. |
| AI | User pastes API key into Settings; stored in `localStorage` (password field; not shown later except via settings). Page calls the provider HTTPS API from the browser. |
| Cross-device files | Syncthing (to start). The page does not sync; it reads/writes the local folder Syncthing mirrors. |
| Desktop files | Open/save; File System Access directory bind where the browser supports it. |
| Android files | Open/save / import-export against the local Syncthing folder (no durable folder mount assumed). |
| MIDI | **Required.** Every accept/save of note material writes a companion `.mid` (from numbered score `i` statements). Download always available; in-page MIDI play is desirable. Speeds the edit/prompt/render/play loop vs Csound-only audition. |
| Self-contained `.csd` | Orchestra + score always in the file. Samples and other binaries via **`<CsFileB>`** (base64; what Csound still supports well). Text deps (prompts, small scripts) via `<CsFileB>` of UTF-8 bytes, or a documented pack step that folds side files into the `.csd`. Plain `<CsFile>` exists but Csound marks it **deprecated**—prefer `CsFileB`. Large sample banks make huge files and painful diffs; still doable, not pleasant. |
| Editors | **Web page and Cursor** on the same Syncthing tree. No app-specific project DB. Optional side files during work are OK if a pack/export produces the single runnable `.csd`. |
| Optional features | cloud-5 toolkit capabilities (Strudel, piano roll, shaders, etc.) as **optional** modules toggled in settings—not required to boot. |
| Native wrappers | No Tauri/Electron for v1. |
| cloud-5 | Do **not** rewrite in place. New thin site; port useful pieces. Freeze cloud-5 as reference, then deprecate. |

## Why not only “prompt LLM → download → Open with…”?

That workflow already works for authorship. SIMPLER adds a tight loop (edit / prompt / play in one place), always-current `.csd` context for AI, a reliable WASM listener on phone and desktop, and one UI for `.csd` + **downloadable `.mid`** + prompt log. MIDI is part of that loop: sketch and check pitches/rhythm quickly, then render with Csound when needed. It is ergonomics and a portable surface, not new AI capability.

## Modify vs new site

**Start a new thin static site**; port from cloud-5 and the studio player. Rewriting cloud-5 means fighting the Strudel submodule, marshal-into-`strudel/website/dist`, and `CsoundAudioNode` woven through the piece toolkit. The new app may depend on libraries (Csound browser, CsoundAC wasm, optional Strudel) without owning Strudel’s build.

**Reuse:** studio player Csound wiring and play UX; csound-ac-wasm / CsoundAC dist install patterns; selected cloud-5 helpers (piano roll, piece/score utilities) as optional scripts.

**Leave behind:** `CsoundAudioNode` as the audio engine; requiring Strudel’s website pipeline to serve the app.

## MVP order

1. Shell: one HTML app (studio-player-like) + Settings → `localStorage` (API key and prefs).
2. Editor: `.csd` and prompt text.
3. MIDI: companion `.mid` from numbered score notes on every relevant save; **download required**; in-page play if practical.
4. Audio: `@csound/browser` play (and later soundfile render).
5. AI: prompt → apply response into the editor.
6. Files: open/save (+ directory bind on desktop); Syncthing outside the page.
7. Optional modules on demand: CsoundAC wasm, Strudel, piano roll, shader, etc.

## Non-goals for v1

- PWA / service worker
- Tauri or other native shells
- Paid composition server or hosting an API key for users
- Embedding Syncthing in the page
- Full Cursor-agent / native Python CsoundAC parity in-browser

## Self-contained `.csd` (doability)

**Largely doable** for instruments, score, prompts, and modest samples:

- Instruments and score: normal `<CsInstruments>` / `<CsScore>` (required anyway).
- Binary samples / SF2 / analysis files: `<CsFileB filename="…">` base64 blobs; Csound extracts them at run time. Browser and native Csound both understand this path if the runtime unpacks CSD extras (verify in `@csound/browser` for each file type you care about).
- Prompts and other text: encode as UTF-8 and store with `<CsFileB>`, or keep human-readable copies beside the `.csd` while editing and **pack** into `CsFileB` (or a comment block) on “export self-contained.” `<CsFile>` (literal text body) is deprecated in Csound (“may not work; use CsFileB”).
- MIDI stays a **sibling** `.mid` (not inside the CSD); the runnable audio piece is the `.csd`.

**Hard / ugly:** multi‑MB sample libraries embedded in one file (size, git, phone memory); opcode plugins and external binaries cannot live inside a CSD—those remain environment deps. Goal for SIMPLER: the `.csd` is enough to perform on a stock Csound + this web runtime, not to ship every native plugin.

## Notes on feasibility (no paid server)

**Doable:** static app, dual editing (Cursor + web) on Syncthing files, Csound browser, CsoundAC wasm, user-keyed LLM calls, local settings, required MIDI download, self-contained `.csd` via `CsFileB` for typical deps, optional modules.

**Tricky:** Android filesystem UX vs desktop; Web MIDI on Android; 24-bit soundfile path in WASM; large embedded samples; confirming `CsFileB` unpack in WASM for every asset type; CORS if a provider blocks browser origins (then a tiny free proxy, still with the user’s key).

**Out of scope for a static page alone:** transparent shared filesystem without a sync tool; launching arbitrary external apps with guaranteed paths; zero-cost high-quality AI with no API key; shipping arbitrary native opcode plugins inside the `.csd`.
