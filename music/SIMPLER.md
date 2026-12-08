# SIMPLER

A single static web site for composing: Csound (official browser WASM), CsoundAC WASM, a text editor, optional cloud-5-style components, and in-page AI. No paid app server. Syncthing syncs piece files across devices. Older repos (cloud-5 as the composing UI, agent-only studio loops, etc.) are deprecated once this is in daily use.

## Goals

- End product of a piece: one self-contained `.csd` (may embed samples, scripts, AI prompts, etc.) plus a companion MIDI file of all note events.
- Default playback: real-time Csound audio (and MIDI where practical). Also offline render to soundfile (target 48 kHz, 24-bit stereo).
- Pieces live in versioned directories on the user’s filesystem; work can start on one device (e.g. macOS) and continue on another (e.g. Android) via file sync.
- Play MIDI in-page and/or download for “Open with…” an external app.
- Same app on macOS, Linux, Windows, and Android browsers.
- UI closer to the AI Studio Player, but with editing of prompts **and** `.csd` files, and AI prompts/responses in the page (no separate agent window required).

## Architecture decisions

| Choice | Decision |
| --- | --- |
| Hosting | Static site only (GitHub Pages / local static server). Not a PWA for v1. |
| Csound | `@csound/browser` only. Replace / leave behind `CsoundAudioNode`. |
| CsoundAC | Official / csound-wasm CsoundAC WASM, loaded when needed. |
| AI | User pastes API key into Settings; stored in `localStorage` (password field; not shown later except via settings). Page calls the provider HTTPS API from the browser. |
| Cross-device files | Syncthing (to start). The page does not sync; it reads/writes the local folder Syncthing mirrors. |
| Desktop files | Open/save; File System Access directory bind where the browser supports it. |
| Android files | Open/save / import-export against the local Syncthing folder (no durable folder mount assumed). |
| Optional features | cloud-5 toolkit capabilities (Strudel, piano roll, shaders, etc.) as **optional** modules toggled in settings—not required to boot. |
| Native wrappers | No Tauri/Electron for v1. |
| cloud-5 | Do **not** rewrite in place. New thin site; port useful pieces. Freeze cloud-5 as reference, then deprecate. |

## Why not only “prompt LLM → download → Open with…”?

That workflow already works for authorship. SIMPLER adds a tight loop (edit / prompt / play in one place), always-current `.csd` context for AI, a reliable WASM listener on phone and desktop, and one UI for `.csd` + `.mid` + prompt log. It is ergonomics and a portable surface, not new AI capability.

## Modify vs new site

**Start a new thin static site**; port from cloud-5 and the studio player. Rewriting cloud-5 means fighting the Strudel submodule, marshal-into-`strudel/website/dist`, and `CsoundAudioNode` woven through the piece toolkit. The new app may depend on libraries (Csound browser, CsoundAC wasm, optional Strudel) without owning Strudel’s build.

**Reuse:** studio player Csound wiring and play UX; csound-wasm / CsoundAC dist install patterns; selected cloud-5 helpers (piano roll, piece/score utilities) as optional scripts.

**Leave behind:** `CsoundAudioNode` as the audio engine; requiring Strudel’s website pipeline to serve the app.

## MVP order

1. Shell: one HTML app (studio-player-like) + Settings → `localStorage` (API key and prefs).
2. Editor: `.csd` and prompt text.
3. Audio: `@csound/browser` play (and later soundfile render).
4. AI: prompt → apply response into the editor.
5. Files: open/save (+ directory bind on desktop); Syncthing outside the page.
6. MIDI: companion `.mid` from numbered score notes; in-page play and/or download.
7. Optional modules on demand: CsoundAC wasm, Strudel, piano roll, shader, etc.

## Non-goals for v1

- PWA / service worker
- Tauri or other native shells
- Paid composition server or hosting an API key for users
- Embedding Syncthing in the page
- Full Cursor-agent / native Python CsoundAC parity in-browser

## Notes on feasibility (no paid server)

**Doable:** static app, editor, Csound browser, CsoundAC wasm, user-keyed LLM calls, local settings, MIDI download, Syncthing-backed folders, optional modules.

**Tricky:** Android filesystem UX vs desktop; Web MIDI on Android; 24-bit soundfile path in WASM; large embedded samples in one `.csd`; CORS if a provider blocks browser origins (then a tiny free proxy, still with the user’s key).

**Out of scope for a static page alone:** transparent shared filesystem without a sync tool; launching arbitrary external apps with guaranteed paths; zero-cost high-quality AI with no API key.
