# Computer Music Studio Workflow
## Michael Gogins

Use a consistent toolkit on both macOS and Linux. This should be as small as possible. New code should not be written, except as actual pieces, or to expand CsoundAC or cloud-5 for the express purpose of writing new pieces.

 - The toolkit should target C++, Csound, Python, and NW.js; and, for writing words, LaTeX.

 - The studio should include Visual Studio Code, Audacity, ffmpeg, sox, Reaper, MuseScore, and TexLive. Any number of plugins for these tools is permitted.

 - From my own software, the studio should include Csound, csound-ac including the playpen.py utility, cloud-5, csound-ac-wasm, csound-node, csound-vst3-opcodes, and  csound-cxx-opcodes.

 - Each new piece should be started in its own subdirectory of michael.gogins.studio/music. The title of the piece, the name of this subdirectory, the basename of the composition code, and the basename of the output soundfile should be exactly the same. The filepath of the composition file should be embedded in the metadata of the output soundfile. As far as possible, the piece should consist of one source code file (.csd, .html, .py, .cpp).
 
 - Without exception, every piece should have a semantic version, e.g. not Pianissimo.RPP but Pianissimo-1.0.0.RPP. All files required to render the piece should be kept in the same subdiretory, e.g. `.vstpreset` files, and may also need versioned filenames. Only new major versions of a piece, representing a substantial change in its musical content, need to go in their own new subdirectory.

 - When a piece is finished, it should be post-processed using `playpen.py` to produce soundfiles for different media outlets. All prior versions and non-essential working materials for the piece should be deleted or moved to a subdirectory of the `music/attic` subdirectory. Then the subdirectory of the piece should be moved to the `michael.gogins.studio/music/finished directory`.

 - For cloud-5 and NW.js pieces, **keep the canonical HTML in michael.gogins.studio**. Do not maintain a second editable copy under cloud-5. Run the piece with `playpen.py html-localhost` or `playpen.py html-nw`, which symlink the piece (and optional `.state.json`) into `cloud5-web-root` from `playpen.ini` — normally `cloud-5/strudel/website/dist`, which is what the local server and NW.js actually load. Edits belong in the studio file; the dist entry is only a link. Framework examples that live in the cloud-5 repo itself are the exception (they already live beside the runtime assets).

 - Pieces that are not good enough should be moved to their own subdirectory of `michael.gogins.studio/music/attic`.

 - For Bandcamp, the upload should be a high-resolution FLAC soundfile formatted as stereo, 24 bit depth, 96000 Hz. Fill in Bandcamp's metadata fields, as the original metadata may be omitted or overwritten. If the master file is rendered by a cloud-5 piece, produce the FLAC soundfile and cover image using `playpen.py post-processing <filename>`. The license should be Attribution-NonCommercial-ShareAlike 4.0 International.