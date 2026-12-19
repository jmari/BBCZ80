# BBCZ80-MSX2 (MSX2 / MSX-DOS 2 Edition)

> **Altered / Derived Software Notice:**
>
> This project is an unofficial **MSX2 / MSX-DOS 2** port and extension derived from **BBC BASIC (Z80) v5.00** by **Richard T. Russell** (<http://www.rtrussell.co.uk/>).
>
> In accordance with the original license, this repository is plainly marked as a modified version and must not be misrepresented as the original CP/M or Acorn distribution.
>
> *Note that the name 'BBC BASIC' is used by permission of the British Broadcasting Corporation and is not transferrable to a derived or forked work.*

## Overview

The original **BBCZ80 v5.00** is an implementation of the BBC BASIC programming language for the Z80 CPU, largely compatible with Acorn's ARM BASIC V and extended with features from *BBC BASIC for Windows* and *BBC BASIC for SDL 2.0*—including the `EXIT` statement, the address-of operator (`^`), and unsigned 8-bit byte variables and arrays (`&` suffix).

This **MSX2 / MSX-DOS 2 Edition** adapts the Z80 interpreter core to run natively on **MSX2 / MSX2+ / Turbo R** computers under **MSX-DOS 2 / Nextor**, taking advantage of the MSX2 Memory Mapper, `EXTBIO` resident driver hooks, the V9938 VDP, the AY-3-8910 PSG, the Konami SCC sound chip, the 8255 PPI hardware interface, and built-in TCP/IP & UDP networking via UNAPI 1.0 (InterNestor Lite 2.0, GR8NET, MSXPi, etc.).

## Repository Layout

* **`/bin`** — Ready-to-run MSX-DOS 2 binaries, resident hardware drivers (`GRX.LIB`, `AGX.LIB`, `SOUND.LIB`, `TTX.LIB`, `PPI.LIB`), and loadable BASIC libraries (`*.BBC`).

* **`/tools`** — Offline HTML5/JavaScript desktop studios (VDU graphics, music/SFX, tiles/maps/sprites, graphic adventures, and Teletext Mode 7) that export directly to MSX2 BASIC and binary formats.

* **`/tests`** — Sample programs and test suites, including **`/tests/TTXBROWS.BBC`** (an online Teletext / Viewdata browser over TCP/IP UNAPI).

* **Source files** — Z80 assembly sources for the MSX-DOS 2 interpreter adaptation (including `net.asm` for UNAPI networking; see `WHATSNEW.TXT` for upstream v5.00 language additions).

## Resident Extensions (`/bin`) & How to Load Them

Hardware graphics, arcade scrolling, Teletext Mode 7, interrupt-driven sound, and low-level PPI hardware access are implemented as modular **MSX-DOS 2 resident drivers** loaded via `LD` before starting the interpreter. They communicate with BASIC through standard `VDU` streams, `SOUND`/`ENVELOPE` statements, and `EXTBIO` (`SYS`) calls.

### Loading Drivers in MSX-DOS 2

From the MSX-DOS 2 command prompt, load only the drivers your program needs before launching the interpreter:

```
LD GRX.LIB
LD AGX.LIB
LD SOUND.LIB
LD TTX.LIB
LD PPI.LIB
BBCBASIC


```

### 1. `GRX.LIB` (v2.6) — MSX2 V9938 Graphics & VDU Driver

Provides full BBC-style graphics on the MSX2 V9938 VDP using a **1280 × 1060** logical coordinate space (origin at bottom-left):

* **Video Modes (`MODE` / `VDU 22`):** `MODE 5` (256×212, 16 colors), `MODE 6` (512×212, 4 colors), `MODE 7` (512×212, 16 colors), and `MODE 8` (256×212, 256 colors `GGGRRRBB`).

* **Palette Management (`VDU 19` / `VDU 20`):** 16-color V9938 RGB palette (`0..7` per channel) via `VDU 19, logical, 255, r, g, b`.

* **Drawing Primitives (`PLOT` / `VDU 25`):** Points (`69`), solid/dotted lines (`5`, `13`, `21`, `53`) with 64-bit custom dot patterns (`VDU 23, 6`), hollow/filled rectangles (`221`/`101`), triangles (`213`/`85`), filled parallelograms (`117`), circles (`149`/`157`), ellipses (`197`/`205`), arcs/segments/sectors (`165`/`173`/`181`), flood fills (`133`/`141`), horizontal span fills (`77`/`93`/`109`/`127`), and VRAM block copy/move (`191`/`189`).

* **Viewports & Text:** Graphics clipping windows (`VDU 24`), split-screen text windows (`VDU 28`), transparent graphic text (`VDU 5`), `CLG` (`VDU 16`), and logical operations (`GCOL 0..4`: `IMP`, `AND`, `OR`, `XOR`, `NOT`).

* **Hardware Sprites & Tiles (`VDU 23, 27..31`):** MSX2 Mode 2 sprites (8×8 / 16×16 with per-line color tables) and 1bpp/4bpp tile uploads (`HMMC`).

### 2. `AGX.LIB` (v1.62) — Arcade & Game Engine Extension (`SYS 153`)

High-speed Z80 game engine routines accessible via `SYS 153, func%, ...`:

* **Zero-RAM VRAM Streaming (`E=20`):** Loads 4bpp linear tile atlases (`.ATL`) directly from disk into VRAM Page 1 (`&8000`).

* **Tilemap & Collision Engine (`E=9, 10, 17..19`):** Built-in 8 KB internal map buffer (up to `128 × 64` tiles) with binary `.MAP` loading and configurable `solid_thr` collision threshold.

* **Unified 2D Scrolling (`E=37, 38`):** Smooth scrolling across VRAM Pages 2 and 3 (auto-detecting MSX2 / MSX2+ capabilities).

* **Shadow SAT/SCT Sprites (`E=1, 3, 6, 7`):** Flicker-free hardware sprite rotation with synchronized per-line color tables (`SCT`).

* **Timing & Input (`E=2, 31`):** VSync frame pacing (`GAME_VSYNC`) and unified keyboard/joystick polling (`INPUT_READ`).

### 3. `SOUND.LIB` (v2) — AY-3-8910 + Konami SCC Audio Driver

50 Hz interrupt-driven background audio engine with a **128-note FIFO queue per channel**:

* **8 Simultaneous Channels:** AY-3-8910 tone channels (`SOUND 1..3`), AY noise generator (`SOUND 0`, sharing FIFO slot 2 with channel 3), and Konami SCC (`SOUND 4..8`, 5 channels with 4 × 32-byte signed wavetable banks at `&9800..&987F` writable via `EXTBIO D=151, E=1`).

* **Envelopes (`ENVELOPE 1..64`):** Full 14-parameter BBC BASIC envelopes with ADSR amplitude shaping (`0..126 >> 3`) and 3-section pitch modulation.

* **Global Tempo:** Configurable via `SOUND 15, divisor, 0, 0`.

### 4. `TTX.LIB` (v1.05) — BBC Mode 7 Teletext & Viewdata Driver (`SYS 154`)

Faithful **Mullard SAA5050** Teletext Level 1 and Viewdata/Prestel emulation rendered on MSX2 **SCREEN 7** (40×25 canonical 1,000-byte framebuffer, `Device ID 154`):

* **Two Display Modes:**

  * **`MODE &87`** (Progressive 512×212): 5×8 glyphs doubled to 10×8 + 2 px spacing, with zero-CPU hardware flashing via VDP Page 0/1 flipping (`R#2`).

  * **`MODE &88`** (Interlaced 512×424i): hardware-accurate **SAA5050 diagonal character rounding** across even/odd fields in both normal and double-height modes.

* **Full Serial State Machine:** Supports all SET-AT (`&89` Steady, `&8C` Normal Height, `&98` Conceal, `&99`/`&9A` Contiguous/Separated Graphics, `&9C`/`&9D` Black/New Background, `&9E` Hold Graphics) and SET-AFTER (`&80..&87` Alpha colors, `&88` Flash, `&8D` Double Height, `&90..&97` Mosaic Graphics, `&9F` Release Graphics) attributes, plus Blast-Through Alphanumerics.

* **Dual Character Sets:** Built-in **UK BBC Micro** font and **Spanish/Catalan ETS 300 706 (Option 5)** patch (`á, é, í, ó, ú, ñ, ü, ç, ¡, ¿, è, à`).

* **Viewdata / Prestel & Telnet Ready:** Optional Viewdata `ESC` (`1Bh` + `40h..5Fh`) decoder, Telnet `IAC` filter (`SYS 154, 16`), Reveal (`SYS 154, 12`), Flash tick (`SYS 154, 13`), and direct `.TTX`/`.M7` disk load/save (`SYS 154, 14` / `15`).

* **Online Teletext Browser:** See **`/tests/TTXBROWS.BBC`** for a working BBC BASIC internet Teletext/Viewdata client combining `TTX.LIB` with the built-in UNAPI TCP/IP support.

### 5. `PPI.LIB` — MSX 8255 PPI Hardware Interface Driver

Resident `EXTBIO` driver providing fast, safe low-level access from BBC BASIC to the MSX **Intel 8255A Programmable Peripheral Interface (PPI)** (ports `A8h–ABh`):

* **Direct Keyboard Matrix Scanning:** Reads raw keyboard matrix rows directly from PPI Port B/C without BIOS key-repeat delay—ideal for real-time action games and simultaneous multi-key detection.

* **Hardware Control Lines (Port C):** Controls the **CAPS Lock LED**, the **1-bit key-click / beeper** output, and cassette motor/I/O lines cleanly without disturbing primary slot selection.

* **Slot State Inspection:** Safely queries the current primary slot configuration (Port A) from BASIC via `SYS`.

### 6. `INSTALL` Libraries in MSX2 Memory Mapper (Page 2)

The `INSTALL "LIB.BBC"` statement loads tokenized BASIC libraries into dedicated **16 KB MSX2 Memory Mapper segments** mapped into Page 2 (`&8000–&BFFF`), leaving main program RAM free for your application.

## Built-in TCP/IP & UDP Networking (UNAPI 1.0 / InterNestor Lite)

Networking support (`net.asm`) is compiled **directly into the BBC BASIC core in Page 0** (`0100h–3FFFh`), so no external BASIC library is required—just have any **TCP/IP UNAPI 1.0** stack resident in MSX-DOS 2 (such as **InterNestor Lite 2.0 (INL)**, **GR8NET**, or **MSXPi**).

* **Transparent File-Handle API:** `OPENUP("TCP:host:port")` and `OPENUP("UDP:host:port")` return a standard BBC BASIC file channel that works with `BPUT#`, `BGET#`, `EOF#`, `EXT#` (non-blocking poll of received bytes), and `CLOSE#`. Any other path passes untouched to MSX-DOS 2 disk I/O.

* **Hybrid Resolution:** Literal IPv4 addresses (e.g. `192.168.1.222` or `8.8.8.8`) are parsed natively without DNS overhead; domain names are resolved automatically via `TCPIP_DNS_Q`/`S`.

* **Safe & Non-Hanging:** Supports up to 2 simultaneous sockets by default, atomic binary UDP datagrams (flushed on `BGET#`, `EXT#`, `CLOSE#`, or 64-byte buffer full), hardware `ESC` key abort, and a \~2-second UDP receive timeout.

### Simple TCP Example (HTTP GET)

```
10 ch% = OPENUP("TCP:httpbin.org:80")
20 IF ch% = 0 THEN PRINT "TCP open error" : END
30 PROC_send(ch%, "GET /get HTTP/1.1")
40 PROC_send(ch%, "Host: httpbin.org")
50 PROC_send(ch%, "Connection: close")
60 PROC_send(ch%, "")
70 WHILE NOT EOF#ch% : PRINT CHR$(BGET#ch%); : ENDWHILE
80 CLOSE#ch% : END
90 DEF PROC_send(c%, s$)
100 LOCAL i%
110 IF s$ <> "" THEN FOR i% = 1 TO LEN(s$) : BPUT#c%, ASC(MID$(s$, i%, 1)) : NEXT
120 BPUT#c%, 13 : BPUT#c%, 10
130 ENDPROC


```

### Simple UDP Example (Binary DNS Query to `8.8.8.8:53`)

```
10 ch% = OPENUP("UDP:8.8.8.8:53")
20 IF ch% = 0 THEN PRINT "UDP open error" : END
30 RESTORE 100
40 FOR i% = 1 TO 25 : READ b% : BPUT#ch%, b% : NEXT
50 FOR i% = 1 TO 4 : PRINT BGET#ch%; " "; : NEXT : PRINT
60 CLOSE#ch% : END
100 DATA 65,66, 1,0, 0,1, 0,0, 0,0, 0,0
110 DATA 3,109,115,120, 3,111,114,103, 0, 0,1, 0,1


```

*(Prints `65 66 129 128` — matching transaction ID `AB` + standard recursive DNS response flags `8180h`.)*

## Differences from BBC BASIC (Z80) v5.00 for CP/M

While the core BASIC V language, expression evaluator, and Z80 inline assembler remain compatible with Richard T. Russell's v5.00 specification, the MSX2 / MSX-DOS 2 port introduces the following architectural differences:

| Area | CP/M v5.00 Edition | MSX2 / MSX-DOS 2 Edition | 
| ----- | ----- | ----- | 
| **Operating System & Disk I/O** | CP/M 2.2 BDOS / FCB file calls. | Native **MSX-DOS 2** file handles, subdirectory paths, and `*EXEC` / `OPENIN` / `OPENOUT` / `EXT#` / `PTR#`. | 
| **Networking** | None. | Built-in **TCP/IP & UDP UNAPI 1.0** (INL 2.0, GR8NET, MSXPi) via `OPENUP("TCP:...")` / `OPENUP("UDP:...")`. | 
| **Graphics, Teletext, Sound & Hardware I/O** | Generic text terminal only; no built-in graphics or sound hardware drivers. | Full V9938 graphics (`GRX.LIB`), arcade tilemap/scrolling (`AGX.LIB`), Mode 7 Teletext (`TTX.LIB`), AY + Konami SCC audio (`SOUND.LIB`), and 8255 PPI hardware access (`PPI.LIB`) via `EXTBIO`. | 
| **`INSTALL` Memory Model** | Loaded in flat CP/M TPA memory. | Each `INSTALL` library runs in its own **16 KB MSX2 Memory Mapper segment** in Page 2 (`&8308–&BFFF`, \~15.6 KB usable including code, arrays, and dynamic variables). | 
| **Memory & Stack Precautions** | Standard `HIMEM` protection. | Libraries installed in Page 2 must stay strictly below `&C000` (use standard `DIM` arrays rather than raw memory pokes). Restarting the interpreter cleanly releases previously `INSTALL`ed mapper segments. | 
| **BASIC Syntax Best Practices** | Flexible multi-statement lines. | Keep `LOCAL` declarations on their own line, use a single `ENDPROC` per `DEF PROC`, and avoid early `=` returns inside `FOR`/`WHILE` loops when writing Page 2 libraries. | 

## Development Tools (`/tools`)

The `/tools` directory contains five **100% offline HTML5 Canvas + JavaScript** studios (no server or external dependencies required—just open the `.html` file in any modern browser):

1. **MSX2 VDU Studio** (`vdu-editor-msx2.html` / `msx2-vdu-editor/`)
   Vector and hybrid graphics editor tailored to `GRX.LIB` v2.6. Supports `MODE 5/6/7/8`, exact `1280 × 1060` coordinate mapping, V9938 RGB `0..7` palette editing, all `VDU 25` (`PLOT`) primitives, 64-bit dot patterns (`VDU 23, 6`), image tracing overlays, step-by-step playback, and export to BBC BASIC, pure `VDU`, `DATA`, or compact `.VDU` binary files.

2. **MSX2 Sound Studio** (`sound-studio-msx2.html` / `msx2-sound-studio/`)
   8-channel tracker and instrument designer for `SOUND.LIB` v2 with real-time Web Audio API synthesis. Includes exact AY-3-8910 and Konami SCC pitch mapping, a visual 64-envelope ADSR + pitch modulation editor, a 32-byte SCC wavetable painter, live 128-slot FIFO meters, and export to BBC BASIC (`ENVELOPE`/`SOUND`), compact `DATA`, or standalone SFX procedures.

3. **MSX2 Tile & Sprite Studio** (`tile-sprite-studio-msx2.html` / `msx2-tile-sprite-studio/`)
   Pixel-art suite for `GRX.LIB` v2.6 and `AGX.LIB` v1.62. Features an 8×8 / 16×16 tile editor (4bpp multicolor and 1bpp per-row color), a scrolling tilemap editor up to `128 × 64` (8 KB) with `solid_thr` collision overlay, and an MSX2 Mode 2 sprite editor with per-row `SCT` colors, `CC=1` OR-layer composition, and animation preview. Exports `.ATL`, `.RAW`, `.MAP`, `.SPT`, `.SCT` binaries and ready-to-run BBC BASIC demos.

4. **MSX2 Adventure Studio** (`adventure-studio-msx2.html` / `msx2-adventure-studio/`)
   Visual graphic-adventure builder targeting the modular 4-library Page 2 parser engine (`TRIGRAM`, `WORLD`, `PLIST`, `PARSER`). Includes a drag-and-drop room map, up to 48 objects/NPCs with physical affordances, a visual puzzle/rule builder, split-screen MSX2 playtester, and direct hooks for `GRX.LIB` room scenes (VDU Studio JSON or `.VDU` files) and `SOUND.LIB` music/SFX.

5. **MSX2 Teletext Studio** (`teletext-studio-msx2.html` / `msx2-teletext-studio/`)
   Visual 40×25 Teletext / Viewdata editor with pixel-exact `TTX.LIB` v1.05 emulation (`MODE &87` progressive and `MODE &88` interlaced SAA5050 rounding, UK & ES ETS 300 706 charsets). Includes direct text typing, 80×75 sixel sub-pixel painting, control-code overlay badges, live Flash & Reveal simulation, `.TTX`/`.M7` import, and export to BBC BASIC (`PRINT`/`CHR$`, `SYS 154,14` loader, RLE `DATA`, `POKE`), Viewdata `.VDT`, and 1,000-byte `.TTX`/`.M7` binaries.

## Original Architecture & Credits

The original **BBC BASIC (Z80) v5.00** interpreter was written by **Richard T. Russell**:

In the original upstream design, the files in green constitute the generic 16 KB Z80 interpreter core shared across editions, the blue box builds the generic CP/M edition, and the red box builds the Acorn Z80 Second Processor edition. This MSX2 edition replaces the OS/hardware interface layer with native MSX-DOS 2, Memory Mapper, `EXTBIO`, and UNAPI TCP/IP support.

## License

This software is derived from **BBCZ80** and is distributed under the original zlib-style license:

```
Copyright (c) 2024, Richard T. Russell, http://www.rtrussell.co.uk/

This software is provided 'as-is', without any express or implied
warranty.  In no event will the authors be held liable for any damages
arising from the use of this software.

Permission is granted to anyone to use this software for any purpose,
including commercial applications, and to alter it and redistribute it
freely, subject to the following restrictions:

1. The origin of this software must not be misrepresented; you must not
   claim that you wrote the original software.  If you use this software
   in a product, an acknowledgment in the product documentation would be
   appreciated but is not required.

2. Altered source versions must be plainly marked as such, and must not be
   misrepresented as being the original software.

3. This notice may not be removed or altered from any source distribution.


```

> Note that the name 'BBC BASIC' is used by permission of the British Broadcasting Corporation and is not transferrable to a derived or forked work.