# Guía de Referencia de GAME.LIB y Ejemplos de Prueba

*Motor de Juegos de Alto Rendimiento para BBC BASIC V3 en MSX1 / MSX2 / MSX2+ (`game.lib` — EXTBIO ID 153, Versión 1.34)*

Este documento recopila la especificación técnica completa, la arquitectura de memoria/VRAM y los programas de prueba en BBC BASIC para el driver **`GAME.LIB`** (`EXTBIO Device ID 153`, versión `1.34` / `0134h`) bajo MSX-DOS 2 / Nextor. El motor está diseñado para convivir de forma nativa con **`GRX.LIB` v2.6** (ID 150) y **`SOUND.LIB`** (ID 151), descargando al Z80 en ensamblador puro las tareas críticas de 50/60 FPS: sincronización VSYNC, rotación de sprites (Shadow SAT/SCT), blitter de tilemaps (`HMMM` / Name Table), colisiones AABB, streaming directo Disco → VRAM, descompresión ZX0, efectos de paleta V9938, *split-screen* por interrupción de línea `R#19` (con marcador abajo o arriba vía `HUD_TOP`) y scroll horizontal fino `R#18`.

| Parámetro | Especificación (`GAME.LIB` v1.34) |
| ----- | ----- |
| **Dispositivo EXTBIO** | Device ID `153` (`game.lib` en segmento de 16 KB en Página 1: `4000h–7FFFh`, cargado con `ld.com`) |
| **Interfaz BBC BASIC** | `SYS 153, func [, arg1..arg8] [TO var1..var8]` |
| **Modos Soportados** | MSX1/MSX2 Tiles (`MODE 2`, `MODE 4`) y MSX2/MSX2+ Bitmap (`MODE 5`, `MODE 6`, `MODE 7`, `MODE 8`) |
| **Memoria Interna** | Buffer integrado de **8 KB** (`INTERNAL_MAP_BUF`) + Shadow SAT (128 B) + Shadow SCT (512 B) sin tocar `HIMEM` |
| **Stub ISR (Split-Screen)** | Residente en Página 3 (`0F560h–0F647h`, 232 / 256 B en `BUF`), fuera de `KBUF` (`0F41Fh–0F55Ch`) |
| **Funciones (`E = 0..30`)** | 31 funciones repartidas en 4 bloques funcionales + ajuste fino `R#18` compatible con *split-screen* (HUD abajo o arriba) |

## Arquitectura General y Convivencia con `GRX.LIB` v2.6

1. **Sin consumo de RAM de BBC BASIC:** El mapa del nivel (hasta 8.192 bytes), las tablas sombra de sprites y los buffers de paleta viven dentro del propio segmento de 16 KB de `GAME.LIB` en Página 1. No necesitas reservar `DIM` ni bajar `HIMEM`.

2. **Puente de disco seguro (`&0080`):** Todas las lecturas de disco MSX-DOS 2 (`DOS_OPEN`, `DOS_READ`, `DOS_SEEK`) usan el área `DMA_BUF` (`0080h`, 128 bytes en Página 0) para el nombre de archivo y el streaming, evitando conflictos con el *mapper* de Página 1.

3. **Protección total de sprites en Página 1 (`GRX.LIB` v2.6):** En `SCREEN 5..8`, `GRX.LIB` reubica las tablas de sprites al final de Página 1 (`SCT = F400h`, `SAT = F600h`, `SPT = F800h` en `SCREEN 5/6`, desde línea 232; y `SPT = 1F000h`, `SCT = 1F800h`, `SAT = 1FA00h` en `SCREEN 7/8`, desde línea 240). `GAME.LIB` nunca altera `R#5`, `R#6` ni `R#11`, y recorta automáticamente `bot_vy` (o `top_sy` si `HUD_TOP = 1`) cuando la ventana del *split-screen* en Página 1 invadiría esas líneas.

| Recurso | SCREEN 5 / 6 (128 KB VRAM) | SCREEN 7 / 8 (128 KB VRAM) |
| ----- | ----- | ----- |
| **Página 0 (`00000h–07FFFh`)** | Escenario / Búfer A (256 líneas completas) | Escenario (256 líneas completas) |
| **Página 1 (`08000h–0FFFFh`)** | Atlas de tiles (`Y = 0..223`), HUD opcional y **Sprites (`Y = 232..255`)** | Atlas de tiles (`Y = 0..223`), HUD opcional y **Sprites (`Y = 240..255`)** |
| **Página 2 (`10000h–17FFFh`)** | Búfer B para doble búfer (`P0 ↔ P2`) o HUD | *(No disponible en SC7/8)* |
| **Página 3 (`18000h–1FFFFh`)** | Pantallas precargadas / HUD alternativo | *(No disponible en SC7/8)* |

## 1. Bloque 1: VSYNC, Shadow SAT/SCT y Rotación de Sprites (`E = 0..8`)

En lugar de escribir sprite a sprite en VRAM, `GAME.LIB` mantiene copias sombra en RAM (`SHADOW_SAT` de 128 bytes y `SHADOW_SCT` de 512 bytes) y las vuelca en bloque durante el VBlank mediante ráfagas `OUTI`. La rotación de prioridades avanza el índice inicial en cada cuadro, evitando que desaparezcan sprites cuando coinciden más de 4 (MSX1) u 8 (MSX2) en la misma línea horizontal.

| `func` | Nombre | Argumentos | Retorno (`TO`) | Descripción |
| ----- | ----- | ----- | ----- | ----- |
| **0** | `FUNC_PRESENCE` | — | — | Estándar EXTBIO (`A = 153`, `BC = 0134h`, nombre `"BBC Game Engine"` en `KFUNC`). |
| **1** | `GAME_INIT` | `[max_spr]`, `[rot_mode]` | `ver%, scrmod%, count%` | Inicializa `SHADOW_SAT`/`SHADOW_SCT`, oculta los sprites, apunta `MAP_ADDR` al buffer interno de 8 KB y detecta `ATRBAS`/`A16`. |
| **2** | `GAME_VSYNC` | `[frames]`, `[auto_flush]` | `delta%, jiffy%` | Espera `N` VBlanks (`HALT` sobre `JIFFY`). Si `auto_flush <> 0`, vuelca la Shadow SAT (+SCT) al instante. |
| **3** | `SPR_SET` | `id, x, y, pat [, col]` | — | Actualiza un sprite lógico (`0..31`) en RAM en píxeles físicos (`X = 0..255`, `Y = 0..211`). Si está fuera de pantalla lo oculta. |
| **4** | `SPR_HIDE` | `id` (`-1` = todos) | — | Oculta un sprite (`0..31`) o limpia los 32 de golpe (`-1`). |
| **5** | `SPR_COL_SOLID` | `id, col` | — | Fija un color sólido (`0..15` + flags opcionales EC/CC/IC en bits 5..7) en `SHADOW_SAT+3` (MSX1) y `SHADOW_SCT` (MSX2). |
| **6** | `SPR_COL_LOAD` | `id, ram_addr` | — | Copia 16 bytes de color por línea desde RAM (P0/P2/P3) a `SHADOW_SCT[id]` para sprites multicolores. |
| **7** | `SPR_FLUSH` | `[rot_step]` | — | Vuelca `SHADOW_SAT` (y `SHADOW_SCT` si `rot_mode = 0` o `2` en MSX2) a VRAM y avanza el índice de rotación. |
| **8** | `SPR_CONFIG` | `[max_spr]`, `[rot_mode]`, `[rot_step]` | — | Cambia en caliente el número de sprites (`0` = igual), el modo de rotación (`-1` = igual; `0` = off, `1` = solo SAT, `2` = SAT+SCT) y el paso (`0` = igual). |

### Notas técnicas del Bloque 1

* **Coordenadas físicas directas:** A diferencia de `VDU 23, 27, 13` de `GRX.LIB`, `SPR_SET` trabaja en píxeles hardware MSX (`Y = 0` arriba, creciendo hacia abajo) para máxima velocidad.

* **Respeto al cursor hardware (Sprite 31):** Si llamas a `SYS 153, 1, 0, 2`, por defecto `SPR_COUNT = 31` en MSX2 para no pisar el plano 31 del cursor. Si vas a usar **scroll vertical `R#23`**, ejecuta `OFF` e inicializa con `SYS 153, 1, 32, 1` (o `2`) para que `GAME.LIB` mantenga oculto también el plano 31 con compensación automática `FL_HIDE_Y = (212 + R#23_juego) AND 255` (usando `P3_TOP_R23` si el HUD está abajo o `P3_BOT_R23` si `HUD_TOP = 1`).

### Test 1: 16 Sprites en la Misma Línea con Rotación de Prioridades

```basic
  10 MODE 5 : OFF : G% = 153
  20 VDU 23, 27, 7, 2, 0,0,0,0,0,0   : REM Sprites 16x16
  30 VDU 23, 27, 10, 0, 0,0,0,0,0,0  : REM Patron 0 (32 bytes via VDU 23,28)
  40 FOR B% = 0 TO 3
  50   VDU 23, 28, 255,129,129,129,129,129,129,255
  60 NEXT B%
  70 SYS G%, 1, 16, 2 TO ver%, m%, cnt%
  80 IF ver% = 0 THEN PRINT "GAME.LIB no cargado!" : END
  90 FOR I% = 0 TO 15
 100   SYS G%, 5, I%, (I% MOD 14) + 2 : REM Color distinto por sprite
 110 NEXT I%
 120 REM Mover 16 sprites en la misma fila Y=100 (sin rotacion desaparecerian 8)
 130 A% = 0
 140 REPEAT
 150   FOR I% = 0 TO 15
 160     X% = (I% * 15 + A%) AND 255
 170     SYS G%, 3, I%, X%, 100, 0
 180   NEXT I%
 190   SYS G%, 2, 1, 1 TO dt%, jf%   : REM VSYNC + Flush rotado atomico
 200   A% = (A% + 1) AND 255
 210 UNTIL INKEY(0) = 27
 220 SYS G%, 4, -1 : SYS G%, 7, 0    : REM Ocultar todos al salir
 230 MODE 0 : ON
```

## 2. Bloque 2: Blitter de Tilemaps y Colisiones AABB (`E = 9..15`)

Permite dibujar ventanas, filas o columnas enteras de un mapa en RAM a velocidad de ensamblador y resolver colisiones caja-caja, caja-mapa y caja-sprites en una sola llamada `SYS`.

| `func` | Nombre | Argumentos | Retorno (`TO`) | Descripción |
| ----- | ----- | ----- | ----- | ----- |
| **9** | `MAP_CONFIG` | `addr, w, h, tile_sz [, atlas_pg, dest_pg, solid_thr]` | — | Configura el mapa (`addr = 0` usa `INTERNAL_MAP_BUF` de 8 KB). `tile_sz`: `0` = 8×8, `1` = 16×16. Por defecto: `atlas_pg = 1`, `dest_pg = 0`, `solid_thr = 128`. |
| **10** | `MAP_DRAW` | `cam_tx, cam_ty, dst_tx, dst_ty [, cols, rows]` | — | Dibuja una región (`cols = 0`/`rows = 0` = pantalla completa). En `SCREEN 2/4` escribe directo a la Name Table (`1800h`) con `OUTI`; en `SCREEN 5..8` encadena comandos hardware `HMMM` desde el atlas en `atlas_pg`. |
| **11** | `MAP_GET_TILE` | `tx, ty` | `tile_id%, solid%` | Lee el tile en `(tx, ty)` con control de límites y devuelve si es sólido (`tile_id >= solid_thr`). |
| **12** | `MAP_SET_TILE` | `tx, ty, id [, draw, dst_tx, dst_ty]` | — | Modifica un tile en RAM y, si `draw <> 0`, lo redibuja al instante en `(dst_tx, dst_ty)`. |
| **13** | `COL_AABB` | `x1, y1, w1, h1, x2, y2, w2, h2` | `hit%` | Colisión caja contra caja en aritmética con signo de 16 bits (`1` = colisión, `0` = libre). |
| **14** | `COL_SPR_MAP` | `px, py, w, h` | `mask%, tile%` | Comprueba las 4 esquinas de la caja (en píxeles del mundo) contra el mapa sólido: `mask%` devuelve bits `0=TL, 1=TR, 2=BL, 3=BR` y `tile%` el primer tile sólido tocado. |
| **15** | `COL_SPR_RANGE` | `x, y, w, h, id0, id1, sw, sh` | `hit_id%` | Comprueba colisión de una caja contra los sprites visibles `id0..id1` de `SHADOW_SAT` (devuelve `0..31`, o `-1` si no choca). |

### Test 2: Tilemap HMMM + Colisión con Paredes y Enemigos

```basic
  10 MODE 5 : OFF : G% = 153
  20 REM Definir 2 tiles en el atlas Page 1 de GRX.LIB: 0=suelo, 128=muro
  30 VDU 23, 31, 5, 0, 4, 0, 1, 0,0,0   : REM Tile 0   = azul oscuro (libre)
  40 VDU 23, 31, 5, 128, 8, 0, 1, 0,0,0 : REM Tile 128 = rojo (solido)
  50 REM Definir patron de sprite 0 (cuadrado 8x8)
  60 VDU 23, 27, 7, 0, 0,0,0,0,0,0
  70 VDU 23, 27, 10, 0, 0,0,0,0,0,0
  80 VDU 23, 28, 255,129,129,129,129,129,129,255
  90 REM Inicializar GAME.LIB y mapa 32x26 en el buffer interno de 8 KB
 100 SYS G%, 1, 8, 2 TO ver%, m%, cnt%
 110 SYS G%, 9, 0, 32, 26, 0, 1, 0, 128
 120 SYS G%, 16, 0
 130 FOR Y% = 0 TO 25
 140   FOR X% = 0 TO 31
 150     IF X%=0 OR X%=31 OR Y%=0 OR Y%=25 THEN SYS G%, 12, X%, Y%, 128, 0
 160     IF X%=15 AND Y%>5 AND Y%<20 THEN SYS G%, 12, X%, Y%, 128, 0
 170   NEXT X%
 180 NEXT Y%
 190 SYS G%, 10, 0, 0, 0, 0, 32, 26     : REM Pintar mapa completo con HMMM
 200 REM Jugador (sprite 0, blanco) y 3 enemigos (sprites 1..3, amarillo)
 210 PX% = 32 : PY% = 32 : SYS G%, 5, 0, 15
 220 FOR E% = 1 TO 3 : SYS G%, 3, E%, 60 + E%*40, 100, 0, 11 : NEXT E%
 230 REPEAT
 240   NX% = PX% : NY% = PY%
 250   IF INKEY(-26)  THEN NX% = PX% - 2 : REM Izquierda
 260   IF INKEY(-122) THEN NX% = PX% + 2 : REM Derecha
 270   IF INKEY(-58)  THEN NY% = PY% - 2 : REM Arriba
 280   IF INKEY(-42)  THEN NY% = PY% + 2 : REM Abajo
 290   SYS G%, 14, NX%, NY%, 8, 8 TO mask%, tid%
 300   IF mask% = 0 THEN PX% = NX% : PY% = NY%
 310   SYS G%, 15, PX%, PY%, 8, 8, 1, 3, 8, 8 TO hit%
 320   IF hit% >= 0 THEN SYS G%, 5, 0, 9 ELSE SYS G%, 5, 0, 15
 330   SYS G%, 3, 0, PX%, PY%, 0
 340   SYS G%, 2, 1, 1
 350 UNTIL INKEY(0) = 27
 360 SYS G%, 4, -1 : SYS G%, 7, 0 : MODE 0 : ON
```

## 3. Bloque 3: Buffer Interno 8 KB, Carga Disco → VRAM y ZX0 (`E = 16..22`)

Elimina la necesidad de gestionar memoria en BBC BASIC para mapas, pantallas `.SC5/.SC7/.SC8` y niveles comprimidos con **ZX0** (descompresor estándar de Einar Saukas integrado).

| `func` | Nombre | Argumentos | Retorno (`TO`) | Descripción |
| ----- | ----- | ----- | ----- | ----- |
| **16** | `MAP_FILL` | `tile_id` | — | Rellena todo el mapa (`map_w * map_h`) con `tile_id` y reinicia el cursor al inicio. |
| **17** | `MAP_SEEK` | `tx, ty` | — | Sitúa el cursor de escritura rápida en la celda `(tx, ty)`. |
| **18** | `MAP_WRITE` | `count, t0 [, t1..t6]` | — | Escribe entre 1 y 7 tiles seguidos desde el cursor y avanza automáticamente (ideal para `DATA`). |
| **19** | `DISK_LOAD_MAP` | `[name_addr]`, `[zx0]`, `[skip_hdr]` | `err%, bytes%` | Carga un `.MAP` (raw o comprimido `.ZX0` si `zx0 = 1`) en `MAP_ADDR`. `name_addr = 0` lee el nombre desde `$&80`. |
| **20** | `DISK_LOAD_VRAM` | `[name_addr], vram_lo, vram_hi [, skip_hdr, max_len]` | `err%, bytes%` | Streaming directo **Disco → VRAM** de 17 bits (128 KB). Con `skip_hdr = 7` carga archivos BSAVE (`.SC5`/`.SC7`/`.SC8`) sin gastar RAM. |
| **21** | `ZX0_DECOMP` | `src_addr [, dst_addr]` | `out_bytes%` | Descompresor ZX0 RAM → RAM (`dst_addr = 0` descomprime en `INTERNAL_MAP_BUF`). |
| **22** | `VRAM_UPLOAD` | `[src_addr], vram_lo, vram_hi, len` | — | Copia rápida RAM → VRAM (17 bits) con `OUTI` (`src_addr = 0` vuelca desde `INTERNAL_MAP_BUF`). |

### Tests 3A, 3B y 3C: Carga desde `DATA`, Streaming `.SC5` y Nivel `.ZX0`

```basic
REM --- Test 3A: Rellenar mapa desde DATA en el buffer interno (sin DIM) ---
  10 MODE 5 : OFF : G% = 153
  20 SYS G%, 1, 8, 0 TO ver%, m%, cnt%
  30 SYS G%, 9, 0, 32, 26, 0, 1, 0, 128   : REM 0 = buffer interno de 8 KB
  40 SYS G%, 16, 0                        : REM Rellenar con tile 0
  50 SYS G%, 17, 10, 5                    : REM Cursor en (10, 5)
  60 READ A%,B%,C%,D%,E%
  70 SYS G%, 18, 5, A%,B%,C%,D%,E%        : REM Escribir 5 tiles de golpe
  80 SYS G%, 10, 0, 0, 0, 0, 32, 26       : REM Dibujar mapa completo
  90 DATA 128, 128, 128, 128, 128

REM --- Test 3B: Streaming directo Disco -> VRAM (.SC5 BSAVE, salta 7 bytes) ---
  10 MODE 5 : OFF : G% = 153
  20 $&80 = "FONDO.SC5"
  30 SYS G%, 20, 0, &0000, 0, 7, 0 TO err%, n%   : REM Page 0 (00000h)
  40 $&80 = "TILES.SC5"
  50 SYS G%, 20, 0, &8000, 0, 7, 0 TO err%, n%   : REM Page 1 (08000h)

REM --- Test 3C: Cargar nivel comprimido .ZX0 directo al buffer interno ---
  10 $&80 = "NIVEL1.ZX0"
  20 SYS G%, 9, 0, 64, 32, 0, 1, 0, 128
  30 SYS G%, 19, 0, 1, 0 TO err%, n%      : REM zx0=1 -> descomprime in-place
  40 IF err% = 0 THEN SYS G%, 10, 0, 0, 0, 0, 32, 26
```

## 4. Bloque 4A: Motor de Paleta V9938 (Fade Selectivo y Rotación) (`E = 23..26`)

Mantiene una paleta maestra `PAL_BASE` (16 colores de 9 bits RGB `0..7`) sobre la que se calculan *fades* hacia negro o blanco y rotaciones cíclicas (agua, lava, neón) sin degradar los colores originales. Permite aplicar el *fade* a un subrango de colores (por ejemplo `0..11` para el escenario) dejando intactos los colores del marcador (`12..15`).

| `func` | Nombre | Argumentos | Retorno (`TO`) | Descripción |
| ----- | ----- | ----- | ----- | ----- |
| **23** | `PAL_SET` | `col, r, g, b [, apply]` | — | Fija el color `col` (`0..15`) en `PAL_BASE` (`r,g,b` `0..7`). Si `apply <> 0`, lo envía al VDP (`9Ah`). |
| **24** | `PAL_LOAD` | `mode, arg2, arg3 [, apply]` | — | Carga 32 bytes a `PAL_BASE`: `mode=0` desde `INTERNAL_MAP_BUF + arg2`; `mode=1` desde VRAM 17 bits (`arg2=lo, arg3=bit16`, ej. `&7680` en `.SC5`); `mode=2` paleta MSX2 estándar; `mode=3` desde RAM (`arg2` en P0/P2/P3). |
| **25** | `PAL_FADE` | `lvl, first, count, speed` | — | Aplica *fade* en `[first..first+count-1]` (`count=0` = 16). `lvl`: `0`=negro, `1..6`=oscurecer, `7`=normal, `8..14`=blanco. `speed=0` inmediato; `1..255` espera `speed` VBlanks por paso (con `EI` activo: música y split siguen vivos). |
| **26** | `PAL_ROTATE` | `first, count, dir [, apply]` | — | Rota cíclicamente `count` colores (`2..16`) desde `first` (`dir=0` derecha, `dir=1` izquierda) en `PAL_BASE` y opcionalmente en el VDP. |

## 5. Bloque 4B: Split-Screen `R#19` (`HUD_TOP` / `HUD_BOT`) y Scroll Horizontal `R#18` (`E = 27..30`)

Divide la pantalla en `SCREEN 5..8` en dos zonas independientes mediante la interrupción de línea `R#19` del V9938/V9958: una **zona de juego** (con scroll vertical `R#23`, scroll horizontal `R#18` y doble búfer de página `R#2`) y un **HUD/marcador fijo**, que puede colocarse **abajo** (por defecto, `flags` bit 4 = `0`) o **arriba** (`HUD_TOP`, `flags` bit 4 = `+16`).

### Cómo funciona internamente (arquitectura `IE1`-gated)

* **Stub residente en Página 3 (`0F560h–0F647h`):** Al activar `SPLIT_ON`, se copia un *stub* autocontenido de 232 bytes en Página 3 (área `BUF`, sin pisar `KBUF` de `ld.com`) que se engancha a `H.KEYI` y `H.TIMI`. Así no requiere cambiar de *mapper* durante las interrupciones.

* **Un único disparo limpio por cuadro (`IE1`-gated):** Al llegar a `split_y - 1`, `H.KEYI` espera al *Horizontal Retrace* (`S#2` bit 5 = `HR`) para cambiar `R#2`, `R#23`, `R#8`, `R#18` y `R#7` sin *tearing*, y desactiva `IE1 = 0` hasta el siguiente VBlank. En `H.TIMI` (VBlank), el *stub* restaura la zona superior, recalcula `R#19 = (split_y - 1 + top_sy) AND 255`, limpia `S#1` y rearma `IE1 = 1`. Nunca lee `S#0` en `H.KEYI` y siempre restaura `R#15 = 0`.

* **Autoprotección:** Si el programa vuelve a `MODE 0..4` sin llamar a `SPLIT_OFF`, el *stub* se autodesactiva y restaura `IE1 = 0` y `R#18`.

| `func` | Nombre | Argumentos | Retorno (`TO`) | Descripción |
| ----- | ----- | ----- | ----- | ----- |
| **27** | `SPLIT_ON` | `split_y, top_pg, top_sy, bot_pg, bot_vy, flags, hud_bg` | `st%` | Activa *split-screen* en línea `split_y` (`8..203`). `flags`: bit 0 (`+1`) oculta sprites (`SPD`) en el HUD, bit 1 (`+2`) aplica `hud_bg` (`R#7`) al HUD y `RG7SAV` al juego, bit 2 (`+4`) desactiva guarda P1, bit 3 (`+8`) aplica `R#18` a ambas zonas, **bit 4 (`+16`, `HUD_TOP`)** coloca el HUD arriba y el juego abajo. `st%`: `0`=OK, `1`=recortado por sprites P1, `2`=modo `< 5`. |
| **28** | `SPLIT_UPDATE` | `top_sy, game_pg, split_y, bot_vy` | `st%` | Actualización atómica por fotograma sin reinstalar hooks (`-1` / `&FFFF` mantiene el valor actual). `game_pg` cambia `top_pg` si `HUD_TOP=0` o `bot_pg` si `HUD_TOP=1`. |
| **29** | `SPLIT_OFF` | `0` *(recomendado pasar `0`)* | — | Desactiva `IE1`, limpia `FH`, restaura `R#15=0`, `R#2`, `R#23=0`, `R#8`, `R#7`, `R#18` y desengancha `H.KEYI`/`H.TIMI`. |
| **30** | `SET_ADJUST` | `dx [, dy]` | — | Ajusta `R#18` (`dx`, `dy` en `-8..+7` o `0..15`, `dy` defecto `0`). Con split activo actualiza solo la zona de juego (`P3_TOP_R18` si `HUD_TOP=0`; `P3_BOT_R18` si `HUD_TOP=1`) manteniendo el HUD quieto. |

### Test 5A: Split-Screen (HUD abajo) + Scroll Vertical `R#23` + Rotación y Fade Selectivo

```basic
  10 MODE 5 : OFF
  20 SYS 153, 1, 32, 1 : REM GAME_INIT (32 sprites ocultos, inmune a R#23)
  30 SYS 153, 24, 2, 0, 0, 1 : REM Paleta MSX2
  40 REM --- Escenario en Page 0 (barras de colores) ---
  50 FOR i% = 0 TO 7
  60   GCOL 0, 4 + (i% AND 3)
  70   RECTANGLE FILL 0, i%*120, 1279, 80
  80 NEXT i%
  90 REM --- HUD en Page 1 (VRAM Y=0..35 -> Y_bbc 880..1059) ---
 100 VDU 23, 31, 8, 1, 0, 0, 0, 0, 0, 0 : CLG
 110 GCOL 0, 12 : RECTANGLE FILL 0, 880, 1279, 179
 120 GCOL 0, 15 : RECTANGLE 20, 895, 1239, 145
 130 VDU 23, 31, 8, 0, 0, 0, 0, 0, 0, 0
 140 REM --- Split en Y=176: Top=P0, Bot=P1 (Y=0), flags=3, borde HUD=12 ---
 150 SYS 153, 27, 176, 0, 0, 1, 0, 3, 12 TO st%
 160 FOR sy% = 0 TO 255
 170   SYS 153, 28, sy%, -1, -1, -1 TO st%
 180   SYS 153, 2, 1, 1 : REM VSYNC + auto_flush
 190   IF (sy% AND 3) = 0 THEN SYS 153, 26, 4, 4, 0, 1
 200 NEXT sy%
 210 REM --- Fade escenario (col 0..11) sin apagar el HUD (col 12..15) ---
 220 SYS 153, 25, 0, 0, 12, 3
 230 SYS 153, 25, 7, 0, 12, 3
 240 SYS 153, 29, 0 : REM SPLIT_OFF
 250 MODE 0 : ON
```

### Test 5B: Scroll Horizontal `R#18` a 60 FPS (HUD fijo abajo) + Doble Búfer `P0 ↔ P2`

Combina en **Página 1** el atlas de tiles (`Y = 0..7`), el HUD (`Y = 160..195`) y las tablas de sprites (`Y = 232..255`), mientras el escenario alterna sin parpadeo entre **Página 0 y Página 2** pintando solo 3 filas por fotograma en la página oculta:

```basic
  10 MODE 5 : OFF
  20 SYS 153, 1, 32, 1 : REM GAME_INIT (32 sprites ocultos)
  30 SYS 153, 24, 2, 0, 0, 1 : REM Paleta MSX2
  40 REM --- Page 1: tiles 8x8 en Y=0..7 y HUD en Y=160..195 ---
  50 VDU 23, 31, 8, 1, 0, 0, 0, 0, 0, 0 : CLG
  60 GCOL 0, 4  : RECTANGLE FILL 0, 1020, 39, 39    : REM Tile 0: cielo azul
  70 GCOL 0, 15 : PLOT 69, 15, 1040                 : REM Tile 0: estrella
  80 GCOL 0, 12 : RECTANGLE FILL 40, 1020, 39, 39   : REM Tile 1: bloque verde
  90 GCOL 0, 3  : RECTANGLE 40, 1020, 39, 39        : REM Tile 1: borde claro
 100 GCOL 0, 6  : RECTANGLE FILL 80, 1020, 39, 39   : REM Tile 2: ladrillo rojo
 110 GCOL 0, 10 : RECTANGLE 80, 1020, 39, 39        : REM Tile 2: mortero
 120 GCOL 0, 14 : RECTANGLE FILL 120, 1020, 39, 39  : REM Tile 3: columna gris
 130 GCOL 0, 12 : RECTANGLE FILL 0, 80, 1279, 175   : REM HUD fondo verde
 140 GCOL 0, 15 : RECTANGLE 20, 95, 1239, 145       : REM HUD marco blanco
 150 VDU 23, 31, 8, 0, 0, 0, 0, 0, 0, 0
 160 REM --- Mapa 64x22 (22 filas x 8 px = 176 px sobre el HUD) ---
 170 SYS 153, 9, 0, 64, 22, 0, 1, 0, 128
 180 SYS 153, 16, 0
 190 FOR x% = 0 TO 63
 200   SYS 153, 12, x%, 20, 1, 0 : SYS 153, 12, x%, 21, 2, 0
 210   IF (x% MOD 7) = 0 THEN FOR y% = 13 TO 19 : SYS 153, 12, x%, y%, 3, 0 : NEXT y%
 220   IF (x% MOD 5) = 2 THEN SYS 153, 12, x%, 16, 2, 0
 230   IF (x% MOD 9) = 4 THEN SYS 153, 12, x%, 8, 1, 0
 240 NEXT x%
 250 REM --- Vista inicial en Page 0 y doble bufer P0 <-> P2 ---
 260 SYS 153, 10, 0, 0, 0, 0, 32, 22
 270 vis% = 0 : bak% = 2
 280 SYS 153, 9, 0, 64, 22, 0, 1, bak%, 128
 290 REM --- Split en Y=176: Top=P0, Bot=P1 desde Y=160, flags=3, borde=12 ---
 300 SYS 153, 27, 176, 0, 0, 1, 160, 3, 12 TO st%
 310 FOR cam% = 0 TO 31
 320   FOR px% = 0 TO 7
 330     IF px% = 0 THEN SYS 153, 28, -1, vis%, -1, -1 TO st%
 340     SYS 153, 30, px% - 3, 0        : REM Ajuste fino R#18 (-3..+4)
 350     SYS 153, 2, 1, 0               : REM VSYNC: aplica R#2 y R#18 juntos
 360     r% = px% * 3 : h% = 3 : IF px% = 7 THEN h% = 1
 370     SYS 153, 10, cam% + 1, r%, 0, r%, 32, h%
 380   NEXT px%
 390   tmp% = vis% : vis% = bak% : bak% = tmp%
 400   SYS 153, 9, 0, 64, 22, 0, 1, bak%, 128
 410 NEXT cam%
 420 SYS 153, 29, 0 : REM SPLIT_OFF (restaura R#18, R#2, R#23, R#8, R#7 y hooks)
 430 MODE 0 : ON
```

### Test 5C: Marcador Fijo Arriba (`HUD_TOP`) + Scroll Horizontal `R#18` Abajo (`P0 ↔ P2`)

Mismo escenario que el Test 5B, pero activando `flags = 19` (`16 = HUD_TOP` + `2 = hud_bg` + `1 = ocultar sprites en HUD`). En modo `HUD_TOP`, coloca `GAME_VSYNC` justo antes de `SPLIT_UPDATE` + `SET_ADJUST` para que ambos registros se escriban durante el VBlank antes de la interrupción `H.KEYI` en la línea 35:

```basic
  10 MODE 5 : OFF
  20 SYS 153, 1, 32, 1 : REM GAME_INIT (32 sprites ocultos)
  30 SYS 153, 24, 2, 0, 0, 1 : REM Paleta MSX2
  40 REM --- Page 1: tiles 8x8 (Y=0..7) y HUD (Y=160..195); sprites en 232..255 ---
  50 VDU 23, 31, 8, 1, 0, 0, 0, 0, 0, 0 : CLG
  60 GCOL 0, 4  : RECTANGLE FILL 0, 1020, 39, 39    : REM Tile 0: cielo azul
  70 GCOL 0, 15 : PLOT 69, 15, 1040                 : REM Tile 0: estrella
  80 GCOL 0, 12 : RECTANGLE FILL 40, 1020, 39, 39   : REM Tile 1: bloque verde
  90 GCOL 0, 3  : RECTANGLE 40, 1020, 39, 39        : REM Tile 1: borde claro
 100 GCOL 0, 6  : RECTANGLE FILL 80, 1020, 39, 39   : REM Tile 2: ladrillo rojo
 110 GCOL 0, 10 : RECTANGLE 80, 1020, 39, 39        : REM Tile 2: mortero
 120 GCOL 0, 14 : RECTANGLE FILL 120, 1020, 39, 39  : REM Tile 3: columna gris
 130 GCOL 0, 12 : RECTANGLE FILL 0, 80, 1279, 175   : REM HUD fondo verde
 140 GCOL 0, 15 : RECTANGLE 20, 95, 1239, 145       : REM HUD marco blanco
 150 VDU 23, 31, 8, 0, 0, 0, 0, 0, 0, 0
 160 REM --- Mapa 64x22 (22 filas x 8 px = 176 px bajo el HUD de 36 px) ---
 170 SYS 153, 9, 0, 64, 22, 0, 1, 0, 128
 180 SYS 153, 16, 0
 190 FOR x% = 0 TO 63
 200   SYS 153, 12, x%, 20, 1, 0 : SYS 153, 12, x%, 21, 2, 0
 210   IF (x% MOD 7) = 0 THEN FOR y% = 13 TO 19 : SYS 153, 12, x%, y%, 3, 0 : NEXT y%
 220   IF (x% MOD 5) = 2 THEN SYS 153, 12, x%, 16, 2, 0
 230   IF (x% MOD 9) = 4 THEN SYS 153, 12, x%, 8, 1, 0
 240 NEXT x%
 250 REM --- Vista inicial en Page 0 y doble bufer P0 <-> P2 ---
 260 SYS 153, 10, 0, 0, 0, 0, 32, 22
 270 vis% = 0 : bak% = 2
 280 SYS 153, 9, 0, 64, 22, 0, 1, bak%, 128
 290 REM --- Split en Y=36: Top=P1 (Y=160), Bot=P0 (Y=0), flags=19 (HUD_TOP), hud_bg=12 ---
 300 SYS 153, 27, 36, 1, 160, 0, 0, 19, 12 TO st%
 310 FOR cam% = 0 TO 31
 320   FOR px% = 0 TO 7
 330     SYS 153, 2, 1, 0               : REM VSYNC (antes de actualizar zona inferior)
 340     IF px% = 0 THEN SYS 153, 28, -1, vis%, -1, -1 TO st%
 350     SYS 153, 30, px% - 3, 0        : REM Ajuste fino R#18 solo en zona inferior
 360     r% = px% * 3 : h% = 3 : IF px% = 7 THEN h% = 1
 370     SYS 153, 10, cam% + 1, r%, 0, r%, 32, h%
 380   NEXT px%
 390   tmp% = vis% : vis% = bak% : bak% = tmp%
 400   SYS 153, 9, 0, 64, 22, 0, 1, bak%, 128
 410 NEXT cam%
 420 SYS 153, 29, 0 : REM SPLIT_OFF
 430 MODE 0 : ON
```

> **Nota sobre sprites en modo `HUD_TOP`:** Al dibujar sprites visibles en la zona inferior, el V9938 aplica `P3_BOT_R23 = (bot_vy - split_y) AND 255` a su coordenada Y física. Pasa `(y_pantalla + bot_vy - split_y) AND 255` en `SPR_SET` (por ejemplo, con `bot_vy = 0` y `split_y = 36`, un sprite en `y_pantalla = 40` usa `y_sat = 4`).

## 6. Resumen Rápido de Todas las Funciones (`SYS 153, E, ...`)

| `E` | Función | Bloque | Resumen |
| ----- | ----- | ----- | ----- |
| `0` | `FUNC_PRESENCE` | 1 | Identificación EXTBIO (`ID=153`, `v1.34`). |
| `1` | `GAME_INIT` | 1 | Inicializa motor, Shadow SAT/SCT y puntero de mapa interno. |
| `2` | `GAME_VSYNC` | 1 | Espera `N` VBlanks + volcado rotado opcional de sprites. |
| `3` | `SPR_SET` | 1 | Posiciona sprite lógico (`id, x, y, pat [, col]`). |
| `4` | `SPR_HIDE` | 1 | Oculta un sprite (`0..31`) o todos (`-1`). |
| `5` | `SPR_COL_SOLID` | 1 | Asigna color sólido (+ flags) en SAT y SCT. |
| `6` | `SPR_COL_LOAD` | 1 | Carga 16 bytes de color por línea a `SHADOW_SCT[id]`. |
| `7` | `SPR_FLUSH` | 1 | Vuelca Shadow SAT (+SCT) a VRAM con rotación. |
| `8` | `SPR_CONFIG` | 1 | Ajusta `max_spr`, `rot_mode` y `rot_step`. |
| `9` | `MAP_CONFIG` | 2 | Configura tilemap (`addr=0` → buffer interno 8 KB). |
| `10` | `MAP_DRAW` | 2 | Pinta región/fila/columna (`HMMM` o Name Table). |
| `11` | `MAP_GET_TILE` | 2 | Lee tile `(tx, ty)` y devuelve si es sólido. |
| `12` | `MAP_SET_TILE` | 2 | Modifica tile en RAM y opcionalmente lo redibuja. |
| `13` | `COL_AABB` | 2 | Colisión caja vs caja (16 bits con signo). |
| `14` | `COL_SPR_MAP` | 2 | Colisión caja (píxeles) contra mapa sólido (4 esquinas). |
| `15` | `COL_SPR_RANGE` | 2 | Colisión caja contra rango de sprites en `SHADOW_SAT`. |
| `16` | `MAP_FILL` | 3 | Rellena todo el mapa con un `tile_id`. |
| `17` | `MAP_SEEK` | 3 | Posiciona el cursor de escritura rápida en `(tx, ty)`. |
| `18` | `MAP_WRITE` | 3 | Escribe 1..7 tiles seguidos desde el cursor. |
| `19` | `DISK_LOAD_MAP` | 3 | Carga `.MAP` (raw o `.ZX0`) desde disco al buffer de mapa. |
| `20` | `DISK_LOAD_VRAM` | 3 | Streaming directo Disco → VRAM (17 bits, soporta BSAVE). |
| `21` | `ZX0_DECOMP` | 3 | Descompresor ZX0 RAM → RAM. |
| `22` | `VRAM_UPLOAD` | 3 | Copia rápida RAM → VRAM (17 bits) con `OUTI`. |
| `23` | `PAL_SET` | 4A | Modifica un color RGB (`0..7`) en `PAL_BASE` (+ VDP). |
| `24` | `PAL_LOAD` | 4A | Carga paleta de 32 bytes (Buffer / VRAM / MSX2 def / RAM). |
| `25` | `PAL_FADE` | 4A | Fade suave o inmediato a negro (`0`) / normal (`7`) / blanco (`14`). |
| `26` | `PAL_ROTATE` | 4A | Rotación cíclica de un subrango de paleta. |
| `27` | `SPLIT_ON` | 4B | Activa *split-screen* `R#19` (HUD abajo o `HUD_TOP` arriba) respetando sprites P1. |
| `28` | `SPLIT_UPDATE` | 4B | Actualización atómica por cuadro (`-1` = mantener; `arg2` = `game_pg`). |
| `29` | `SPLIT_OFF` | 4B | Desactiva *split-screen*, restaura VDP y desengancha hooks. |
| `30` | `SET_ADJUST` | 4B | Ajuste fino `R#18` (`dx, [dy]`) en zona de juego manteniendo el HUD fijo. |

### Buenas Prácticas y Consejos Rápidos

* **Llamadas sin argumentos:** En BBC BASIC, pasa siempre un `0` a funciones sin parámetros (`SYS 153, 29, 0` para `SPLIT_OFF` y `SYS 153, 7, 0` para `SPR_FLUSH`) para evitar problemas con el *parser* de `SYS`.

* **`VDU 23` siempre con 10 bytes:** Al combinar `GAME.LIB` con `GRX.LIB` (por ejemplo `VDU 23, 31, 8, pag_act, pag_vis, 0,0,0,0,0`), completa siempre los 9 bytes de parámetros tras `23` para no dejar la cola VDU colgada.

* **Limpieza al salir:** Llama siempre a `SYS 153, 29, 0` antes de volver a `MODE 0 : ON` para desenganchar los hooks `H.KEYI` y `H.TIMI` limpiamente.