# Tutorial Completo: Motor Parallax de 3 Niveles y Sprites Multicolor en BBC BASIC (MSX2)

*Guía paso a paso de `PARALLAX2.BAS` (`SCREEN 5`) y `PARALLAX4.BAS` (`SCREEN 4`) utilizando `AGX.LIB` v1.62 (EXTBIO ID `153`) y `GRX.LIB` v2.6.*

---

## 1. Introducción: ¿Por qué dos versiones (`SCREEN 5` vs `SCREEN 4`)?

En un MSX2 estándar con procesador **Z80 a 3,58 MHz** y VDP **V9938**, mover tres capas de fondo a distintas velocidades (*parallax*) junto con naves multicolor, disparos y colisiones exige elegir bien cómo repartir el trabajo entre la CPU y el VDP.

Ambos programas implementan exactamente el mismo prototipo jugable:
* **3 capas de scroll horizontal *parallax*** (cordillera lejana, montañas medias y cubierta espacial en primer plano) + cielo estrellado.
* **2 naves espaciales 16×16 multicolor** (construidas apilando 2 planos de sprite con paleta por línea `SCT`):
  * Nave del jugador (controlada por cursores o Joystick 1).
  * Nave enemiga (siguiendo una trayectoria en ocho / Lissajous).
* **Hasta 2 disparos láser simultáneos** con detección de colisión AABB, destello blanco de impacto y chispa de explosión.
* **Silencio del clic de teclado** y limpieza del búfer de teclas al salir.

La diferencia fundamental está en **cómo se renderiza el fondo**:

| Característica | `PARALLAX2.BAS` (`SCREEN 5` — Bitmap 4 bpp) | `PARALLAX4.BAS` (`SCREEN 4` — Tiles 8×8) |
| :--- | :--- | :--- |
| **Resolución y colores** | `256×212`, 16 colores libres por píxel | `256×192`, 2 colores por cada línea de 8 píxeles de cada tile |
| **Sprites** | Sprite Mode 2 (16×16 multicolor por línea) | Sprite Mode 2 (16×16 multicolor por línea, idéntico) |
| **Técnica de *parallax*** | Capas 1 y 2: copia *bitmap* `HMMM` desde Página 2.<br>Capa 3: rotación de paleta `PAL_ROTATE` (0 bytes copiados). | Capas 1, 2 y 3: **tiles pre-desplazados** (8 fases de 1 px) en el Banco 2 + volcado rápido a *Name Table* (`&1800`) con `MAP_DRAW`. |
| **Carga de VDP por cuadro** | Hasta `1.792` bytes de `HMMM` en cuadros alternos | `64` a `192` bytes de `OUTI` a `&1800` |
| **Rendimiento en MSX2 (Z80)** | Muy ágil (~30–50 FPS) gracias a `PAL_ROTATE` | **50/60 FPS reales y constantes** |
| **Paso mínimo de scroll** | `2 px` (requisito de alineación 4 bpp de `HMMM`) | **`1 px` exacto** |

---

## 2. Arquitectura Común a Ambos Programas

Antes de entrar en las diferencias entre `SCREEN 5` y `SCREEN 4`, casi todo el esqueleto del juego (inicialización, sprites, trayectoria, entrada, colisiones y salida limpia) es idéntico.

### 2.1. Inicialización del motor `AGX.LIB` (`SYS 153, 1` y `SYS 153, 8`)

```basic
  10 MODE 5 : OFF : G% = 153      : REM (o MODE 4 en PARALLAX4.BAS)
  20 SYS G%, 1, 32, 0 TO ver%, m%, cnt% : SYS G%, 8, 8, 0, 1
```

* **`MODE 5` / `MODE 4`:** cambia el modo de vídeo a través de `GRX.LIB`.
* **`OFF`:** desactiva el cursor gráfico (sprite #31 en `GRX.LIB`).
* **`G% = 153`:** guardar el Device ID de `AGX.LIB` en una variable entera residente (`G%`) es más rápido y corto que escribir `153` en cada línea.
* **`SYS G%, 1, 32, 0 TO ver%, m%, cnt%` (`GAME_INIT`):**
  * `32`: inicializa y limpia los **32 planos** de `SHADOW_SAT` y `SHADOW_SCT` en RAM (y los vuelca ocultos a VRAM), asegurando que no quede ningún sprite residual.
  * `0`: fija `rot_mode = 0` (sin rotación).
* **`SYS G%, 8, 8, 0, 1` (`SPR_CONFIG`):**
  * Reduce el número de sprites volcados en cada VBlank de `32` a solo **`8`** (planos `0..7`), lo que divide por 4 el tiempo de volcado de `SAT` + `SCT` en VBlank.
  * **¿Por qué `rot_mode = 0` aquí?** Porque usamos exactamente 8 planos (`0..7`), que es el límite hardware por línea del V9938. Al no rotar las prioridades, garantizamos que **la capa superior de cada nave (plano `0` y plano `2`) siempre se dibuje por delante de su casco inferior (plano `1` y plano `3`)**. Con `rot_mode = 0`, `AGX.LIB` vuelca tanto `SAT` como `SCT` en cada `GAME_VSYNC`.

### 2.2. Activación de Sprites 16×16 con Ensamblador Z80 Integrado

BBC BASIC (Z80) permite ensamblar código máquina directamente en RAM usando `[ OPT 0 ... ]` y ejecutarlo con `CALL`. Lo usamos para activar el **bit 1 de VDP `R#1`** (sprites de 16×16 píxeles):

```basic
 100 DIM m16% 20
 110 P% = m16%
 120 [ OPT 0 : DI : LD A,(&F3E0) : OR 2 : LD (&F3E0),A : OUT (&99),A : LD A,&81 : OUT (&99),A : EI : RET : ]
 130 CALL m16%
```

* **`&F3E0` (`RG1SAV`):** es la copia en RAM que mantiene la BIOS de VDP `R#1`.
* **`OR 2`:** activa el bit 1 (`SI = 1`, tamaño 16×16).
* **`OUT (&99), A` seguido de `&81` (`80h + 1`):** escribe el nuevo valor en `R#1` bajo `DI..EI` para que ninguna interrupción rompa el par de escrituras al puerto de control del VDP.
* *(En `PARALLAX4.BAS`, este mismo bloque también fija `R#7 = 1` en `&F3E6` para garantizar el borde exterior negro.)*

### 2.3. Cómo se Cargan los Sprites 16×16 Multicolor

En MSX2 (**Sprite Mode 2**), cada sprite de 16×16 ocupa **32 bytes** en la *Sprite Pattern Table* (`SPT`) divididos en cuatro cuadrantes de 8×8 bytes en este orden exacto:
1. Bytes `0..7`: cuadrante **Superior Izquierdo** (TL).
2. Bytes `8..15`: cuadrante **Inferior Izquierdo** (BL).
3. Bytes `16..23`: cuadrante **Superior Derecho** (TR).
4. Bytes `24..31`: cuadrante **Inferior Derecho** (BR).

Y además, cada plano de sprite tiene **16 bytes** en la *Sprite Color Table* (`SCT`): un byte de color (`0..15`) para cada una de las 16 líneas horizontales del sprite.

#### Subida de patrones a VRAM con `VRAM_UPLOAD` (`SYS G%, 22`)

Tenemos 6 patrones 16×16 (`6 × 32 = 192` bytes):
* Patrón `0` (bytes `0..31`): **Capa superior nave jugador** (cabina cian, morro blanco, tobera amarilla).
* Patrón `4` (bytes `32..63`): **Casco nave jugador** (alas azules, fuselaje gris).
* Patrón `8` (bytes `64..95`): **Capa superior enemigo** (núcleo amarillo/blanco/cian).
* Patrón `12` (bytes `96..127`): **Casco enemigo** (fuselaje carmesí/magenta).
* Patrón `16` (bytes `128..159`): **Rayo láser** (cian/blanco/amarillo).
* Patrón `20` (bytes `160..191`): **Chispa de impacto** (naranja/amarillo/blanco).

*(Recuerda: en modo 16×16, los números de patrón en `SPR_SET` van de **4 en 4**: `0, 4, 8, 12, 16, 20`.)*

```basic
 REM En SCREEN 5 (GRX.LIB v2.6 fija SPT en &F800 de Pagina 1):
 FOR i% = 0 TO 191 : READ b% : pat%?i% = b% : NEXT
 SYS G%, 22, pat%, &F800, 0, 192

 REM En SCREEN 4 (leemos la direccion real SPT desde PATBAS en &F926-&F927, tipicamente &3800):
 spt% = ?&F926 + 256 * ?&F927
 FOR i% = 0 TO 191 : READ b% : pat%?i% = b% : NEXT
 SYS G%, 22, pat%, spt%, 0, 192
```

* **`SYS G%, 22, src, vram_lo, vram_hi, len` (`VRAM_UPLOAD`):** copia `len` bytes desde la dirección RAM `src` (en Página 2, donde `DIM` reserva `pat%`) hacia la dirección VRAM de 17 bits `(vram_hi << 16) | vram_lo` usando un bucle `OUTI` rápido.

#### Carga de colores por línea con `SPR_COL_LOAD` (`SYS G%, 6`)

```basic
 FOR i% = 0 TO 95 : READ b% : col%?i% = b% : NEXT
 SYS G%, 6, 0, col%          : REM Plano 0: paleta jugador capa superior
 SYS G%, 6, 1, col% + 16     : REM Plano 1: paleta jugador casco
 SYS G%, 6, 2, col% + 32     : REM Plano 2: paleta enemigo capa superior
 SYS G%, 6, 3, col% + 48     : REM Plano 3: paleta enemigo casco
 SYS G%, 6, 4, col% + 64     : REM Plano 4: laser 0
 SYS G%, 6, 5, col% + 64     : REM Plano 5: laser 1
 SYS G%, 6, 7, col% + 80     : REM Plano 7: chispa de impacto
```

* **`SYS G%, 6, id, ram_addr` (`SPR_COL_LOAD`):** copia 16 bytes desde `ram_addr` a `SHADOW_SCT[id]`. Al apilar el plano `0` sobre el `1` en las mismas coordenadas `(px%, py%)`, obtenemos **6 colores simultáneos** en una sola nave de 16×16 sin ningún parpadeo.

### 2.4. Trayectoria Enemiga Precalculada y Extensión de Signo en `TRIG_LUT`

Para evitar llamar a `TRIG_LUT` y hacer divisiones `DIV 3` en cada fotograma del bucle principal, precalculamos los 128 pasos de la curva en ocho (Lissajous: `X = 192 + cos(a)/3`, `Y = 68 + sin(2a)/3`) en dos tablas de bytes `tx%` y `ty%`:

```basic
 FOR i% = 0 TO 127
   SYS G%, 34, i% * 2 TO s1%, c1% : SYS G%, 34, (i% * 4) AND 255 TO s2%, c2%
   IF c1% > 32767 THEN c1% = c1% - 65536
   IF s2% > 32767 THEN s2% = s2% - 65536
   tx%?i% = 192 + (c1% DIV 3) : ty%?i% = 68 + (s2% DIV 3)
 NEXT
```

* **`SYS G%, 34, angle TO sin%, cos%` (`TRIG_LUT`):** devuelve seno y coseno enteros de 16 bits con signo (`-127..+127`) para un ángulo `0..255` (`256 = 360°`).
* **¡Regla vital de BBC BASIC (Z80)!** La cláusula `SYS ... TO var%` carga palabras de 16 bits **sin extensión de signo** (`0..65535`) dentro de las variables `%` de 32 bits. Por eso, cualquier resultado negativo (como `-127`, que llega como `65409`) **debe convertirse siempre** con:
  ```basic
  IF val% > 32767 THEN val% = val% - 65536
  ```
* Ya dentro del bucle principal, mover al enemigo cuesta solo dos lecturas de byte:
  ```basic
  ex% = tx%?a% : ey% = ty%?a% : a% = (a% + 1) AND 127
  ```

### 2.5. Entrada, Silencio de Teclado, Disparos, Colisiones y VSYNC

```basic
 ?&F3DB = 0 : REM Desactivar sonido de clic de teclado (CLIKSW)
 REPEAT
   SYS G%, 31, 0 TO cur%, trig%
```

* **`?&F3DB = 0` (`CLIKSW`):** `INPUT_READ` lee la matriz `NEWKEY` directamente, pero la BIOS sigue escaneando el teclado en `H.TIMI`. Poner `CLIKSW = 0` silencia el clic y evita su bucle de retardo `DI`. Al salir del juego (`ESC`), siempre restauramos el clic y vaciamos `KEYBUF` (`GETPNT = PUTPNT`) con:
  ```basic
  ?&F3DB = 1 : ?&F3FA = ?&F3F8 : MODE 0 : ON
  ```
* **`SYS G%, 31, 0 TO cur%, trig%` (`INPUT_READ`):** modo `0` = Teclado + Joystick 1.
  * `cur%` (estado mantenido): bits `1`=Arriba, `2`=Abajo, `4`=Izquierda, `8`=Derecha, `128`=ESC.
  * `trig%` (flanco de subida, solo `1` en el cuadro exacto en que se pulsa): bit `16` = Fuego A (`SPACE`, `Z` o Botón A).
* **Optimización de `SPR_SET` (`SYS G%, 3`):**
  * Si `(cur% AND 15) = 0` (el jugador no pulsa dirección), saltamos directamente con `GOTO` y no llamamos a `SPR_SET` para la nave del jugador.
  * Los 2 láseres (`l0%`, `l1%`) están desenrollados (sin bucle `FOR`) para ahorrar tiempo en Z80.
* **Colisión AABB (`SYS G%, 13`) y destello de impacto (`SYS G%, 5`):**
  ```basic
  SYS G%, 13, x0%, y0% + 6, 14, 4, ex%, ey%, 16, 16 TO h%
  IF h% THEN l0% = 0 : SYS G%, 4, 4 : fl% = 8 : SYS G%, 5, 2, 15 : SYS G%, 5, 3, 15
  ```
  * `SYS G%, 13` (`COL_AABB`): comprueba la caja del láser `(x0%, y0%+6, 14×4)` contra la del enemigo `(ex%, ey%, 16×16)`.
  * Si `h% = 1`: apaga el láser (`l0% = 0`), oculta su sprite (`SYS G%, 4, 4` = `SPR_HIDE`), inicia un contador de destello (`fl% = 8`) y pinta ambos planos del enemigo de blanco puro (`SYS G%, 5, 2, 15` = `SPR_COL_SOLID`).
  * Mientras `fl% > 1`, muestra el sprite `7` (chispa, patrón `20`) en `(ex% - 6, ey%)`; al llegar a `fl% = 1`, restaura las paletas originales del enemigo con `SPR_COL_LOAD` (`SYS G%, 6`) y oculta la chispa (`SYS G%, 4, 7`).
* **Sincronización (`SYS G%, 2, 1, 1` — `GAME_VSYNC`):** espera 1 VBlank (`HALT` sobre `JIFFY`) y vuelca automáticamente `SHADOW_SAT` y `SHADOW_SCT` a VRAM (`auto_flush = 1`). Justo después de despertar en VBlank es el momento perfecto para actualizar las capas de *parallax* sin *tearing*.

---

## 3. Análisis Detallado de `PARALLAX2.BAS` (`SCREEN 5` — Bitmap)

En `SCREEN 5` (`256×212`, 4 bpp, 128 bytes por línea), copiar 3 capas grandes cada fotograma con `HMMM` saturaría el V9938 en un MSX2 a 3,58 MHz. `PARALLAX2.BAS` resuelve este límite con una arquitectura híbrida muy eficiente:

### 3.1. Paleta Personalizada para el Nivel 3 (`PAL_LOAD`, `PAL_SET`, `PAL_FADE`)

```basic
  30 SYS G%, 24, 2, 0, 0, 0
  50 SYS G%, 23, 2, 5, 7, 7, 0 : SYS G%, 23, 3, 3, 4, 5, 0
  60 SYS G%, 23, 4, 2, 2, 4, 0 : SYS G%, 23, 5, 1, 1, 2, 0
  70 SYS G%, 23, 10, 1, 2, 6, 0 : SYS G%, 23, 12, 2, 4, 7, 0
  80 SYS G%, 25, 7, 0, 16, 0
```

* **`SYS G%, 24, 2, 0, 0, 0` (`PAL_LOAD`):** carga la paleta estándar MSX2 en `PAL_BASE` (`mode = 2`) sin aplicarla aún (`apply = 0`).
* **`SYS G%, 23, col, r, g, b, 0` (`PAL_SET`):** reserva los colores **`2, 3, 4, 5`** para un degradado metálico/cian que rotará en el primer plano (Nivel 3), y reasigna dos tonos de azul a los colores **`10` y `12`** para las alas del jugador y la cordillera lejana (así no se ven afectados al rotar `2..5`).
* **`SYS G%, 25, 7, 0, 16, 0` (`PAL_FADE`):** vuelca de golpe los 16 colores de `PAL_BASE` al VDP a brillo normal (`target_lvl = 7`, `speed = 0`).

### 3.2. Pre-renderizado de las 3 Capas con `VDP_BLIT` (`SYS G%, 32`)

`VDP_BLIT` (`E = 32`) acepta coordenadas físicas sobre los 128 KB de VRAM (`Y = 0..1023`, donde `Página 0 = 0..255`, `Página 1 = 256..511`, `Página 2 = 512..767`):
* `op = 0`: `HMMM` (copia rápida opaca).
* `op = 2`: `HMMV` (relleno rápido alineado a 2 px; auto-empaqueta el color `0..15`).
* `op = 3`: `LMMV` (relleno exacto de 1 px; usado para las estrellas con `RND16` `SYS G%, 35`).

Las tres capas se preparan así:
1. **Nivel 1 (Lejano, Página 2 `Y = 512..523`, 12 px de alto):** cordillera periódica de 256 px generada con `TRIG_LUT` (colores `10` y `12`).
2. **Nivel 2 (Medio, Página 2 `Y = 524..537`, 14 px de alto):** montañas magenta (`13`) con cresta gris (`14`) y luces cian (`7`).
3. **Nivel 3 (Primer plano, directamente en Página 0 `Y = 180..211`, 32 px de alto):** se dibuja una sola vez con columnas verticales repetidas cada 16 px usando los colores `2, 3, 4, 5` en secuencia.

### 3.3. Bucle de Scroll Escalonado (Líneas `850..870`)

```basic
 840   SYS G%, 2, 1, 1
 850   IF (f% AND 1) = 0 THEN SYS G%, 26, 2, 4, 1, 1
 860   IF (f% AND 3) = 1 THEN o2% = (o2% + 2) AND 255 : w% = 256 - o2% : SYS G%, 32, o2%, 524, 0, 166, w%, 14, 0 : IF o2% THEN SYS G%, 32, 0, 524, w%, 166, o2%, 14, 0
 870   IF (f% AND 7) = 3 THEN o1% = (o1% + 2) AND 255 : w% = 256 - o1% : SYS G%, 32, o1%, 512, 0, 152, w%, 12, 0 : IF o1% THEN SYS G%, 32, 0, 512, w%, 152, o1%, 12, 0
```

* **Nivel 3 (`f% AND 1 = 0`, cuadros pares):** ejecuta `SYS G%, 26, 2, 4, 1, 1` (`PAL_ROTATE`: rota los 4 colores desde el `2` hacia la izquierda y los vuelca al VDP). Cuesta **0 bytes de `HMMM`** y ~0,1 ms.
* **Nivel 2 (`f% AND 3 = 1`, cuadros 1, 5, 9...):** avanza `o2%` en `+2 px` y copia la franja de `14 px` en dos bloques `HMMM` circulares (`[o2%..255] → [0..w%-1]` y `[0..o2%-1] → [w%..255]`). Total: `1.792` bytes.
* **Nivel 1 (`f% AND 7 = 3`, cuadros 3, 11, 19...):** avanza `o1%` en `+2 px` y copia la franja de `12 px`. Total: `1.536` bytes.
* **Clave del escalonamiento:** como `f% AND 1 = 0`, `f% AND 3 = 1` y `f% AND 7 = 3` son mutuamente excluyentes, **nunca coinciden dos capas en el mismo fotograma**.

---

## 4. Análisis Detallado de `PARALLAX4.BAS` (`SCREEN 4` — Tiles Pre-desplazados)

En `SCREEN 4` (`MODE 4`), la pantalla se divide en **3 bancos verticales** de 8 filas de tiles cada uno (`32×24` tiles = `256×192` px):
* **Banco 0** (filas `0..7`): patrones en `&0000`, colores en `&2000`.
* **Banco 1** (filas `8..15`): patrones en `&0800`, colores en `&2800`.
* **Banco 2** (filas `16..23`): patrones en `&1000`, colores en `&3000`.
* **Name Table** (768 bytes, `32×24`): `&1800..&1AFF`.

Esto nos da **256 tiles exclusivos para el tercio inferior (Banco 2)** sin afectar al cielo estrellado de los Bancos 0 y 1.

### 4.1. Cielo Estrellado en Bancos 0 y 1 (Líneas `260..350`)

Definimos 5 tiles (`0` = negro vacío, `1..4` = estrellas de 1 píxel en blanco, gris, cian y amarillo), subimos sus 40 bytes de patrón a `&0000` y `&0800`, sus 40 bytes de color a `&2000` y `&2800`, generamos 42 estrellas aleatorias con `RND16` (`SYS G%, 35`) en `buf%` (512 bytes) y volcamos toda la mitad superior de la *Name Table* de golpe a `&1800` con `VRAM_UPLOAD` (`SYS G%, 22`).

### 4.2. La Técnica de Tiles Pre-desplazados (`PROCgen`, Líneas `680..1040`)

Para lograr un scroll horizontal de **1 píxel exacto** en modo *tile* sin mover píxeles en tiempo real, precalculamos al arrancar las **8 fases de desplazamiento** (`p = 0..7` píxeles hacia la izquierda) de cada capa:

```basic
 370 SYS G%, 9, 0, 36, 64, 0
 380 PROCgen(0, 4, 2) : PROCgen(64, 4, 3) : PROCgen(160, 2, 3)
```

* **`SYS G%, 9, 0, 36, 64, 0` (`MAP_CONFIG`):** configura un mapa de `36×64` tiles (`2.304` bytes) dentro del **buffer interno de 8 KB** de `AGX.LIB` (`map_addr = 0`).
  * ¿Por qué **36 columnas** de ancho si la pantalla solo tiene 32? Porque `o% DIV 8` puede valer `0, 1, 2` o `3` (para un periodo de 32 px = 4 tiles). Al tener `32 + 4 = 36` columnas pre-repetidas en cada fila del mapa, `MAP_DRAW` puede empezar en la columna `0, 1, 2` o `3` y leer 32 bytes seguidos sin preocuparse de hacer *wrap* horizontal.
* **Qué hace `PROCgen(bt%, nc%, nr%)`** (donde `bt%` = primer ID de tile, `nc%` = ancho del periodo en tiles `2` o `4`, `nr%` = alto de la capa en filas `2` o `3`):
  1. **Lee el gráfico base (`raw%`) y los colores por línea (`lc%`)** desde `DATA`. Como cada línea horizontal usa a lo sumo 2 colores (`FG`/`BG`), los atributos de color no cambian al desplazar horizontalmente los bits (cero *color clash*).
  2. **Genera las 8 fases (`p% = 0..7`):**
     * Empaqueta el estado actual de `raw%` en tiles de 8 bytes dentro de `buf%`.
     * Rota cada fila de `raw%` **1 bit a la izquierda** con acarreo circular (*carry* del bit 7 del primer byte al bit 0 del último byte) para preparar la fase siguiente.
  3. **Sube todos los tiles al Banco 2** con `VRAM_UPLOAD`:
     * Patrones a `&1000 + bt% * 8`.
     * Colores a `&3000 + bt% * 8`.
  4. **Rellena las filas del mapa en `INTERNAL_MAP_BUF`** con `SYS G%, 18, 4, t%, t%+1, u%, v%` (`MAP_WRITE`, escribiendo 4 tiles por llamada × 9 repeticiones = 36 columnas exactas por fila).

Distribución final de los **208 tiles** en el Banco 2 y las **64 filas** en `INTERNAL_MAP_BUF`:

| Capa | Periodo | Alto | Tiles en Banco 2 | Filas en `INTERNAL_MAP_BUF` |
| :--- | :---: | :---: | :---: | :---: |
| **Nivel 1 (Lejano)** | `32 px` (`4` tiles) | `2` filas (`16 px`) | `0..63` (`64` tiles) | Filas `0..15` (`8 fases × 2 filas`) |
| **Nivel 2 (Medio)** | `32 px` (`4` tiles) | `3` filas (`24 px`) | `64..159` (`96` tiles) | Filas `16..39` (`8 fases × 3 filas`) |
| **Nivel 3 (Primer plano)** | `16 px` (`2` tiles) | `3` filas (`24 px`) | `160..207` (`48` tiles) | Filas `40..63` (`8 fases × 3 filas`) |

### 4.3. El Bucle de Scroll de 1 Píxel con `MAP_DRAW` (Líneas `610..630`)

```basic
 600   SYS G%, 2, 1, 1
 610   o3% = (o3% + 2) AND 15 : SYS G%, 10, o3% DIV 8, 40 + (o3% AND 7) * 3, 0, 21, 32, 3
 620   IF (f% AND 1) = 0 THEN o2% = (o2% + 1) AND 31 : SYS G%, 10, o2% DIV 8, 16 + (o2% AND 7) * 3, 0, 18, 32, 3
 630   IF (f% AND 3) = 1 THEN o1% = (o1% + 1) AND 31 : SYS G%, 10, o1% DIV 8, (o1% AND 7) * 2, 0, 16, 32, 2
```

Cada desplazamiento se reduce a **una sola llamada `SYS G%, 10` (`MAP_DRAW`)**:
* **`o% DIV 8` (`cam_tx`):** selecciona el desplazamiento grueso en tiles (`0..3` o `0..1`).
* **`base_row + (o% AND 7) * nr%` (`cam_ty`):** selecciona el bloque de filas correspondiente a la fase fina de píxel (`0..7`).
* **`0, dst_ty, 32, nr%`:** vuelca exactamente `32 × nr%` bytes (`64` o `96` bytes) con `OUTI` directamente sobre `&1800`, logrando **50/60 FPS sólidos incluso en un MSX2 con Z80 a 3,58 MHz**.

---

## 5. Resumen de Todas las Llamadas `SYS 153` Utilizadas

| Llamada `SYS` | Nombre | Función dentro de las demos |
| :--- | :--- | :--- |
| `SYS G%, 1, 32, 0` | `GAME_INIT` | Inicializa `AGX.LIB`, limpia los 32 sprites en RAM/VRAM y fija `rot_mode = 0`. |
| `SYS G%, 2, 1, 1` | `GAME_VSYNC` | Espera 1 VBlank (`JIFFY`) y vuelca `SHADOW_SAT` + `SHADOW_SCT` a VRAM. |
| `SYS G%, 3, id, x, y, pat` | `SPR_SET` | Actualiza posición y patrón de un sprite lógico en `SHADOW_SAT`. |
| `SYS G%, 4, id` | `SPR_HIDE` | Oculta un sprite lógico (láser fuera de pantalla o chispa terminada). |
| `SYS G%, 5, id, 15` | `SPR_COL_SOLID` | Pinta un sprite entero de blanco (`15`) para el destello de impacto. |
| `SYS G%, 6, id, addr` | `SPR_COL_LOAD` | Carga 16 bytes de color por línea en `SHADOW_SCT[id]` (sprites multicolor). |
| `SYS G%, 8, 8, 0, 1` | `SPR_CONFIG` | Limita el volcado a los 8 planos activos (`0..7`) en orden fijo (`rot_mode = 0`). |
| `SYS G%, 9, 0, 36, 64, 0` | `MAP_CONFIG` | *(SC4)* Configura el mapa de `36×64` tiles en el buffer interno de 8 KB (`0`). |
| `SYS G%, 10, cx, cy, dx, dy, w, h` | `MAP_DRAW` | *(SC4)* Vuelca una capa entera de *parallax* a la *Name Table* (`&1800`). |
| `SYS G%, 13, x1,y1,w1,h1, x2,y2,w2,h2` | `COL_AABB` | Detecta colisión rectangular entre cada láser y la nave enemiga. |
| `SYS G%, 18, 4, t0, t1, t2, t3` | `MAP_WRITE` | *(SC4)* Escribe 4 tiles consecutivos en `INTERNAL_MAP_BUF` durante `PROCgen`. |
| `SYS G%, 22, src, vlo, vhi, len` | `VRAM_UPLOAD` | Sube patrones 16×16 a `SPT` y (en SC4) patrones/colores/Name Table a VRAM. |
| `SYS G%, 23, col, r, g, b, 0` | `PAL_SET` | *(SC5)* Define los colores `2..5` (ciclo primer plano) y `10, 12` (azules). |
| `SYS G%, 24, 2, 0, 0, app` | `PAL_LOAD` | Carga la paleta MSX2 estándar (`mode = 2`). |
| `SYS G%, 25, 7, 0, 16, 0` | `PAL_FADE` | *(SC5)* Aplica de golpe los 16 colores de `PAL_BASE` al VDP (`lvl = 7`). |
| `SYS G%, 26, 2, 4, 1, 1` | `PAL_ROTATE` | *(SC5)* Desplaza el Nivel 3 rotando los colores `2..5` sin copiar VRAM. |
| `SYS G%, 31, 0 TO cur%, trig%` | `INPUT_READ` | Lee teclado + Joystick 1 devolviendo estado mantenido y flanco de disparo. |
| `SYS G%, 32, sx, sy, dx, dy, w, h, op` | `VDP_BLIT` | *(SC5)* Dibuja estrellas (`LMMV`), borra/pinta capas (`HMMV`) y hace scroll (`HMMM`). |
| `SYS G%, 34, ang TO s%, c%` | `TRIG_LUT` | Genera las montañas sinusoidales y la trayectoria en ocho del enemigo. |
| `SYS G%, 35, 0 TO r%` | `RND16` | Genera las posiciones pseudoaleatorias de las estrellas del cielo. |

---

## 6. Reglas de Oro y Trucos de BBC BASIC (Z80) Aplicados

1. **Límite de 255 bytes por línea:** evita sentencias `IF ... THEN ... ELSE` gigantes en una sola línea; si se supera el búfer de 255 bytes, BBC BASIC trunca el final silenciosamente.
2. **Nunca ejecutar `ENDPROC` dentro de `FOR ... NEXT`:** en BBC BASIC (Z80), `FOR` apila un marco en la pila de control; salir con `ENDPROC` sin cerrar el `FOR` produce el error `Not in a PROC`.
3. **Extensión de signo en `SYS ... TO`:** siempre que una función de `AGX.LIB` devuelva enteros con signo (`TRIG_LUT`), aplica `IF v% > 32767 THEN v% = v% - 65536`.
4. **Silencio del teclado (`CLIKSW`):** usa siempre `?&F3DB = 0` al iniciar el juego y `?&F3DB = 1 : ?&F3FA = ?&F3F8` al salir para eliminar el clic y vaciar `KEYBUF`.
5. **Ajuste rápido de velocidades:** en `PARALLAX4.BAS`, cambia el divisor `(f% AND ...)` o el incremento (`+ 1`, `+ 2`) en las líneas `610` (Capa 3), `620` (Capa 2) y `630` (Capa 1), manteniendo `AND 15` para Capa 3 y `AND 31` para Capas 1 y 2.