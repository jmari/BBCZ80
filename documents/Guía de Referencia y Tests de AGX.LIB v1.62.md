# Guía Técnica de Referencia y Tests de AGX.LIB (v1.62)

*Advanced Gaming Extension para BBC BASIC (Z80) V5 en MSX1 / MSX2 / MSX2+ / MSX turbo R (`agx.lib` / `agxbios.asm` — EXTBIO Device ID 153, Versión `0162h`)*

---

## Ficha Técnica del Driver

Este manual proporciona la documentación técnica exhaustiva, instrucción por instrucción y parámetro por parámetro, del motor de juegos residente **`AGX.LIB`** (anteriormente `GAME.LIB`) para BBC BASIC bajo **MSX-DOS 2 / Nextor**. El driver está escrito íntegramente en ensamblador Z80 (`z88dk-z80asm`, `ORG 4000h`) y está diseñado para convivir de forma nativa con **`GRX.LIB` v2.6** (ID 150), **`SOUND.LIB`** (ID 151\) y **`PPI.LIB`** (ID 152), descargando en código máquina las operaciones críticas de 50/60 FPS sin consumir RAM del programa BASIC ni tocar `HIMEM`.

| Parámetro | Especificación Técnica (`AGX.LIB` v1.62) |
| :---- | :---- |
| **Identificador EXTBIO** | `DEVICE_ID = 153` (`99h`) · Cadena `DEVICE_NAME`: `"MSX AGX Engine", 0` · `DEVICE_VERSION = 0162h` |
| **Archivo fuente / binario** | `extensions/agxbios.asm` → `agx.lib` (cargado en Página 1 con `LD AGX.LIB` desde MSX-DOS 2\) |
| **Ocupación en Página 1** | **`16.376 / 16.384` bytes** (`4000h–7FF7h`, `8` bytes libres antes de `8000h`, incluido buffer interno de 8 KB) |
| **Ocupación en Página 3** | **`253 / 256` bytes** en `BUF` (`0F560h–0F65Ch`, `3` bytes libres antes de `0F660h`), fuera de `KBUF` (`0F41Fh–0F55Ch`) |
| **Interfaz desde BBC BASIC** | `SYS 153, func [, arg1, arg2, ..., arg8] [TO var1, var2, ..., var8]` (39 funciones: `E = 0..38`) |
| **Modos de pantalla** | Modos tile nativos MSX1/MSX2 (`MODE 2`, `MODE 4`) y modos bitmap V9938/V9958 (`MODE 5`, `MODE 6`, `MODE 7`, `MODE 8`) |
| **Hardware soportado** | MSX1 (Bloques 1–3 y 5 parcial), MSX2 V9938 (completo), MSX2+ / turbo R V9958 (scroll hardware `R#25..27` auto-detectado) |

### Distribución de Bloques Funcionales (`E = 0..38`)

* **Bloque 1 (`E = 0..8`):** Identificación EXTBIO, inicialización del motor, sincronización VBlank (`JIFFY`) y motor de sprites `SHADOW_SAT`/`SHADOW_SCT` con rotación de prioridades e inmunidad a scroll `R#23`.  
* **Bloque 2 (`E = 9..15`):** Blitter de tilemaps (Name Table en `SC2/4` y `HMMM` en `SC5..8`) y motor de colisiones AABB (caja vs caja, caja vs mapa sólido y caja vs rango de sprites).  
* **Bloque 3 (`E = 16..22`):** Gestión del buffer interno de 8 KB (`INTERNAL_MAP_BUF`), carga directa Disco → Mapa (raw o comprimido ZX0), streaming Disco → VRAM de 17 bits, descompresión ZX0 RAM → RAM y subida rápida RAM → VRAM.  
* **Bloque 4 (`E = 23..30`):** Motor de paleta V9938 de 9 bits (edición, carga, fade no destructivo y rotación cíclica), *Split-Screen* por interrupción de línea `R#19` en 2 fases (HUD inferior o `HUD_TOP`) y ajuste fino `R#18`.  
* **Bloque 5 (`E = 31..36`):** Lectura unificada de teclado (`NEWKEY`) \+ joystick (`PSG`) con detección de flanco, blitter VDP directo (`HMMM`/`LMMM+TIMP`/`HMMV`/`LMMV`), estampado rápido de números en HUD, tabla trigonométrica seno/coseno, generador pseudoaleatorio Xorshift16 y guardado de memoria a disco MSX-DOS 2\.  
* **Bloque 5B (`E = 37..38`):** Motor unificado de 3 scrolls en píxeles del mundo (`cam_x`, `cam_y`): scroll vertical circular `R#23`, scroll horizontal MSX2 (`R#18` \+ doble búfer con *pre-blit* troceado `HMMM`) y scroll horizontal hardware MSX2+ V9958 (toro de 2 páginas contiguas `R#25..27` con compensación de máscara `MSK`).

---

## 1\. Arquitectura del Sistema, Mapa de Memoria y Convivencia con `GRX.LIB` v2.6

### 1.1. Protocolo de Llamada EXTBIO y Buffer `SCRAP`

Cuando BBC BASIC ejecuta la sentencia:

```basic
SYS 153, func, arg1, arg2, ..., argN TO ret1, ret2, ..., retM
```

&nbsp;

el núcleo del intérprete (`msx.asm`) evalúa los argumentos como enteros de 16 bits *little-endian* y los almacena secuencialmente en el buffer **`SCRAP`** (32 bytes en Página 0, accesible en todo momento aunque la Página 1 se conmute):

* `arg1` reside en `SCRAP+0..+1`, `arg2` en `SCRAP+2..+3`, ..., hasta `arg8` en `SCRAP+14..+15`. Los argumentos omitidos se rellenan con `0`.  
* `msx.asm` carga `D = 153`, `E = func` y `HL = SCRAP`, e invoca `EXTBIO` (`0FFCAh`).  
* El trampolín instalado por `ld.com` en `KBUF` (`0F41Fh`) mapea el segmento de `AGX.LIB` en Página 1 (`4000h–7FFFh`) y salta a `4000h` (`EXEC_GAME_FUNCTION`).  
* El despachador valida `E < 39`, consulta `GAME_JUMP_TABLE` y realiza `EX DE, HL` antes de `JP (HL)`: **todos los manejadores `FUNC_*` reciben el puntero a `SCRAP` en el registro `DE`**.  
* Los resultados devueltos en la cláusula opcional `TO var1, var2, ...` se escriben de vuelta en `SCRAP+0..+1` (`ret1`), `SCRAP+2..+3` (`ret2`), `SCRAP+4..+5` (`ret3`), etc., y BBC BASIC los asigna a las variables de destino al retornar.

### 1.2. Mapa Completo de Memoria Z80

| Página Z80 | Rango | Uso en el ecosistema `BBC BASIC` \+ `AGX.LIB` |
| :---- | :---- | :---- |
| **Página 0** | `0080h–00FFh` | **`DMA_BUF` (128 B):** puente obligatorio para todas las operaciones de disco MSX-DOS 2 (`E = 19, 20, 36`). Aloja nombres de archivo (`$&80 = "FILE.MAP"`) y bloques de transferencia de 128 B sin pasar nunca punteros de Página 1 a BDOS (`0005h`). |
| **Página 0** | `0100h–3FFFh` | Núcleo de BBC BASIC, `SCRAP` (32 B), `AUDIO_ISR_P0` (`SOUND.LIB`) y pila TCP/IP UNAPI (`net.asm`). |
| **Página 1** | `4000h–7FF7h` | Segmento residente de `AGX.LIB` (`16.376` B): código Z80 de las 39 funciones \+ tablas internas (`SHADOW_SAT` 128 B, `SHADOW_SCT` 512 B, `PAL_MSX2_DEF` 32 B, `PAL_BASE` 32 B, `PAL_WORK` 32 B) \+ **`INTERNAL_MAP_BUF` (8.192 B)**. `AABB_BOX` (16 B) y `HUD_DIGITS` (5 B) reutilizan el espacio de `PAL_WORK` al ser operaciones mutuamente excluyentes. |
| **Página 2** | `8000h–BFFFh` | Programa BBC BASIC, variables, arrays (`DIM`) y librerías cargadas con `INSTALL`. `AGX.LIB` nunca invade ni reduce `HIMEM`. |
| **Página 3** | `0F41Fh–0F55Ch` | `KBUF`: trampolines EXTBIO instalados por `ld.com` (33 B por driver). Intacto. |
| **Página 3** | `0F560h–0F65Ch` | `BUF` (256 B libres bajo MSX-DOS 2): aloja el bloque de control/descriptores (`50` B) y el *stub* ISR residente del *Split-Screen* (`203` B, `0F592h–0F65Ch`, 100 % independiente de posición). |

### 1.3. Convivencia en VRAM de 128 KB con `GRX.LIB` v2.6

En modos bitmap MSX2 (`SCREEN 5..8`), **`GRX.LIB` v2.6** reubica las tablas de sprites al final de **Página 1** para liberar las 256 líneas completas de Página 0 (y Páginas 2–3 en `SC5/6`) para scroll hardware. `AGX.LIB` respeta escrupulosamente esta distribución: **jamás altera `R#5`, `R#6` ni `R#11`** y aplica la guarda automática `SPL_CLAMP_P1` al activar o actualizar el *Split-Screen*.

| Página VRAM | Direcciones (17 bits) | SCREEN 5 / 6 (`256×212` / `512×212`, 4 páginas) | SCREEN 7 / 8 (`512×212` / `256×212`, 2 páginas) |
| :---- | :---- | :---- | :---- |
| **Página 0** | `00000h–07FFFh` (`Y = 0..255`) | Escenario / Búfer libre (256 líneas completas). | Escenario / Búfer libre (256 líneas completas). |
| **Página 1** | `08000h–0FFFFh` (`Y = 256..511`) | **Zona segura:** líneas `0..231` (`8000h–F3FFh`) para atlas de tiles y HUD.<br>**Zona protegida de sprites:** `SCT = F400h` (`Y=232`), `SAT = F600h`, `SPT = F800h–FFFFh`. | **Zona segura:** líneas `0..239` (`10000h–1EFFFh`) para atlas de tiles y HUD.<br>**Zona protegida de sprites:** `SPT = 1F000h` (`Y=240`), `SCT = 1F800h`, `SAT = 1FA00h`. |
| **Página 2** | `10000h–17FFFh` (`Y = 512..767`) | Búfer de scroll A (recomendado junto a P3 con `HUD_TOP` en P1). | *(No existe; 128 KB cubiertos por P0 \+ P1.)* |
| **Página 3** | `18000h–1FFFFh` (`Y = 768..1023`) | Búfer de scroll B (doble búfer MSX2 `P2↔P3` o toro MSX2+ `P2+P3`). | *(No existe.)* |

> **Regla crítica al cargar archivos `.SC5` y definir sprites:** cuando cargues un tileset o imagen en Página 1 (`&8000`) mediante `DISK_LOAD_VRAM` (`E = 20`), limita siempre `max_len` a **`&6A00`** (212 líneas) o **`&2000`** (256 tiles de 8×8) y define los patrones de sprite (`VDU 23, 27..29`) **después** de la carga. Si datos gráficos 4bpp sobrescriben `F800h`, los sprites se dibujarán como barras verticales (`||||`).

### 1.4. Invariantes Críticos del Hardware MSX

1. **Registro de estado VDP (`R#15 = 0`):** todas las rutinas que leen `S#1` (`FH`, ID V9958) o `S#2` (`CE`, `HR`) ejecutan bajo `DI` y restauran obligatoriamente `R#15 = 0` antes de `EI`, evitando que el VBlank de la BIOS lea el registro incorrecto y cuelgue el sistema.  
2. **Protección de E/S en el PSG (`R#7`):** `INPUT_READ` (`E = 31`) fuerza siempre `AND 0BFh` (bit 6 \= 0, Puerto A entrada) y `OR 80h` (bit 7 \= 1, Puerto B salida) en `R#7` del AY-3-8910, y preserva el bit 7 (LED Kana) de `R#15`.  
3. **Silencio del sonido de teclado (`CLIKSW` \= `&F3DB`):** al usar `INPUT_READ` (`E = 31`), debe escribirse `?&F3DB = 0` al inicio del bucle de juego y `?&F3DB = 1 : ?&F3FA = ?&F3F8` al terminar (véase sección 7.2 para la explicación técnica completa).

---

## 2\. Bloque 1 — VSYNC, Shadow SAT/SCT y Rotación de Sprites (`E = 0..8`)

### Arquitectura del Bloque 1

El VDP TMS9918A (MSX1) solo puede mostrar **4 sprites** en una misma línea horizontal y el V9938/V9958 (MSX2/2+) solo **8 sprites**; el resto de planos con mayor índice en la *Sprite Attribute Table* (SAT) desaparecen por completo. Además, modificar sprites uno a uno desde BBC BASIC durante el barrido activo provoca *tearing* (sprites partidos entre cuadros) y sobrecarga de VDU.

`AGX.LIB` resuelve ambos problemas mediante un motor de **tablas sombra en RAM** (`SHADOW_SAT` de 128 bytes para 32 sprites × 4 bytes, y `SHADOW_SCT` de 512 bytes para 32 sprites × 16 líneas de color en Sprite Mode 2):

1. Durante la lógica del fotograma, tu programa actualiza `SHADOW_SAT` y `SHADOW_SCT` en RAM instantáneamente (`SPR_SET`, `SPR_HIDE`, `SPR_COL_SOLID`, `SPR_COL_LOAD`) sin tocar el VDP.  
2. Al llegar el VBlank (`GAME_VSYNC` o `SPR_FLUSH`), el Z80 vuelca toda la tabla de golpe mediante ráfagas `OUTI` con espaciado mínimo garantizado de `>= 34` T-states entre escrituras consecutivas al puerto `98h` (seguro incluso si el volcado se dispara fuera de VBlank).  
3. En cada volcado, un puntero circular `ROT_OFFSET` avanza `ROT_STEP` posiciones módulo `SPR_COUNT`, permutando las prioridades físicas de los planos para que, si se supera el límite de 4/8 sprites por línea, los sprites parpadeen de forma homogénea en lugar de desaparecer indefinidamente. En `rot_mode = 2` (Sprite Mode 2 de MSX2), `SHADOW_SCT` rota sincronizadamente con `SHADOW_SAT`.  
4. **Inmunidad frente al scroll vertical `R#23`:** en Sprite Mode 2, la coordenada `Y` de la SAT se suma al desplazamiento vertical `R#23`. Si un sprite oculto se deja fijo en `Y = 212`, al hacer scroll hacia abajo reaparece en pantalla. `DO_SPR_FLUSH_RAW` calcula dinámicamente `FL_HIDE_Y = (212 + R#23_activo) AND 255` —leyendo `P3_BOT_R23` si `HUD_TOP` está activo, `P3_TOP_R23` si el HUD está abajo, o `RG23SAV` sin split— y si el resultado coincide con `216` (`0D8h`, el código terminador de la SAT en Sprite Mode 2), lo sustituye por `217` para no cortar los sprites posteriores.

---

### `E = 0` — `FUNC_PRESENCE`: Detección estándar EXTBIO

**Introducción técnica:** Punto de entrada obligatorio de la convención de drivers EXTBIO en MSX-DOS 2 (`ld.com`). Permite a utilidades del sistema o rutinas en ensamblador verificar que el dispositivo `153` está cargado, conocer su nombre descriptivo en `KFUNC` (`0F87Fh`) y consultar su número de versión BCD (`0162h` \= v1.62). No requiere argumentos y no está pensado para invocarse directamente con datos desde BASIC, aunque es inofensivo.

* **Sintaxis (ensamblador):** `D = 153`, `E = 0`, `CALL 0FFCAh`  
* **Retorno en registros Z80:**  
  * `A`: `153` (`DEVICE_ID`).  
  * `BC`: `0162h` (`DEVICE_VERSION` v1.62).  
  * `KFUNC` (`0F87Fh`): cadena ASCIIZ `"MSX AGX Engine", 0`.

---

### `E = 1` — `GAME_INIT`: Inicialización del motor AGX

**Introducción técnica:** Sincroniza el driver con el modo de pantalla actual (`SCRMOD`, `ATRBAS` y el bit `A16` de `RG11SAV`), detecta automáticamente si el equipo monta un VDP **V9958 (MSX2+ / turbo R)** leyendo los bits `5..1` del registro de estado `S#1` (`ID = 2`, bajo `DI` y restaurando `R#15 = 0`), reinicia las variables internas de entrada (`INP_PREV`), scroll (`SCR_ACTIVE = 0`, `SCR_H_MODE = 0`, `SCR_V25..27 = 0`), ajuste `R#18` (`SPL_CUR_R18 = RG18SAV`) y mapa (`MAP_ADDR = INTERNAL_MAP_BUF`), oculta los 32 sprites en `SHADOW_SAT`, rellena `SHADOW_SCT` con color `0Fh` (blanco) y realiza un volcado inmediato limpio a VRAM.

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 1, max_sprites, rot_mode TO ver%, scrmod%, spr_count%
  ```  
* **Parámetros de entrada:**  
  * **`max_sprites` (`SCRAP+0..+1`, opcional):** número de planos lógicos activos (`1..32`) que se volcarán y rotarán en VRAM. Si se pasa `0`: toma **`31`** en `SCREEN 4..8` (para respetar el sprite \#31 usado como cursor gráfico por `GRX.LIB`) o **`32`** en `SCREEN 2/3`. Si es `> 32`, se recorta a `32`. *(Recomendación: tras desactivar el cursor con `OFF`, pasa **`32`** para evitar que el sprite \#31 aparezca durante scrolls verticales.)*  
  * **`rot_mode` (`SCRAP+2..+3`, opcional):** modo de rotación de prioridades de sprites:  
    * `0`: sin rotación (`ROT_OFFSET` siempre 0); vuelca `SAT` y `SCT` (en `SC4..8`) en orden fijo `0..SPR_COUNT-1`.  
    * `1`: rotación rápida solo de `SAT` (ideal si todos los sprites comparten la misma tabla de colores en VRAM o usas `SC2`). Valor por defecto si se pasa un valor `>= 3`.  
    * `2`: rotación completa y sincronizada de `SAT` **y** `SCT` (obligatorio en `SC4..8` cuando cada sprite tiene colores distintos o multicolores por línea).  
* **Valores de retorno (`TO`):**  
  * **`ver%` (`SCRAP+0..+1`):** versión del driver en BCD (`&0162` \= 354 decimal para v1.62).  
  * **`scrmod%` (`SCRAP+2..+3`):** modo de pantalla actual leído de `SCRMOD` (`0..8`).  
  * **`spr_count%` (`SCRAP+4..+5`):** número efectivo de sprites configurados (`1..32`).  
* **Notas técnicas:** Fija `ROT_STEP = 3` (coprimo con 31 y 32 para recorrer todos los planos sin ciclos cortos) y captura `LAST_JIFFY = (JIFFY)`. Llama siempre a `GAME_INIT` **después** de `MODE n` (y de `OFF` si no usarás cursor).

---

### `E = 2` — `GAME_VSYNC`: Espera sincronizada al VBlank y volcado opcional de sprites

**Introducción técnica:** Detiene la CPU en bajo consumo mediante la instrucción `HALT` (con `EI` activo, permitiendo la ejecución normal de `SOUND.LIB` y del *Split-Screen*) hasta que el contador del sistema `JIFFY` (`0FC9Eh`, incrementado a 50 Hz en PAL o 60 Hz en NTSC por la interrupción VBlank) cambia `frames` veces. Inmediatamente tras despertar en VBlank —momento óptimo sin *tearing*— puede invocar `DO_SPR_FLUSH_ROT` para volcar los sprites y avanzar su rotación.

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 2, frames, auto_flush TO delta_frames%, jiffy%
  ```  
* **Parámetros de entrada:**  
  * **`frames` (`SCRAP+0..+1`, opcional):** número de fotogramas VBlank a esperar (`1..255`). Tanto `0` como `1` esperan exactamente 1 VBlank (60/50 FPS); `2` fija 30/25 FPS, etc.  
  * **`auto_flush` (`SCRAP+2..+3`, opcional):** `0` \= solo espera VBlank (no toca la VRAM de sprites); `<> 0` (ej. `1`) \= vuelca automáticamente `SHADOW_SAT` (+ `SHADOW_SCT` si `rot_mode` es `0` o `2` en MSX2) y avanza `ROT_OFFSET` si `rot_mode > 0`.  
* **Valores de retorno (`TO`):**  
  * **`delta_frames%` (`SCRAP+0..+1`):** número de VBlanks reales transcurridos desde la llamada anterior a `GAME_VSYNC` (aritmética modular de 16 bits sobre `JIFFY`). Un valor `1` indica que el bucle cumple los 50/60 FPS; `>= 2` indica caída de fotogramas (*slowdown*).  
  * **`jiffy%` (`SCRAP+2..+3`):** valor actual de 16 bits del reloj `JIFFY` (`0..65535`), útil para animaciones periódicas o temporizadores.

---

### `E = 3` — `SPR_SET`: Posicionar y configurar un sprite en Shadow SAT

**Introducción técnica:** Actualiza la entrada de 4 bytes correspondiente al plano lógico `id` dentro de `SHADOW_SAT` en RAM (no accede al VDP). Aplica automáticamente la convención hardware del VDP de MSX donde `Y_vdp = Y_pantalla - 1` (ya que el VDP dibuja el sprite una línea debajo de su byte `Y` en la SAT), realiza recorte seguro ocultando el sprite si sus coordenadas salen del área visible y, si se indica color, rellena también las 16 líneas de `SHADOW_SCT[id]`.

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 3, id, x, y, pat [, col]
  ```  
* **Parámetros de entrada:**  
  * **`id` (`SCRAP+0..+1`):** índice lógico del sprite (`0..31`). Si `id >= 32` la llamada se ignora de forma segura.  
  * **`x` (`SCRAP+2..+3`):** coordenada horizontal en píxeles físicos (`0..255`). Se evalúa como entero de 16 bits: cualquier valor `< 0` o `> 255` (byte alto `D <> 0`) oculta el sprite automáticamente.  
  * **`y` (`SCRAP+4..+5`):** coordenada vertical en píxeles físicos (`0..211` en `SCREEN 4..8`, `0..191` en `SCREEN 2/3`). Cualquier valor `< 0` o `>= SPR_Y_HIDDEN` oculta el sprite automáticamente. Al escribirlo en `SHADOW_SAT`, se decrementa en 1 (`Y = 0` → `255` / `0FFh`, posición superior exacta de MSX).  
  * **`pat` (`SCRAP+6..+7`):** número de patrón de sprite (`0..255`). En sprites de 16×16 los patrones van de 4 en 4 (`0, 4, 8, ...`).  
  * **`col` (`SCRAP+8..+9`, opcional):** si es `0` (u omitido), conserva el color actual en `SHADOW_SAT+3` y `SHADOW_SCT[id]` (ideal para no sobreescribir colores multicolores cargados con `SPR_COL_LOAD`). Si es `<> 0`, escribe `col` en `SHADOW_SAT+3` (MSX1) y rellena los 16 bytes de `SHADOW_SCT[id]` (MSX2).  
* **Retorno:** Ninguno.

---

### `E = 4` — `SPR_HIDE`: Ocultar uno o todos los sprites

**Introducción técnica:** Marca como oculto un plano lógico individual o la totalidad de los 32 planos de `SHADOW_SAT` escribiendo `SPR_Y_HIDDEN` (`212` en MSX2, `192` en MSX1) en su byte `Y`. Durante el siguiente volcado (`GAME_VSYNC` con `auto_flush = 1` o `SPR_FLUSH`), el motor traducirá esa marca al valor `FL_HIDE_Y` dinámico inmune a `R#23`.

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 4, id
  ```  
* **Parámetros de entrada:**  
  * **`id` (`SCRAP+0..+1`):** índice lógico `0..31` para ocultar un único sprite, o **`-1`** (`&FFFF`) para ocultar los 32 sprites y reiniciar sus campos (`X = 0`, `PAT = 0`, `COL = 0Fh`). Cualquier otro valor fuera de `0..31` se ignora.  
* **Retorno:** Ninguno.

---

### `E = 5` — `SPR_COL_SOLID`: Fijar color uniforme y flags de sprite

**Introducción técnica:** Asigna un color uniforme (junto con los bits de control hardware de Sprite Mode 2\) tanto al cuarto byte de `SHADOW_SAT[id]` (usado en MSX1) como a las 16 líneas completas de `SHADOW_SCT[id]` (usado en MSX2). Permite cambiar el color de un sprite (por ejemplo, efecto de parpadeo blanco al recibir impacto) sin tener que volver a pasar coordenadas ni patrón.

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 5, id, col
  ```  
* **Parámetros de entrada:**  
  * **`id` (`SCRAP+0..+1`):** índice lógico del sprite (`0..31`).  
  * **`col` (`SCRAP+2..+3`):** byte de color y atributos VDP:  
    * Bits `3..0` (`0..15`): índice de color de la paleta.  
    * Bit `5` (`+32`, `IC`): *Ignore Collision* (excluye esta línea del flag de colisión hardware `S#0` en MSX2).  
    * Bit `6` (`+64`, `CC`): *Color Combination* (mezcla con operación OR con el sprite de plano anterior para lograr 3 colores combinados en MSX2).  
    * Bit `7` (`+128`, `EC`): *Early Clock* (desplaza el sprite 32 píxeles a la izquierda para entrada/salida suave por el borde izquierdo).  
* **Retorno:** Ninguno.

---

### `E = 6` — `SPR_COL_LOAD`: Cargar tabla de color multicolor por línea en Shadow SCT

**Introducción técnica:** En Sprite Mode 2 (`SCREEN 4..8`), cada una de las 16 líneas horizontales de un sprite puede tener su propio color y sus propios bits `EC`/`CC`/`IC`. Esta rutina copia 16 bytes consecutivos desde un bloque en RAM hacia `SHADOW_SCT[id]` mediante `LDIR`, quedando listos para rotar sincronizadamente con el sprite cuando `rot_mode = 2` (o en orden fijo con `rot_mode = 0`).

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 6, id, ram_addr
  ```  
* **Parámetros de entrada:**  
  * **`id` (`SCRAP+0..+1`):** índice lógico del sprite (`0..31`).  
  * **`ram_addr` (`SCRAP+2..+3`):** dirección de memoria RAM (en **Página 0, Página 2 o Página 3**, por ejemplo un bloque reservado con `DIM col% 15`) que contiene exactamente 16 bytes de color (línea 0 a línea 15). **Nunca** pases una dirección en Página 1 (`&4000–&7FFF`), ya que Página 1 está conmutada al segmento de `AGX.LIB`.  
* **Retorno:** Ninguno.

---

### `E = 7` — `SPR_FLUSH`: Volcado inmediato de Shadow SAT/SCT a VRAM

**Introducción técnica:** Ejecuta manualmente la transferencia a VRAM de `SHADOW_SAT` (y de `SHADOW_SCT` si `SCRMOD >= 4` y `rot_mode <> 1`), esperando previamente a que termine cualquier comando del blitter VDP (`WAIT_VDP_READY`) y manteniendo el temporizado seguro de `>= 34` T-states por `OUTI`. Si `rot_mode > 0`, avanza `ROT_OFFSET` antes del volcado. Útil cuando deseas separar el momento de sincronización `GAME_VSYNC` del volcado de sprites o modificar el paso de rotación sobre la marcha.

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 7, rot_step_override
  ```  
* **Parámetros de entrada:**  
  * **`rot_step_override` (`SCRAP+0..+1`, opcional):** si es `0` (u omitido), utiliza el `ROT_STEP` configurado actualmente (defecto `3`); si es `1..255`, actualiza `ROT_STEP` de forma permanente a ese valor antes de rotar.  
* **Retorno:** Ninguno.

---

### `E = 8` — `SPR_CONFIG`: Reconfiguración en caliente del motor de sprites

**Introducción técnica:** Permite ajustar durante la ejecución la cantidad de sprites activos, el modo de rotación y el incremento de rotación sin reiniciar las tablas sombra ni borrar los sprites ya colocados.

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 8, max_sprites, rot_mode, rot_step
  ```  
* **Parámetros de entrada:**  
  * **`max_sprites` (`SCRAP+0..+1`):** `0` \= mantener sin cambios; `1..32` \= nuevo número de planos activos (valores `> 32` se recortan a `32`). Al cambiarlo, `ROT_OFFSET` se reinicia a `0` para mantener la invariante `ROT_OFFSET < SPR_COUNT`.  
  * **`rot_mode` (`SCRAP+2..+3`):** cualquier valor negativo (ej. `-1`) \= mantener sin cambios; `0` \= sin rotación (`SAT+SCT`), `1` \= rotar solo `SAT`, `2` \= rotar `SAT+SCT`. Valores `>= 3` se ignoran.  
  * **`rot_step` (`SCRAP+4..+5`):** `0` \= mantener sin cambios; `1..255` \= nuevo salto de rotación por fotograma (recomendado número primo coprimo con `max_sprites`, como `3`, `5` o `7`).  
* **Retorno:** Ninguno.

---

## 3\. Bloque 2 — Blitter de Tilemaps y Motor de Colisiones (`E = 9..15`)

### Arquitectura del Bloque 2

El Bloque 2 implementa un motor de mapas de tiles matriciales (1 byte por celda \= hasta 256 tipos de tile) y un subsistema de colisiones AABB en aritmética entera de 16 bits con signo:

* **Modos tile nativos (`SCREEN 2` / `SCREEN 4`):** escribe directamente en la *Pattern Name Table* (`1800h`, 32×24 celdas) mediante bucles `OUTI` con recorte automático al borde derecho (columna 31\) e inferior (fila 23).  
* **Modos bitmap MSX2 (`SCREEN 5..8`):** lee cada ID de tile (`0..255`) del mapa en RAM, calcula sus coordenadas `(SX, SY)` en el atlas de Página `atlas_pg` (por defecto Página 1\) y lanza un comando hardware **`HMMM`** del V9938 hacia `(DX, DY)` en `dest_pg`:  
  * **Atlas en 256 px (`SCREEN 5` / `SCREEN 8`):** con tiles `8×8` hay **32 tiles por fila** (`ID = fila * 32 + col`, 8 filas \= 64 px de alto para los 256 tiles); con tiles `16×16` hay **16 tiles por fila** (`ID = fila * 16 + col`).  
  * **Atlas en 512 px (`SCREEN 6` / `SCREEN 7`):** con tiles `8×8` hay **64 tiles por fila**; con tiles `16×16` hay **32 tiles por fila**.  
* **Motor AABB con signo de 16 bits:** la comparación `CMP_S16_HL_DE` invierte el bit de signo (`XOR 80h`) en ambos operandos para comparar correctamente coordenadas negativas (entidades entrando o saliendo de pantalla) sin desbordamiento.

---

### `E = 9` — `MAP_CONFIG`: Configuración del tilemap y del blitter

**Introducción técnica:** Define la geometría del mapa en memoria (dirección base, ancho y alto en tiles), el tamaño de cada tile (`8×8` o `16×16`), las páginas VRAM de origen (atlas) y destino (pantalla) para modos bitmap, y el umbral numérico que separa los tiles atravesables de los sólidos. Además, sitúa el cursor de escritura rápida `MAP_CUR_PTR` al inicio del mapa.

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 9, map_addr, map_w, map_h, tile_sz [, atlas_pg, dest_pg, solid_thr]
  ```  
* **Parámetros de entrada:**  
  * **`map_addr` (`SCRAP+0..+1`):** dirección en RAM donde reside la matriz de tiles (`map_w * map_h` bytes). Pasar **`0`** selecciona automáticamente **`INTERNAL_MAP_BUF`** (el buffer interno de 8.192 bytes dentro de `AGX.LIB`, sin gastar RAM de BASIC).  
  * **`map_w` (`SCRAP+2..+3`):** ancho total del mapa en tiles (`1..65535`; con `INTERNAL_MAP_BUF`, asegúrate de que `map_w * map_h <= 8192`).  
  * **`map_h` (`SCRAP+4..+5`):** alto total del mapa en tiles.  
  * **`tile_sz` (`SCRAP+6..+7`):** tamaño de tile en modos bitmap y colisiones: `0` \= **8×8 píxeles**, `1` \= **16×16 píxeles** (se aplica máscara `&01`).  
  * **`atlas_pg` (`SCRAP+8..+9`, opcional):** página VRAM donde reside el atlas de tiles en `SCREEN 5..8` (`1..3`). Si es `0` (u omitido), toma el valor por defecto **`1`**.  
  * **`dest_pg` (`SCRAP+10..+11`, opcional):** página VRAM destino por defecto para `MAP_DRAW` y `MAP_SET_TILE` (`0..3`, defecto `0`).  
  * **`solid_thr` (`SCRAP+12..+13`, opcional):** umbral de solidez (`1..255`). Todo tile con `tile_id >= solid_thr` se considera sólido en `MAP_GET_TILE` y `COL_SPR_MAP`. Si se pasa `0`, toma el defecto **`128`** (`0..127` atravesables, `128..255` sólidos).  
* **Retorno:** Ninguno.

---

### `E = 10` — `MAP_DRAW`: Dibujado de ventana, fila o columna del tilemap

**Introducción técnica:** Renderiza un rectángulo de `cols × rows` tiles desde el mapa en RAM comenzando en la celda `(cam_tx, cam_ty)` hacia la posición en pantalla `(dst_tx, dst_ty)`. En `SCREEN 2/4` transfiere filas completas mediante `OUTI` a `1800h`; en `SCREEN 5..8` lanza comandos `HMMM` encadenados con espera `WAIT_VDP_READY` automática. Permite tanto pintar una pantalla entera de golpe como actualizar una sola fila o columna durante un scroll manual.

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 10, cam_tx, cam_ty, dst_tx, dst_ty [, cols, rows]
  ```  
* **Parámetros de entrada:**  
  * **`cam_tx` (`SCRAP+0..+1`):** columna inicial dentro del mapa (`0..map_w-1`).  
  * **`cam_ty` (`SCRAP+2..+3`):** fila inicial dentro del mapa (`0..map_h-1`).  
  * **`dst_tx` (`SCRAP+4..+5`):** columna destino en pantalla/VRAM (en unidades de tile; hace *wrap* circular módulo 32/64 en `8×8` o 16/32 en `16×16`).  
  * **`dst_ty` (`SCRAP+6..+7`):** fila destino en pantalla/VRAM (en `SC2/4`: `0..23`; en `SC5..8`: wrap circular módulo 32 en `8×8` o 16 en `16×16`).  
  * **`cols` (`SCRAP+8..+9`, opcional):** ancho de la región en tiles. Si es `0` (u omitido), calcula automáticamente el ancho completo de pantalla (`32` en `SC2/4/5/8` 8×8, `64` en `SC6/7` 8×8, `16` en `SC5/8` 16×16, `32` en `SC6/7` 16×16).  
  * **`rows` (`SCRAP+10..+11`, opcional):** alto de la región en tiles. Si es `0` (u omitido), calcula automáticamente la altura completa (`24` en `SC2/4`, `26` en `SC5..8` 8×8, `13` en `SC5..8` 16×16).  
* **Retorno:** Ninguno.  
* **Notas técnicas:** No realiza acción si `SCRMOD < 2` o `MAP_W == 0`.

---

### `E = 11` — `MAP_GET_TILE`: Consulta de celda y estado de solidez

**Introducción técnica:** Calcula la dirección lineal `MAP_ADDR + ty * MAP_W + tx` verificando los límites `[0..MAP_W-1] × [0..MAP_H-1]` (rechazando también coordenadas negativas), lee el identificador de tile y lo compara con `MAP_SOLID_THR`. Si la coordenada está fuera del mapa devuelve `tile_id = 0` y `is_solid = 0` (libre) sin corromper memoria.

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 11, tx, ty TO tile_id%, is_solid%
  ```  
* **Parámetros de entrada:**  
  * **`tx` (`SCRAP+0..+1`):** coordenada X de la celda en tiles (16 bits con signo).  
  * **`ty` (`SCRAP+2..+3`):** coordenada Y de la celda en tiles (16 bits con signo).  
* **Valores de retorno (`TO`):**  
  * **`tile_id%` (`SCRAP+0..+1`):** identificador de tile (`0..255`), o `0` si está fuera de límites.  
  * **`is_solid%` (`SCRAP+2..+3`):** `1` si `tile_id% >= MAP_SOLID_THR`, `0` si es atravesable o fuera de límites.

---

### `E = 12` — `MAP_SET_TILE`: Modificar un tile en RAM y redibujarlo opcionalmente

**Introducción técnica:** Permite alterar el mapa dinámicamente (recoger monedas, romper bloques, abrir puertas, construir escenarios desde BASIC) escribiendo el nuevo `tile_id` en `(tx, ty)` con protección de límites. Si `draw_flag <> 0`, actualiza inmediatamente ese único tile en VRAM (`OUT` a Name Table o un único `HMMM` de 8×8/16×16) sin repintar el resto de la pantalla.

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 12, tx, ty, tile_id [, draw_flag, dst_tx, dst_ty]
  ```  
* **Parámetros de entrada:**  
  * **`tx` (`SCRAP+0..+1`):** columna del mapa (`0..map_w-1`). Si está fuera de límites no hace nada.  
  * **`ty` (`SCRAP+2..+3`):** fila del mapa (`0..map_h-1`).  
  * **`tile_id` (`SCRAP+4..+5`):** nuevo valor de tile (`0..255`).  
  * **`draw_flag` (`SCRAP+6..+7`, opcional):** `0` \= solo modifica el mapa en RAM; `<> 0` \= además redibuja el tile inmediatamente en VRAM.  
  * **`dst_tx` (`SCRAP+8..+9`, opcional):** columna destino en VRAM si `draw_flag <> 0`.  
  * **`dst_ty` (`SCRAP+10..+11`, opcional):** fila destino en VRAM si `draw_flag <> 0` (en `SC2/4`, ignorado si `>= 24`).  
* **Retorno:** Ninguno.

---

### `E = 13` — `COL_AABB`: Colisión caja contra caja (16 bits con signo)

**Introducción técnica:** Evalúa la intersección de dos rectángulos alineados con los ejes (*Axis-Aligned Bounding Box*) en Z80 puro usando comparaciones de 16 bits con signo (`x1 < x2 + w2` AND `x2 < x1 + w1` AND `y1 < y2 + h2` AND `y2 < y1 + h1`). Admite coordenadas negativas y mundos grandes de hasta ±32.767 píxeles.

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 13, x1, y1, w1, h1, x2, y2, w2, h2 TO hit%
  ```  
* **Parámetros de entrada:**  
  * **`x1, y1` (`SCRAP+0..+3`):** esquina superior izquierda de la caja 1 (16 bits con signo).  
  * **`w1, h1` (`SCRAP+4..+7`):** ancho y alto de la caja 1 en píxeles (enteros positivos).  
  * **`x2, y2` (`SCRAP+8..+11`):** esquina superior izquierda de la caja 2 (16 bits con signo).  
  * **`w2, h2` (`SCRAP+12..+15`):** ancho y alto de la caja 2 en píxeles.  
* **Valores de retorno (`TO`):**  
  * **`hit%` (`SCRAP+0..+1`):** `1` si las cajas se solapan, `0` si no hay intersección.

---

### `E = 14` — `COL_SPR_MAP`: Colisión de una caja contra el mapa sólido

**Introducción técnica:** Traduce las 4 esquinas de la caja de colisión `(px, py)` a `(px + w - 1, py + h - 1)` a coordenadas de tile mediante desplazamientos aritméticos con signo (`>> 3` en 8×8 o `>> 4` en 16×16) y consulta las 4 celdas correspondientes en el tilemap contra `MAP_SOLID_THR`. Permite resolver físicas de plataformas (suelo, techo, paredes izquierda/derecha) en una única llamada por entidad.

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 14, px, py, w, h TO hit_mask%, tile_id%
  ```  
* **Parámetros de entrada:**  
  * **`px, py` (`SCRAP+0..+3`):** esquina superior izquierda de la *hitbox* en píxeles absolutos del mundo (16 bits con signo).  
  * **`w, h` (`SCRAP+4..+7`):** ancho y alto de la *hitbox* en píxeles. Si `w == 0` o `h == 0`, retorna `0, 0`. *(Recomendación: para sprites de 16×16 en tiles de 8×8, usar una hitbox ajustada de `12×14` centrada ofrece mejor jugabilidad; ten en cuenta que si `w` o `h` supera `2 × tile_size`, un obstáculo intermedio entre esquinas no se muestrea.)*  
* **Valores de retorno (`TO`):**  
  * **`hit_mask%` (`SCRAP+0..+1`):** máscara de bits de las esquinas que tocaron un tile sólido:  
    * Bit `0` (`1`): esquina superior izquierda `(px, py)`.  
    * Bit `1` (`2`): esquina superior derecha `(px + w - 1, py)`.  
    * Bit `2` (`4`): esquina inferior izquierda `(px, py + h - 1)`.  
    * Bit `3` (`8`): esquina inferior derecha `(px + w - 1, py + h - 1)`.  
    * Ejemplos prácticos: suelo tocado \= `(hit_mask% AND 12) <> 0`; pared derecha \= `(hit_mask% AND 10) <> 0`; pared izquierda \= `(hit_mask% AND 5) <> 0`; techo \= `(hit_mask% AND 3) <> 0`.  
  * **`tile_id%` (`SCRAP+2..+3`):** identificador (`0..255`) del primer tile sólido detectado (en orden sup-izq, sup-der, inf-izq, inf-der), útil para distinguir ladrillo normal, pinchos o agua; `0` si `hit_mask% = 0`.

---

### `E = 15` — `COL_SPR_RANGE`: Colisión de una caja contra un rango de sprites en Shadow SAT

**Introducción técnica:** Recorre en Z80 puro los planos lógicos `id0..id1` de `SHADOW_SAT`, saltando automáticamente cualquier sprite oculto (`Y == SPR_Y_HIDDEN`), recuperando su posición real en pantalla `(X, Y_sat + 1)` y comprobando su caja `(sw × sh)` contra la caja `(x, y, w, h)` mediante `AABB_TEST_IX`. Sustituye bucles `FOR` costosos en BASIC para colisiones jugador vs balas/enemigos.

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 15, x, y, w, h, id0, id1, sw, sh TO hit_id%
  ```  
* **Parámetros de entrada:**  
  * **`x, y, w, h` (`SCRAP+0..+7`):** caja de prueba (16 bits con signo) en coordenadas de pantalla.  
  * **`id0` (`SCRAP+8..+9`):** primer plano lógico de `SHADOW_SAT` a comprobar (`0..31`).  
  * **`id1` (`SCRAP+10..+11`):** último plano lógico inclusive (`id0..31`; valores `>= 32` se recortan a `31`). Si `id0 >= 32` o `id1 < id0`, devuelve `-1`.  
  * **`sw, sh` (`SCRAP+12..+15`):** ancho y alto en píxeles asumido para los sprites del rango (ej. `16, 16` o `8, 8`).  
* **Valores de retorno (`TO`):**  
  * **`hit_id%` (`SCRAP+0..+1`):** índice lógico (`0..31`) del primer sprite del rango que colisiona, o **`-1`** (`&FFFF`) si no hubo ningún impacto.

---

## 4\. Bloque 3 — Buffer Interno de 8 KB, Disco→VRAM/Mapa y ZX0 (`E = 16..22`)

### Arquitectura del Bloque 3

En BBC BASIC sobre MSX-DOS 2, la Página 1 (`4000h–7FFFh`) donde vive `AGX.LIB` se conmuta cuando se llama a BDOS (`0005h`), por lo que nunca puede pasarse un puntero de Página 1 a las funciones de archivo DOS2. `AGX.LIB` encapsula todas las operaciones mediante `BDOS_SAFE` (preservando `IX` e `IY`) y usa **`DMA_BUF` (`0080h`, 128 bytes en Página 0\)** como puente de nombres ASCIIZ y de bloques de transferencia:

* **Convención cómoda de nombres de archivo (`name_addr = 0`):** antes de llamar a `E = 19`, `E = 20` o `E = 36`, basta ejecutar en BBC BASIC:  
  ```basic
  $&80 = "NIVEL1.MAP"
  ```  
  El operador `$` de BBC BASIC termina la cadena con `CR` (`0Dh`), y `DISK_PREP_PATH` convierte automáticamente el primer `0Dh` en `00h` (formato ASCIIZ exigido por MSX-DOS 2\) antes de llamar a `DOS_OPEN` (`43h`) o `DOS_CREATE` (`44h`).  
* **Descompresor ZX0 integrado (Einar Saukas, 68 bytes Z80):** permite almacenar mapas y pantallas comprimidos en disco (reduciendo el tamaño entre un 50 % y un 85 %) y descomprimirlos directamente al vuelo en RAM.

---

### `E = 16` — `MAP_FILL`: Relleno completo del mapa

**Introducción técnica:** Calcula el tamaño total `MAP_W * MAP_H` en bytes y rellena toda la matriz de tiles con `tile_id` mediante la técnica clásica `LDIR` solapado (escribiendo el primer byte y copiando `N - 1` bytes), reiniciando además el cursor de escritura rápida `MAP_CUR_PTR` al inicio del mapa (`MAP_ADDR`).

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 16, tile_id
  ```  
* **Parámetros de entrada:**  
  * **`tile_id` (`SCRAP+0..+1`):** valor de tile (`0..255`) con el que se rellenarán todas las celdas.  
* **Retorno:** Ninguno.

---

### `E = 17` — `MAP_SEEK`: Posicionar el cursor de escritura rápida en el mapa

**Introducción técnica:** Calcula la dirección exacta de la celda `(tx, ty)` dentro del mapa configurado y la almacena en `MAP_CUR_PTR` para posteriores llamadas secuenciales a `MAP_WRITE`. Si `(tx, ty)` está fuera de límites (`< 0` o `>= MAP_W / MAP_H`), la operación se ignora sin alterar el cursor.

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 17, tx, ty
  ```  
* **Parámetros de entrada:**  
  * **`tx` (`SCRAP+0..+1`):** columna destino (`0..map_w-1`).  
  * **`ty` (`SCRAP+2..+3`):** fila destino (`0..map_h-1`).  
* **Retorno:** Ninguno.

---

### `E = 18` — `MAP_WRITE`: Escritura en bloque de 1 a 7 tiles secuenciales

**Introducción técnica:** Escribe de 1 a 7 bytes consecutivos a partir de `MAP_CUR_PTR` y actualiza automáticamente dicho cursor. Permite poblar `INTERNAL_MAP_BUF` desde sentencias `DATA` de BBC BASIC hasta 7 veces más rápido que llamando a `MAP_SET_TILE` celda por celda.

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 18, count, t0 [, t1, t2, t3, t4, t5, t6]
  ```  
* **Parámetros de entrada:**  
  * **`count` (`SCRAP+0..+1`):** número de tiles a escribir (`1..7`; si es `0` no escribe nada; si es `>= 8` se limita a `7`).  
  * **`t0..t6` (`SCRAP+2..+15`):** identificadores de tile (`0..255`) que se escribirán en posiciones sucesivas desde `MAP_CUR_PTR`.  
* **Retorno:** Ninguno. *(Nota: no hace comprobación de fin de buffer en cada byte; asegúrate de no escribir más allá de `MAP_W * MAP_H`.)*

---

### `E = 19` — `DISK_LOAD_MAP`: Carga de mapa desde disco (raw o comprimido ZX0)

**Introducción técnica:** Abre un archivo binario MSX-DOS 2, salta opcionalmente `skip_hdr` bytes mediante `DOS_SEEK` (`4Ah`) y carga su contenido en `MAP_ADDR` (por defecto `INTERNAL_MAP_BUF`, hasta 8.192 bytes) transfiriendo bloques de 128 B a través de `DMA_BUF`. Cuando `zx0_flag <> 0`, mide el tamaño restante del archivo en disco, lo carga pegado al **final** del bloque de 8 KB (`MAP_ADDR + 8192 - file_size`) y ejecuta `DZX0_STANDARD` *in-place* hacia `MAP_ADDR`, devolviendo el tamaño final descomprimido.

* **Sintaxis BBC BASIC:**  
  ```basic
  $&80 = "NIVEL1.MAP"
  SYS 153, 19, name_addr, zx0_flag, skip_hdr TO err%, bytes_loaded%
  ```  
* **Parámetros de entrada:**  
  * **`name_addr` (`SCRAP+0..+1`, opcional):** dirección en Página 0, 2 o 3 de una cadena terminada en `0` o `CR`. Pasar **`0`** usa directamente `$&80` (`DMA_BUF`).  
  * **`zx0_flag` (`SCRAP+2..+3`, opcional):** `0` \= archivo raw sin comprimir; `<> 0` (ej. `1`) \= archivo comprimido con **ZX0** (descompresión automática *in-place*).  
  * **`skip_hdr` (`SCRAP+4..+5`, opcional):** número de bytes de cabecera a saltar al principio del archivo (`0` \= ninguno, `7` \= cabecera estándar BSAVE de MSX).  
* **Valores de retorno (`TO`):**  
  * **`err%` (`SCRAP+0..+1`):** `0` si la carga tuvo éxito; código de error MSX-DOS 2 (`&D7` archivo no encontrado, etc.) si falló; `&FF` (255) si en modo ZX0 el archivo comprimido supera 8.192 bytes.  
  * **`bytes_loaded%` (`SCRAP+2..+3`):** número de bytes cargados (en modo raw) o descomprimidos (en modo ZX0).

---

### `E = 20` — `DISK_LOAD_VRAM`: Streaming directo Disco → VRAM (17 bits, 0 bytes de RAM)

**Introducción técnica:** Transfiere archivos grandes (pantallas `.SC5`, `.SC7`, `.SC8`, tilesets completos) directamente desde disco hacia cualquier dirección de los **128 KB de VRAM** sin consumir memoria RAM de BBC BASIC ni usar el buffer interno de 8 KB. Configura el puntero de escritura VRAM de 17 bits (`R#14` \+ `A0..A13`), lee en ráfagas de 128 bytes hacia `DMA_BUF` (`0080h`) y las vuelca inmediatamente al puerto `98h` con `OUTI`. Controla con exactitud los límites `max_len` incluso cuando son múltiplos exactos de 128 (`DK_LAST_BLK`).

* **Sintaxis BBC BASIC:**  
  ```basic
  $&80 = "ATLAS.SC5"
  SYS 153, 20, name_addr, vram_lo, vram_hi, skip_hdr, max_len TO err%, bytes_written%
  ```  
* **Parámetros de entrada:**  
  * **`name_addr` (`SCRAP+0..+1`, opcional):** `0` \= nombre en `$&80`; si no, puntero en P0/P2/P3.  
  * **`vram_lo` (`SCRAP+2..+3`):** 16 bits bajos de la dirección destino en VRAM (`0000h–FFFFh`, ej. `&0000` para Página 0, `&8000` para Página 1 en SC5/6).  
  * **`vram_hi` (`SCRAP+4..+5`):** bit 16 de la dirección VRAM (`0` \= primeros 64 KB `00000h–0FFFFh`, `1` \= segundos 64 KB `10000h–1FFFFh`; en SC5/6: `P0=&0000,0`, `P1=&8000,0`, `P2=&0000,1`, `P3=&8000,1`).  
  * **`skip_hdr` (`SCRAP+6..+7`, opcional):** bytes de cabecera inicial a descartar (`7` para archivos `.SC5`/`.SC7`/`.SC8` guardados con `BSAVE`).  
  * **`max_len` (`SCRAP+8..+9`, opcional):** número máximo de bytes a escribir en VRAM (`0` \= leer hasta EOF). **Imprescindible** acotar a `&6A00` (212 líneas) o `&2000` (256 tiles 8×8) al cargar en Página 1 (`&8000, 0`) bajo `GRX.LIB` v2.6 para no pisar las tablas de sprites (`F400h–FFFFh`).  
* **Valores de retorno (`TO`):**  
  * **`err%` (`SCRAP+0..+1`):** `0` \= OK; distinto de `0` \= código de error MSX-DOS 2\.  
  * **`bytes_written%` (`SCRAP+2..+3`):** total de bytes escritos en VRAM (módulo 65536).

---

### `E = 21` — `ZX0_DECOMP`: Descompresor ZX0 RAM → RAM

**Introducción técnica:** Expone el descompresor estándar ZX0 de Einar Saukas (`DZX0_STANDARD`) para descomprimir bloques ya presentes en memoria RAM (por ejemplo, datos embebidos, tablas o sprites cargados en un bloque `DIM`).

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 21, src_addr, dst_addr TO out_bytes%
  ```  
* **Parámetros de entrada:**  
  * **`src_addr` (`SCRAP+0..+1`):** dirección en RAM de los datos comprimidos en formato ZX0 (en P0/P2/P3 o dentro de `INTERNAL_MAP_BUF`).  
  * **`dst_addr` (`SCRAP+2..+3`, opcional):** dirección destino en RAM. Si es `0` (u omitido), descomprime en **`INTERNAL_MAP_BUF`**.  
* **Valores de retorno (`TO`):**  
  * **`out_bytes%` (`SCRAP+0..+1`):** tamaño total en bytes del bloque descomprimido.

---

### `E = 22` — `VRAM_UPLOAD`: Copia rápida RAM → VRAM (17 bits)

**Introducción técnica:** Transfiere hasta 65.535 bytes desde memoria RAM hacia cualquier dirección VRAM de 17 bits mediante `VDP_SET_VRAM_WR_17` y un bucle cerrado `OUTI` bajo `DI` (tras `WAIT_VDP_READY`). Es la vía ideal para subir a VRAM un bloque descomprimido con `ZX0_DECOMP` o generado procedimentalmente en `INTERNAL_MAP_BUF`.

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 22, src_addr, vram_lo, vram_hi, length
  ```  
* **Parámetros de entrada:**  
  * **`src_addr` (`SCRAP+0..+1`):** dirección origen en RAM; `0` usa **`INTERNAL_MAP_BUF`**.  
  * **`vram_lo` (`SCRAP+2..+3`):** 16 bits bajos de la dirección VRAM destino (`0000h–FFFFh`).  
  * **`vram_hi` (`SCRAP+4..+5`):** bit 16 de la dirección VRAM (`0` o `1`).  
  * **`length` (`SCRAP+6..+7`):** longitud en bytes a copiar (`1..65535`; si es `0` retorna sin hacer nada).  
* **Retorno:** Ninguno.

---

## 5\. Bloque 4A — Motor de Paleta V9938: Fade y Rotación (`E = 23..26`)

### Arquitectura del Bloque 4A

El VDP V9938/V9958 dispone de una paleta programable de 16 colores de 9 bits (`R, G, B` de `0..7` cada uno, 512 colores) accesible mediante `R#16` y el puerto `9Ah` (dos bytes por color: `(R << 4) | B` seguido de `G`).

`AGX.LIB` mantiene una paleta maestra de referencia en RAM (**`PAL_BASE`**, 32 bytes) y un búfer de transformación (**`PAL_WORK`**, 32 bytes):

* Los *fades* (`PAL_FADE`) son **100 % no destructivos**: siempre recalculan cada canal respecto a `PAL_BASE` según el nivel `0..14` (`0` \= negro total, `7` \= paleta original exacta, `14` \= blanco total) y vuelcan `PAL_WORK` al puerto `9Ah`, por lo que puedes oscurecer hasta `0` y volver a `7` sin perder nunca los colores originales.  
* En *fades* progresivos (`speed > 0`), la espera entre pasos usa `WAIT_B_VBLANKS` con `EI` activo, manteniendo vivos tanto la música de `SOUND.LIB` como el *Split-Screen* durante toda la transición.

---

### `E = 23` — `PAL_SET`: Fijar un color RGB en la paleta maestra

**Introducción técnica:** Codifica las componentes `R`, `G` y `B` (`0..7`) en el formato nativo de 2 bytes del V9938, actualiza la entrada `col` dentro de `PAL_BASE` y, si `apply <> 0`, la escribe de inmediato en el puerto de paleta `9Ah` programando `R#16 = col`.

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 23, col, r, g, b [, apply]
  ```  
* **Parámetros de entrada:**  
  * **`col` (`SCRAP+0..+1`):** índice de color (`0..15`, máscara `&0F`).  
  * **`r` (`SCRAP+2..+3`):** intensidad de rojo (`0..7`, máscara `&07`).  
  * **`g` (`SCRAP+4..+5`):** intensidad de verde (`0..7`, máscara `&07`).  
  * **`b` (`SCRAP+6..+7`):** intensidad de azul (`0..7`, máscara `&07`).  
  * **`apply` (`SCRAP+8..+9`, opcional):** `0` \= actualiza solo `PAL_BASE` en RAM (útil para preparar varios colores y luego hacer *fade in* desde negro); `<> 0` \= además aplica ese color inmediatamente al VDP.  
* **Retorno:** Ninguno.

---

### `E = 24` — `PAL_LOAD`: Cargar una paleta completa de 16 colores (32 bytes)

**Introducción técnica:** Carga 32 bytes en `PAL_BASE` desde cuatro posibles orígenes (buffer interno, VRAM de 17 bits, paleta estándar MSX2 embebida o dirección RAM directa), restablece el nivel de fade interno `PAL_CUR_LVL = 7` (brillo normal) y opcionalmente vuelca los 16 colores al VDP. En modo VRAM (`mode = 1`), lee con temporización segura de 41 T-states entre lecturas (`PAL_READ_VRAM32`) y restaura `R#14 = 0`.

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 24, mode, arg2, arg3 [, apply]
  ```  
* **Parámetros de entrada:**  
  * **`mode` (`SCRAP+0..+1`):** origen de los 32 bytes de paleta:  
    * `0`: desde `INTERNAL_MAP_BUF + arg2` (`arg2` acotado automáticamente a `<= 8160`).  
    * `1`: desde **VRAM de 17 bits** (`arg2 = vram_lo`, `arg3 = vram_hi` bit 16). Ideal para extraer la paleta embebida en archivos `.SC5` (en `&7680, 0` tras cargar la pantalla en Página 0).  
    * `2`: carga la **paleta MSX2 estándar** (`PAL_MSX2_DEF`) integrada en `AGX.LIB` (`arg2` y `arg3` ignorados).  
    * `3` (o superior): copia directa desde la dirección RAM `arg2` (en Página 0, 2 o 3).  
  * **`arg2` (`SCRAP+2..+3`):** offset en buffer interno (`mode=0`), `vram_lo` (`mode=1`) o dirección RAM (`mode=3`).  
  * **`arg3` (`SCRAP+4..+5`):** `vram_hi` (`0` o `1`, solo usado en `mode=1`).  
  * **`apply` (`SCRAP+6..+7`, opcional):** `0` \= carga solo en `PAL_BASE` (sin cambiar la pantalla, ideal antes de un *fade in*); `<> 0` \= vuelca inmediatamente los 16 colores al VDP.  
* **Retorno:** Ninguno.

---

### `E = 25` — `PAL_FADE`: Transición de brillo (Fade a negro, normal o blanco)

**Introducción técnica:** Aplica una transformación sustractiva (`max(0, c - delta)` para `lvl < 7`) o aditiva (`min(7, c + delta)` para `lvl > 7`) a todos los canales RGB de un rango contiguo de colores respecto a `PAL_BASE`. Permite fundidos completos de toda la pantalla o parciales (por ejemplo, oscurecer solo los colores del escenario manteniendo los colores del marcador brillantes).

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 25, target_lvl, first_col, count, speed
  ```  
* **Parámetros de entrada:**  
  * **`target_lvl` (`SCRAP+0..+1`):** nivel de brillo destino (acotado automáticamente a `[0..14]`):  
    * `0`: negro absoluto.  
    * `1..6`: pasos intermedios de oscurecimiento.  
    * `7`: brillo original exacto de `PAL_BASE`.  
    * `8..13`: pasos intermedios de aclarado (*flash* de explosión o teletransporte).  
    * `14`: blanco absoluto (`7, 7, 7`).  
  * **`first_col` (`SCRAP+2..+3`):** primer índice de color afectado (`0..15`).  
  * **`count` (`SCRAP+4..+5`):** número de colores consecutivos a transformar (`1..16`; `0` equivale a `16`; acotado a `16 - first_col`).  
  * **`speed` (`SCRAP+6..+7`):** velocidad de transición en VBlanks por paso:  
    * `0`: aplica `target_lvl` de golpe en un solo cuadro (inmediato).  
    * `1..255`: avanza de 1 en 1 desde `PAL_CUR_LVL` hasta `target_lvl` esperando `speed` VBlanks entre cada paso (ej. `speed = 3` realiza un fade completo 7→0 en 21 cuadros ≈ 0,35 s a 60 Hz).  
* **Retorno:** Ninguno.

---

### `E = 26` — `PAL_ROTATE`: Rotación cíclica de rango de colores (agua, lava, neón)

**Introducción técnica:** Desplaza circularmente en `PAL_BASE` las entradas de un subrango `[first_col .. first_col + count - 1]` mediante `LDDR` (derecha) o `LDIR` (izquierda) y, si `apply <> 0`, vuelca únicamente ese rango al VDP. Permite animar cascadas, lava, cintas transportadoras o efectos cíclicos de luz a 60 FPS sin redibujar un solo píxel de VRAM.

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 26, first_col, count, dir [, apply]
  ```  
* **Parámetros de entrada:**  
  * **`first_col` (`SCRAP+0..+1`):** primer color del ciclo (`0..15`).  
  * **`count` (`SCRAP+2..+3`):** longitud del ciclo (`2..16`, acotada a `16 - first_col`; si es `< 2` no hace nada).  
  * **`dir` (`SCRAP+4..+5`):** dirección de rotación: `0` \= hacia la derecha (el último color pasa a `first_col`), `<> 0` \= hacia la izquierda (el primero pasa al final del rango).  
  * **`apply` (`SCRAP+6..+7`, opcional):** `0` \= rota solo en `PAL_BASE`; `<> 0` \= vuelca inmediatamente el rango rotado al VDP.  
* **Retorno:** Ninguno.

---

## 6\. Bloque 4B — Split-Screen `R#19` en 2 Fases y Ajuste Fino `R#18` (`E = 27..30`)

### Arquitectura del Split-Screen v1.62 (IE1-gated en 2 fases)

El *Split-Screen* divide la pantalla de `SCREEN 5..8` en una **zona superior** (`0 .. split_y - 1`) y una **zona inferior** (`split_y .. 211`) con página VRAM (`R#2`), scroll vertical (`R#23`), sprites (`R#8` `SPD`), color de borde (`R#7`), ajuste fino (`R#18`) y registros de scroll horizontal MSX2+ (`R#25..27`) independientes. Admite tanto el esquema clásico **HUD abajo** (`flags` bit 4 \= `0`) como **HUD arriba** (`HUD_TOP`, `flags` bit 4 \= `+16`).

El *stub* residente ocupa **`253 / 256` bytes** en Página 3 (`0F560h–0F65Ch`, en `BUF`, sin interferir con `KBUF`) y funciona así:

1. **Tablas ordenadas y descriptores precalculados (`SPL_SYNC_P3_BLOCK`):** los 8 pares `(valor, registro)` de cada zona viven dentro de la página `0F5h` en el orden óptimo **`R#27, R#26, R#25, R#2, R#23, R#8, R#7, R#18`**. El driver precalcula tres descriptores de 16 bits (`L = byte bajo en 0F5h`, `H = longitud OTIR`): `P3_P1_DESC`, `P3_P2_DESC` y `P3_T_DESC`, eliminando bifurcaciones condicionales en los momentos críticos de la ISR.  
2. **En VBlank (`H.TIMI`, línea 212):** carga `P3_T_DESC` y vuelca la zona superior (`10` B desde `P3_TOP_R2` en V9938 —sin tocar nunca `R#25..27`— o `16` B desde `P3_TOP_REGS` en V9958 poniendo `R#25..27 = 0` en el HUD). A continuación programa `R#19 = (split_y - 2 + P3_TOP_R23) AND 255`, lee `S#1` para limpiar cualquier flag `FH` residual, restaura `R#15 = 0` y arma `IE1 = 1` (`R#0` bit 4).  
3. **En interrupción de línea (`H.KEYI`, en 2 fases):** comprueba `S#1` bit 0 (`FH`) sin tocar jamás `S#0` (preservando la interrupción VBlank de la BIOS). Si `FH == 1`:  
   * **Fase 1 (durante `HR == 0` de la línea previa al corte):** carga `P3_P1_DESC` y escribe únicamente el desplazamiento horizontal —**`R#18`** (2 B) en MSX2, o **`R#27 + R#26`** (4 B) en MSX2+— para que el VDP lo capture al comenzar la línea `split_y` sin dejar filas congeladas arriba.  
   * **Fase 2 (flanco exacto `HR: 0 → 1`, sin saltos condicionales):** carga `P3_P2_DESC` y dispara 4 `OUTI` desenrollados \+ `OTIR` sobre **`R#2, R#23, R#8, R#7`** (8 B en MSX2) o **`R#25, R#2, R#23, R#8, R#7`** (10 B en MSX2+). Finalmente desactiva `IE1 = 0` en `R#0` (evitando dobles disparos durante el VBlank) y restaura `R#15 = 0`.  
4. **Protección automática:** si el usuario vuelve a modo texto (`MODE 0..4`) sin llamar a `SPLIT_OFF`, el *stub* detecta `(SCRMOD) < 5`, ejecuta `SPL_P3_KILL` (`P3_ACTIVE = 0`, `IE1 = 0`, `R#25 = 0` en V9958) y devuelve el control limpiamente.  
5. **Notas de *timing* físico (Z80 vs R800):**  
   * En **MSX turbo R (R800)**, el chip S1990 añade \~8,9 µs (\~50 píxeles MSX) de espera por acceso al puerto `99h`, por lo que `R#2` y `R#23` se separan \~100 px en la línea de corte.  
   * En **Z80 (3,58 MHz)** bajo MSX-DOS 2, el trampolín de conmutación `0038h` de DOS2 \+ prólogo BIOS añade \~2,35 líneas de latencia antes de la Fase 1\.  
   * En ambos entornos, usar **`flags = 17`** (`HUD_TOP + SPD`, manteniendo `R#7` fijo en negro y dibujando el color de fondo del HUD en VRAM) junto con `split_y = 36` (para 22 filas de tiles abajo: `36 + 176 = 212` exactos) y `?&F3DB = 0` (sin clic de teclado) proporciona la imagen más estable.

---

### `E = 27` — `SPLIT_ON`: Activar Split-Screen por interrupción de línea `R#19`

**Introducción técnica:** Valida los parámetros, aplica la guarda automática de sprites en Página 1 (`SPL_CLAMP_P1`), instala el *stub* residente en `0F560h` y engancha `H.KEYI` (`0FD9Ah`) y `H.TIMI` (`0FD9Fh`) de forma idempotente (si ya estaba instalado, solo actualiza parámetros atómicamente bajo `DI`), limpia `FH`, programa `R#19` y activa `IE1`.

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 27, split_y, top_pg, top_sy, bot_pg, bot_vy, flags, hud_bg TO st%
  ```  
* **Parámetros de entrada:**  
  * **`split_y` (`SCRAP+0..+1`):** línea física de pantalla donde comienza la zona inferior (acotada a `8..203`). Con `HUD_TOP` y `22` filas de tiles 8×8 debajo (`176` px), usar **`36`** (`36 + 176 = 212`).  
  * **`top_pg` (`SCRAP+2..+3`):** página VRAM de la zona superior (`0..3` en `SC5/6`, `0..1` en `SC7/8`). En `HUD_TOP`, normalmente `1` (página del HUD).  
  * **`top_sy` (`SCRAP+4..+5`):** línea inicial VRAM (`0..255`, valor directo de `R#23`) de la zona superior. En `HUD_TOP` con HUD dibujado en `Y = 160..195` de Página 1, pasar `160`.  
  * **`bot_pg` (`SCRAP+6..+7`):** página VRAM de la zona inferior (`0..3` en `SC5/6`, `0..1` en `SC7/8`). En `HUD_TOP` con scroll en P2/P3, pasar `2`.  
  * **`bot_vy` (`SCRAP+8..+9`):** línea inicial VRAM (`0..255`) que deseas ver en la línea física `split_y` de la zona inferior. El driver calcula internamente `P3_BOT_R23 = (bot_vy - split_y) AND 255`.  
  * **`flags` (`SCRAP+10..+11`):** máscara de bits de configuración:  
    * **Bit 0 (`+1`):** oculta sprites en la zona del HUD (`R#8` bit 1 `SPD = 1`), dejando sprites visibles en la zona de juego.  
    * **Bit 1 (`+2`):** aplica `hud_bg` a `R#7` en la zona del HUD y `RG7SAV` en la zona de juego. *(Con `HUD_TOP`, se recomienda **dejar este bit a 0** para evitar el parpadeo del borde inferior.)*  
    * **Bit 2 (`+4`):** desactiva la guarda `SPL_CLAMP_P1` (permite mostrar las líneas `232..255` de Página 1 bajo tu propia responsabilidad).  
    * **Bit 3 (`+8`):** aplica `R#18` (`SET_ADJUST`) a **ambas** zonas en lugar de solo a la zona de juego (útil para efecto terremoto global).  
    * **Bit 4 (`+16` — `HUD_TOP`):** invierte los roles: la zona **superior** es el HUD fijo y la zona **inferior** es la zona de juego (donde actúan el scroll `SCROLL_INIT`/`SCROLL_SET`, `SET_ADJUST` y los sprites visibles). Valor recomendado para juegos con marcador superior: **`17`** (`16 + 1`).  
  * **`hud_bg` (`SCRAP+12..+13`):** valor de `R#7` (color de borde/fondo `0..15`, o byte 8bpp en `SC8`) usado en el HUD solo si `flags` bit 1 \= `1`.  
* **Valores de retorno (`TO`):**  
  * **`st%` (`SCRAP+0..+1`):**  
    * `0`: activado correctamente sin recortes.  
    * `1`: `bot_vy` (o `top_sy` si `HUD_TOP` sobre P1) fue recortado automáticamente por `SPL_CLAMP_P1` para no exponer las tablas de sprites de `GRX.LIB` en Página 1\.  
    * `2`: rechazado porque `SCRMOD < 5` (solo funciona en `SCREEN 5..8`).

---

### `E = 28` — `SPLIT_UPDATE`: Actualización atómica por fotograma del Split-Screen

**Introducción técnica:** Permite modificar en caliente el desplazamiento vertical superior, la página de juego (doble búfer), la altura del corte o el origen VRAM inferior sin desactivar las interrupciones ni reinstalar el *stub*. Revalida siempre `SPL_CLAMP_P1` y vuelca el bloque de control de Página 3 bajo un único `DI..EI`. *(Nota: cuando utilizas el motor unificado `SCROLL_SET`, éste actualiza automáticamente el split sin que tengas que llamar a `SPLIT_UPDATE`.)*

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 28, top_sy, game_pg, split_y, bot_vy TO st%
  ```  
* **Parámetros de entrada (pasar `-1` / `&FFFF` en cualquier argumento para mantener su valor actual):**  
  * **`top_sy` (`SCRAP+0..+1`):** nuevo `top_scroll_y` (`0..255`) o `-1`.  
  * **`game_pg` (`SCRAP+2..+3`):** nueva página VRAM de la zona de juego (`0..3` en SC5/6, `0..1` en SC7/8) o `-1`. Actualiza `SPL_CUR_TOP_PG` si el HUD está abajo (`b4 = 0`) o `SPL_CUR_BOT_PG` si `HUD_TOP` está activo (`b4 = 1`).  
  * **`split_y` (`SCRAP+4..+5`):** nueva línea de corte (`8..203`) o `-1`.  
  * **`bot_vy` (`SCRAP+6..+7`):** nueva línea inicial VRAM de la zona inferior (`0..255`) o `-1`.  
* **Valores de retorno (`TO`):**  
  * **`st%` (`SCRAP+0..+1`):** `0` \= OK; `1` \= recortado por `SPL_CLAMP_P1`.

---

### `E = 29` — `SPLIT_OFF`: Desactivar Split-Screen y restaurar hooks y VDP

**Introducción técnica:** Detiene inmediatamente el *stub* (`P3_ACTIVE = 0`) bajo `DI`, apaga `IE1` en `RG0SAV` y en VDP `R#0`, limpia cualquier `FH` pendiente restaurando `R#15 = 0`, restablece `R#2`, `R#23 = 0`, `R#8`, `R#7`, `R#18 = RG18SAV` y (en V9958) `R#25 = R#26 = R#27 = 0`, y finalmente restaura los 5 bytes originales de `H.KEYI` y `H.TIMI` (comprobando antes que siguen apuntando a nuestro *stub*).

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 29, 0
  ```  
* **Parámetros de entrada:**  
  * **`0` (dummy):** la sintaxis de `SYS` en BBC BASIC requiere al menos un argumento tras `func` cuando no hay cláusula `TO`; pasa siempre `0`.  
* **Retorno:** Ninguno.  
* **Notas técnicas:** Llama siempre a `SYS 153, 29, 0` antes de volver a `MODE 0` al terminar el programa.

---

### `E = 30` — `SET_ADJUST`: Ajuste fino hardware VDP `R#18`

**Introducción técnica:** Modifica el registro `R#18` del V9938/V9958, que desplaza toda la pantalla (o únicamente la zona de juego si el *Split-Screen* está activo) píxel a píxel en horizontal (`dx`) y vertical (`dy`). Si el *Split-Screen* está inactivo escribe `R#18` directamente al VDP; si está activo actualiza `P3_TOP_R18` (HUD abajo), `P3_BOT_R18` (`HUD_TOP`) o ambos (`flags` bit 3 \= `1`) de forma atómica bajo `DI`.

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 30, dx [, dy]
  ```  
* **Parámetros de entrada:**  
  * **`dx` (`SCRAP+0..+1`):** desplazamiento horizontal en píxeles (`-8..+7` en complemento a 2, o su nibble bajo `0..15`). Valores positivos desplazan la imagen hacia la izquierda; valores negativos hacia la derecha. Para scroll suave de 8 píxeles se recorre el rango `-3..+4` centrado.  
  * **`dy` (`SCRAP+2..+3`, opcional):** desplazamiento vertical fino (`-8..+7` o `0..15`, defecto `0`), empaquetado en los bits `7..4` de `R#18`.  
* **Retorno:** Ninguno.

---

## 7\. Bloque 5 — Input, Blitter VDP, HUD Numérico, Trig/RNG y Save (`E = 31..36`)

### 7.1. Arquitectura del Bloque 5

El Bloque 5 reúne las utilidades de alto rendimiento que todo arcade necesita en su bucle principal:

* **Entrada unificada sin sobrecarga BIOS (`INPUT_READ`):** lee el puerto de joystick elegido directamente desde los registros `R#14`/`R#15` del PSG (enforzando los bits seguros de `R#7`) y fusiona 11 teclas estándar de `NEWKEY` (`0FBE9h–0FBEDh`), devolviendo simultáneamente el estado mantenido (`cur%`) y el flanco de subida (`trig%`) para acciones de un solo pulso (saltar, disparar, pausar, cambiar de modo).  
* **Blitter VDP completo (`VDP_BLIT`):** acceso directo a los 4 comandos más útiles del motor gráfico V9938/V9958 (`HMMM`, `LMMM+TIMP`, `HMMV`, `LMMV`) sobre el espacio completo de 128 KB (`Y = 0..1023`), con auto-empaquetado de color en `HMMV` para `SCREEN 5/6/7`.  
* **Matemáticas y HUD sin punto flotante (`HUD_NUM`, `TRIG_LUT`, `RND16`):** evitan las operaciones en coma flotante del intérprete BASIC (lentas en Z80) para marcadores numéricos, trayectorias circulares/ondulatorias y generación aleatoria.

### 7.2. Silenciar el Sonido de Teclado (`CLIKSW`) y Limpiar `KEYBUF`

Cuando un programa utiliza `INPUT_READ` (`E = 31`), lee la matriz `NEWKEY` directamente sin consumir teclas de la cola de la BIOS. Sin embargo, el manejador `H.TIMI` de la BIOS MSX **continúa escaneando el teclado a 50/60 Hz**:

1. **Clic audible y *jitter* de interrupciones:** cada vez que mantienes pulsada una flecha o entra la auto-repetición, la BIOS dispara el sonido *key-click* a través del PPI (`port AAh`) ejecutando un bucle de retardo bajo **`DI`**. Además de resultar molesto sobre la música o SFX del juego, ese `DI` retrasa las interrupciones de línea `R#19` y provoca *jitter* visible en el *Split-Screen* en modo Z80.  
2. **Teclas fantasma al salir al *prompt*:** las pulsaciones no leídas se acumulan en el búfer circular `KEYBUF` (`PUTPNT` en `&F3F8`, `GETPNT` en `&F3FA`), volcándose de golpe sobre la línea de comandos de BBC BASIC al finalizar el juego.

**Patrón recomendado en todo programa BBC BASIC que use `INPUT_READ`:**

```basic
REM 1. Al iniciar el bucle de juego: desactivar el clic de teclado (CLIKSW = &F3DB)
?&F3DB = 0

REM 2. ... bucle principal con SYS 153, 31, 0 TO cur%, trig% ...

REM 3. Al salir del juego: apagar split, reactivar clic y vaciar KEYBUF (GETPNT = PUTPNT)
SYS 153, 29, 0 : ?&F3DB = 1 : ?&F3FA = ?&F3F8 : MODE 0 : ON
```

&nbsp;

* `?&F3DB = 0`: pone a cero la variable de sistema `CLIKSW`, desactivando por completo tanto el sonido como el bucle de retardo `DI` del clic de teclado.  
* `?&F3FA = ?&F3F8`: iguala el puntero de lectura (`GETPNT`) al de escritura (`PUTPNT`), vaciando `KEYBUF` al instante.

---

### `E = 31` — `INPUT_READ`: Lectura unificada de Joystick \+ Teclado con flanco

**Introducción técnica:** Lee el puerto de joystick seleccionado a través del chip PSG (`R#7` protegido, `R#15` preservando LED Kana, lectura invertida de `R#14` bits `0..5`) bajo `DI`, y si `mode` lo solicita, fusiona mediante OR lógico las 11 teclas definidas en `IR_KEY_TAB` leyendo la matriz `NEWKEY` (`FBE9h–FBEDh`). Calcula finalmente el flanco de subida `trig = cur AND (NOT prev)` manteniendo un byte `INP_PREV` independiente para Jugador 1 (`mode` par) y Jugador 2 (`mode` impar).

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 31, mode TO cur%, trig%
  ```  
* **Parámetros de entrada:**  
  * **`mode` (`SCRAP+0..+1`, opcional):** máscara `0..3` (`AND 03h`):  
    * `0`: **Teclado \+ Joystick 1** (defecto para 1 jugador).  
    * `1`: **Teclado \+ Joystick 2**.  
    * `2`: **Solo Joystick 1** (ideal para 2 jugadores simultáneos: J1 con `mode = 2`, J2 con `mode = 3` o teclado).  
    * `3`: **Solo Joystick 2**.  
* **Valores de retorno (`TO`):**  
  * **`cur%` (`SCRAP+0..+1`):** máscara de bits (`0..255`) con los controles actualmente pulsados.  
  * **`trig%` (`SCRAP+2..+3`):** máscara de bits (`0..255`) con los controles que acaban de pasar de `0` a `1` respecto a la llamada anterior de ese mismo puerto (`0` o `1`).

| Bit | Máscara (`AND`) | Dirección / Acción | Teclas mapeadas (`NEWKEY`) | Joystick (PSG `R#14`) |
| :---: | :---: | :---- | :---- | :---- |
| **0** | `1` | Arriba | Cursor ↑ (`FBEDh` b5) | Pin 1 (Up) |
| **1** | `2` | Abajo | Cursor ↓ (`FBEDh` b6) | Pin 2 (Down) |
| **2** | `4` | Izquierda | Cursor ← (`FBEDh` b4) | Pin 3 (Left) |
| **3** | `8` | Derecha | Cursor → (`FBEDh` b7) | Pin 4 (Right) |
| **4** | `16` | Fuego A / Saltar | `SPACE` (`FBEDh` b0) o `Z` (`FBEAh` b7) | Botón A (Pin 6\) |
| **5** | `32` | Fuego B / Especial | `X` (`FBEAh` b5) o `GRAPH` (`FBEBh` b2) | Botón B (Pin 7\) |
| **6** | `64` | Pausa | `P` (`FBE9h` b5) o `F1` (`FBEBh` b5) | — |
| **7** | `128` | Salir (`ESC`) | `ESC` (`FBECh` b2) | — |

---

### `E = 32` — `VDP_BLIT`: Blitter VDP directo en coordenadas físicas (4 páginas VRAM)

**Introducción técnica:** Expone directamente el procesador de comandos del V9938/V9958 (`R#32..R#46` vía registro indirecto `R#17 = 32` y puerto `9Bh`) en coordenadas físicas de píxel sobre los 128 KB completos de VRAM (`Y = 0..1023`, donde `página = Y DIV 256`). Protege automáticamente frente a dimensiones nulas (`w = 0` o `h = 0`, que el hardware interpretaría como 512/1024 píxeles) y auto-empaqueta el color en `HMMV` para modos de 4 bpp y 2 bpp.

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 32, sx_o_col, sy, dx, dy, w, h, op
  ```  
* **Parámetros de entrada:**  
  * **`sx_o_col` (`SCRAP+0..+1`):**  
    * Si `op = 0` o `1`: coordenada horizontal origen `SX` (`0..511`).  
    * Si `op = 2` (`HMMV`): color de relleno. En `SC5/SC7` (4 bpp), si pasas `0..15` se auto-empaqueta a `(c << 4) | c` (dos píxeles por byte); si pasas `>= 16` se envía el byte literal (trama de dos colores). En `SC6` (2 bpp), `0..3` se replica 4 veces (`c * &55`). En `SC8`, byte directo `0..255`.  
    * Si `op = 3` (`LMMV`): índice de color lógico directo (`0..15` en SC5/7, `0..3` en SC6, `0..255` en SC8).  
  * **`sy` (`SCRAP+2..+3`):** coordenada vertical origen `SY` (`0..1023`, ignorada en `op = 2/3`). Ejemplo: `Y = 0` en Página 1 es `256`; en Página 2 es `512`; en Página 3 es `768`.  
  * **`dx` (`SCRAP+4..+5`):** coordenada horizontal destino `DX` (`0..511`).  
  * **`dy` (`SCRAP+6..+7`):** coordenada vertical destino `DY` (`0..1023`).  
  * **`w` (`SCRAP+8..+9`):** ancho del rectángulo en píxeles (`1..512`; `0` aborta sin ejecutar). En `HMMM`/`HMMV`, `dx` y `w` deben ser múltiplos de 2 px en `SC5/7` (o de 4 px en `SC6`).  
  * **`h` (`SCRAP+10..+11`):** alto del rectángulo en píxeles (`1..1024`; `0` aborta sin ejecutar).  
  * **`op` (`SCRAP+12..+13`):** operación VDP (`0..3`; valores `>= 4` se ignoran):  
    * `0` — **`HMMM` (`D0h`):** copia opaca VRAM → VRAM de máxima velocidad (por bytes).  
    * `1` — **`LMMM + TIMP` (`98h`):** copia lógica VRAM → VRAM píxel a píxel con **color 0 transparente** (ideal para *software sprites*, jefes finales gigantes o objetos con transparencia sobre el fondo).  
    * `2` — **`HMMV` (`C0h`):** relleno sólido rectangular de máxima velocidad (ideal para borrar zonas o pintar barras de energía).  
    * `3` — **`LMMV` (`80h`):** relleno sólido lógico píxel a píxel exacto (sin requisito de alineación a 2/4 px).  
* **Retorno:** Ninguno.  
* **Notas técnicas:** Solo opera en `SCREEN 5..8` (en `SCRMOD < 5` retorna sin hacer nada). Espera `WAIT_VDP_READY` antes de lanzar el comando, pero retorna inmediatamente mientras el VDP ejecuta la transferencia en paralelo.

---

### `E = 33` — `HUD_NUM`: Impresión rápida de marcadores numéricos en HUD

**Introducción técnica:** Convierte un entero sin signo de 16 bits (`0..65535`) a 5 dígitos decimales mediante restas sucesivas de potencias de 10 (`10000, 1000, 100, 10, 1`) en `HUD_DIGITS` (superpuesto sobre `PAL_WORK`), extrae los `digits` menos significativos (con ceros a la izquierda) y estampa los tiles `base_tile + d` de izquierda a derecha usando `HMMM` de 8×8 (`SC5..8`, desde `MAP_ATLAS_PG` hacia `dst_pg`) o escritura `OUT` directa a Name Table `1800h` (`SC2/4`, con recorte al borde derecho en columna 31). Preserva intactos `MAP_DEST_PG` y `MAP_TILE_SZ`.

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 33, val, tx, ty, digits, base_tile [, dst_pg]
  ```  
* **Parámetros de entrada:**  
  * **`val` (`SCRAP+0..+1`):** entero sin signo (`0..65535`) a mostrar.  
  * **`tx` (`SCRAP+2..+3`):** columna inicial en tiles de 8×8 (`0..31` en 256 px, `0..63` en 512 px).  
  * **`ty` (`SCRAP+4..+5`):** fila destino en tiles de 8×8 (`0..31` en `SC5..8`, `0..23` en `SC2/4`). Ejemplo: con HUD en `Y = 160..195` de Página 1, la fila `21` corresponde a `Y = 168..175` (segundo bloque dentro del marco).  
  * **`digits` (`SCRAP+6..+7`):** número de dígitos a estampar (`1..5`; si es `0` o `>= 6`, usa `5`). Se muestran con ceros a la izquierda (ej. `val = 42, digits = 5` → `"00042"`).  
  * **`base_tile` (`SCRAP+8..+9`):** identificador del tile correspondiente al dígito `'0'` (`0..246`; los dígitos `'0'..'9'` deben ocupar los 10 tiles consecutivos `base_tile .. base_tile+9` en el atlas, por ejemplo `32..41` en `SC5` o `48..57` ASCII en `SC2/4`).  
  * **`dst_pg` (`SCRAP+10..+11`, opcional):** página VRAM destino en `SCREEN 5..8` (`0..3`, defecto `0`). Con HUD en Página 1, pasa **`1`**.  
* **Retorno:** Ninguno.  
* **Recomendación:** En bucles de 60 FPS, guarda el valor anterior en una variable BASIC y llama a `HUD_NUM` únicamente cuando cambie (`IF score% <> old_score% THEN ...`).

---

### `E = 34` — `TRIG_LUT`: Tabla trigonométrica entera (Seno y Coseno)

**Introducción técnica:** Calcula `sin(angle)` y `cos(angle)` en aritmética entera de 16 bits con signo usando una tabla compacta de cuarto de onda (`SIN_QTR_LUT`, 65 bytes para `0..64` → `0..127`), simetría de cuadrantes (`128 - q`) y extensión de signo a 16 bits, aprovechando la identidad `cos(a) = sin((a + 64) AND 255)`. Es órdenes de magnitud más rápida que `SIN()`/`COS()` en coma flotante de BBC BASIC.

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 34, angle TO sin%, cos%
  ```  
* **Parámetros de entrada:**  
  * **`angle` (`SCRAP+0..+1`):** ángulo binario de 8 bits (`0..255`, donde `256` equivale a `360°`, `64` \= `90°`, `128` \= `180°`, `192` \= `270°`; solo se usa el byte bajo, por lo que gira continuamente sin necesidad de `MOD 256`).  
* **Valores de retorno (`TO`):**  
  * **`sin%` (`SCRAP+0..+1`):** `round(127 * sin(angle * 2π / 256))`, entero con signo en **`-127..+127`**.  
  * **`cos%` (`SCRAP+2..+3`):** `round(127 * cos(angle * 2π / 256))`, entero con signo en **`-127..+127`**.  
* **Uso práctico (órbita o disparo radial de radio `R`):** `dx% = (cos% * R) DIV 128 : dy% = (sin% * R) DIV 128`.

---

### `E = 35` — `RND16`: Generador pseudoaleatorio Xorshift de 16 bits

**Introducción técnica:** Implementa el generador Xorshift16 de George Marsaglia con la terna de desplazamientos `(7, 9, 8)` (`x ^= x<<7; x ^= x>>9; x ^= x<<8`), que recorre un ciclo máximo exacto de **65.535 valores no nulos** (`1..65535`) con excelente distribución estadística en apenas \~20 instrucciones Z80.

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 35, seed TO val%
  ```  
* **Parámetros de entrada:**  
  * **`seed` (`SCRAP+0..+1`, opcional):** `0` \= continúa la secuencia desde la semilla interna (`RNG_SEED`, inicializada a `&ACE1`); cualquier valor `<> 0` sustituye la semilla (útil para niveles reproducibles o para inicializar con `jiffy%` de `GAME_VSYNC`).  
* **Valores de retorno (`TO`):**  
  * **`val%` (`SCRAP+0..+1`):** entero pseudoaleatorio de 16 bits (`1..65535` sin signo; en BBC BASIC, ten en cuenta que las variables `%` son con signo de 32 bits pero `SYS` devuelve palabras de 16 bits sin extensión de signo en `0..65535`, por lo que `val% MOD N` o `val% AND 7` funcionan directamente).

---

### `E = 36` — `DISK_SAVE_MEM`: Guardar RAM o buffer interno a disco MSX-DOS 2

**Introducción técnica:** Crea (o sobrescribe si ya existe) un archivo binario en disco mediante `DOS_CREATE` (`44h`, atributos normales) y vuelca `length` bytes desde `src_addr` hacia el archivo mediante `DOS_WRITE` (`49h`) en bloques de 128 bytes pasando por `DMA_BUF` (`0080h`), garantizando seguridad total incluso cuando `src_addr` reside en Página 1 (`INTERNAL_MAP_BUF`). Ideal para guardar tablas de récords (*high scores*), partidas guardadas o mapas creados con un editor de niveles en BBC BASIC.

* **Sintaxis BBC BASIC:**  
  ```basic
  $&80 = "HISCORE.DAT"
  SYS 153, 36, name_addr, src_addr, length TO err%, bytes_written%
  ```  
* **Parámetros de entrada:**  
  * **`name_addr` (`SCRAP+0..+1`):** dirección de la ruta en P0/P2/P3, o **`0`** para usar `$&80`.  
  * **`src_addr` (`SCRAP+2..+3`):** dirección origen en RAM (P0/P1/P2/P3), o **`0`** para volcar desde **`INTERNAL_MAP_BUF`** (8 KB).  
  * **`length` (`SCRAP+4..+5`):** número de bytes a escribir (`0..65535`).  
* **Valores de retorno (`TO`):**  
  * **`err%` (`SCRAP+0..+1`):** `0` \= guardado correcto; distinto de `0` \= código de error MSX-DOS 2 (ej. disco lleno o protegido).  
  * **`bytes_written%` (`SCRAP+2..+3`):** total de bytes confirmados por DOS2.

---

## 8\. Bloque 5B — Motor Unificado de 3 Scrolls (`E = 37..38`)

### Arquitectura del Motor de 3 Scrolls (v1.62)

El Bloque 5B abstrae por completo la complejidad del desplazamiento suave 2D (8 direcciones) en MSX2 y MSX2+ detrás de una única pareja de coordenadas absolutas de cámara en píxeles `(cam_x, cam_y)`. Detecta automáticamente si existe *Split-Screen* activo (`HUD_TOP` o HUD abajo) y sincroniza todos los registros VDP en un único bloque atómico `DI..EI`:

1. **Scroll Vertical Hardware (`R#23` circular, `SCREEN 5..8`):**  
   * Usa `SCR_DRAW_ROWS = min(SCR_ROWS + 1, MAP_H)` para mantener siempre pre-pintada una fila extra por debajo del borde inferior visible.  
   * Al cruzar cada múltiplo de 8 píxeles en `Y` (`SCR_DELTA_STEP` devuelve `+1` o `-1`), estampa únicamente la **única fila entrante** (32 tiles en `SC5/8`) sin tocar el resto de la pantalla.  
2. **Scroll Horizontal MSX2 (`h_mode = 0` — `R#18` \+ Pre-Blit Troceado `HMMM`):**  
   * Aprovecha el registro de ajuste fino `R#18` (`dx = (cam_x AND 7) - 3`, rango `-3..+4`) para desplazar 1 píxel/cuadro con coste cero de VDP, alternando entre dos páginas VRAM (`page_a ↔ page_b`).  
   * **Pre-blit incremental (`SCR_PREP_SLICE`):** en lugar de copiar toda la pantalla de golpe al cruzar el múltiplo de 8 píxeles (lo que provocaría un tirón visible), mientras la cámara recorre los 8 subpíxeles de un tile va preparando la página oculta `SCR_BAK_PG` en pequeñas franjas de **4 filas/cuadro** (si `|dx| <= 1`) o **6 filas/cuadro** (si `|dx| >= 2`): desplaza la franja ±8 píxeles desde `SCR_VIS_PG` con un único `HMMM` (dividido en 2 si cruza el borde circular `Y = 256`) y estampa los 4 o 6 tiles entrantes del borde derecho/izquierdo.  
   * Al cruzar el límite de 8 píxeles, la página oculta ya está prácticamente terminada: solo concluye las filas pendientes (0 si ya acabó), espera `WAIT_VDP_READY` y conmuta `SCR_VIS_PG ↔ SCR_BAK_PG` en el mismo `DI` que actualiza `R#18`.  
3. **Scroll Horizontal MSX2+ V9958 (`h_mode = 1` auto / `2` forzado — Toro de 2 páginas `R#25..27`):**  
   * En hardware V9958 (auto-detectado en `GAME_INIT` vía `S#1` ID \= 2), utiliza el scroll horizontal hardware nativo sobre un par contiguo de páginas (`P0+P1` con `R#2 = 3Fh`, o `P2+P3` con `R#2 = 7Fh` —el V9958 exige `R#2` bit 5 \= `1` con `SP2 = 1`).  
   * Activa `R#25 = 03h` (`SP2` bit 0 \+ máscara izquierda de 8 px `MSK` bit 1\) y programa `R#26` (scroll grueso de 8 px) y `R#27` (scroll fino de 0..7 px). Durante 7 de cada 8 píxeles **no ejecuta ningún comando `HMMM`**, y al cruzar el múltiplo de 8 píxeles solo estampa **1 única columna** en la página correspondiente del toro.  
   * **Compensación de máscara `MSK` (`-8` unidades):** el motor desplaza automáticamente el origen en `-8` unidades (`0FFF8h`), pre-pinta la columna `tx - 1` oculta bajo la máscara izquierda y calcula `SCR_MAX_X` sobre `SCR_COLS - 1` (**31 tiles \= 248 píxeles visibles** en `X = 8..255`). Así, en `cam_x = 0` la columna `0` del mapa (por ejemplo el muro izquierdo) aparece íntegra en `X = 8..15` sin quedar tapada por la máscara negra `MSK`.  
   * Con `h_mode = 1` (automático), si el juego corre en un MSX2 estándar (V9938), el motor hace *fallback* transparente a `h_mode = 0` y devuelve `active_h_mode% = 0`.  
4. **Modos tile nativos (`SCREEN 2` / `SCREEN 4`):** ignora `h_mode` y redibuja la Name Table directa cuando cambia la coordenada de tile `(tx, ty)`.

---

### `E = 37` — `SCROLL_INIT`: Inicialización de la cámara 2D y pintado inicial

**Introducción técnica:** Resuelve el modo horizontal efectivo (`0` \= MSX2, `1` \= MSX2+ V9958), asigna las páginas VRAM de trabajo, calcula los límites máximos de cámara `SCR_MAX_X` y `SCR_MAX_Y` a partir de `MAP_W`/`MAP_H`, acota `(cam_x, cam_y)`, limpia cualquier pre-blit pendiente, dibuja la ventana inicial completa en VRAM, marca `SCR_ACTIVE = 1` y vuelca el estado inicial al hardware (y al bloque del *Split-Screen* si está activo). Puede invocarse también en caliente durante la partida para conmutar entre MSX2 (`h_mode = 0`) y MSX2+ (`h_mode = 1`) manteniendo la posición de cámara.

* **Sintaxis BBC BASIC:**  
  ```basic
  SYS 153, 37, page_a, page_b, view_rows, cam_x, cam_y [, h_mode] TO cam_x%, cam_y%, active_h_mode%
  ```  
* **Parámetros de entrada:**  
  * **`page_a` (`SCRAP+0..+1`):** primera página VRAM del área de juego (`0..3` en SC5/6, `0..1` en SC7/8).  
    * En MSX2 (`h_mode = 0`): página visible inicial (ej. `2`).  
    * En MSX2+ (`h_mode = 1/2`): selecciona el par contiguo mediante `page_a AND 2` (`0` o `1` → par `P0+P1`; `2` o `3` → par `P2+P3`). En `SC7/8` usa siempre `P0+P1`.  
  * **`page_b` (`SCRAP+2..+3`):** segunda página VRAM para el doble búfer del pre-blit en MSX2 (ej. `3`, debe ser distinta de `page_a` y distinta de la página del HUD/atlas). Ignorada en MSX2+ (donde el par siempre es `page_a` y `page_a + 1`).  
  * **`view_rows` (`SCRAP+4..+5`):** altura visible de la zona de scroll en filas de tiles de 8×8 (`1..26` en SC5..8, `1..24` en SC2/4; `0` \= máximo del modo). Con `HUD_TOP` de 36 líneas en `SCREEN 5`, pasar **`22`** (`22 × 8 = 176` px; `36 + 176 = 212` exactos).  
  * **`cam_x` (`SCRAP+6..+7`):** coordenada horizontal inicial de la cámara en píxeles del mundo (`0 .. SCR_MAX_X`, acotada automáticamente si es negativa o excede el límite).  
  * **`cam_y` (`SCRAP+8..+9`):** coordenada vertical inicial de la cámara en píxeles del mundo (`0 .. SCR_MAX_Y`, acotada automáticamente).  
  * **`h_mode` (`SCRAP+10..+11`, opcional):** modo de scroll horizontal:  
    * `0`: **MSX2** (`R#18` \+ doble búfer \+ pre-blit troceado `HMMM`). Funciona en todos los MSX2, MSX2+ y turbo R.  
    * `1`: **MSX2+ automático** (usa V9958 `R#25..27` si se detectó V9958 en `GAME_INIT`; si es V9938 hace *fallback* transparente a `0`).  
    * `2`: **MSX2+ forzado** (usa V9958 `R#25..27` sin consultar `VDP_IS_V9958`).  
* **Valores de retorno (`TO`):**  
  * **`cam_x%` (`SCRAP+0..+1`):** coordenada X efectiva tras el recorte `[0 .. SCR_MAX_X]`.  
  * **`cam_y%` (`SCRAP+2..+3`):** coordenada Y efectiva tras el recorte `[0 .. SCR_MAX_Y]`.  
  * **`active_h_mode%` (`SCRAP+4..+5`):** modo horizontal realmente activado (`0` \= MSX2, `1` \= MSX2+ V9958).  
* **Requisitos previos:** Haber llamado antes a `GAME_INIT` (`E = 1`) y `MAP_CONFIG` (`E = 9`, con `tile_sz = 0`, tiles de 8×8). Si usas *Split-Screen*, activa `SPLIT_ON` (`E = 27`) antes de `SCROLL_INIT`.

---

### `E = 38` — `SCROLL_SET`: Actualizar cámara 2D en cada fotograma

**Introducción técnica:** Acota `(cam_x, cam_y)` a los límites del mapa, calcula las nuevas coordenadas de tile (`>> 3`), compara el desplazamiento con `SCR_DELTA_STEP` (`0` mismo tile, `1` paso `+1`, `2` paso `-1`, `3` salto grande → repintado completo) y ejecuta únicamente el trabajo mínimo necesario:

* En **MSX2 (`h_mode = 0`):** actualiza 1 fila horizontal si cambió `ty` (invalidando pre-blit previo), adelanta 4 o 6 filas de pre-blit en `SCR_BAK_PG` mientras `tx` no cambia, o concluye el pre-blit y permuta `SCR_VIS_PG ↔ SCR_BAK_PG` al cruzar el tile en `X`.

* En **MSX2+ (`h_mode = 1`):** estampa 1 fila (34 tiles en ambos lados del toro) si cambió `ty`, y 1 columna vertical (`new_tx + SCR_COLS + 1` hacia la derecha, o `new_tx - 1` oculta bajo `MSK` hacia la izquierda) si cambió `tx`.

* Al final invoca `SCR_APPLY_HW`, que actualiza todos los registros VDP (`R#18`, `R#2`, `R#23`, `R#25..27`) —o el bloque residente en Página 3 si hay split activo— bajo un único `DI..EI`.

* **Sintaxis BBC BASIC:**

  ```basic

  SYS 153, 38, cam_x, cam_y TO cam_x%, cam_y%

  ```

* **Parámetros de entrada:**

  * **`cam_x` (`SCRAP+0..+1`):** nueva posición horizontal deseada de la cámara en píxeles (16 bits con signo; valores `< 0` se fijan a `0`, valores `> SCR_MAX_X` se fijan a `SCR_MAX_X`).  
  * **`cam_y` (`SCRAP+2..+3`):** nueva posición vertical deseada en píxeles (acotada a `[0 .. SCR_MAX_Y]`).  
* **Valores de retorno (`TO`):**

  * **`cam_x%` (`SCRAP+0..+1`):** posición X real aplicada tras el recorte (asígnala de vuelta a tu variable de cámara para evitar que se acumulen valores fuera de borde).  
  * **`cam_y%` (`SCRAP+2..+3`):** posición Y real aplicada tras el recorte.  
* **Orden óptimo en el bucle principal BASIC:**

  1. `SYS 153, 31, 0 TO cur%, trig%` (leer mando/teclado).  
  2. Actualizar lógica y `(cx%, cy%)`.  
  3. `SYS 153, 38, cx%, cy% TO cx%, cy%` (preparar VRAM y registros de scroll).  
  4. `SYS 153, 2, 1, 0` (esperar VBlank; o `1` en el último parámetro si usas sprites).  
  5. Actualizar `HUD_NUM` (`E = 33`) **solo si cambió algún contador**.

---

## 9\. Programas de Prueba Completos en BBC BASIC

### Test 1 — Rotación de 16 sprites en la misma línea \+ VSYNC (Bloque 1\)

Verifica el motor `SHADOW_SAT`/`SHADOW_SCT` con `rot_mode = 2` (rotación sincronizada de SAT y SCT) colocando 16 sprites de 16×16 en la misma línea horizontal `Y = 100` (el doble del límite hardware del V9938) con colores distintos:

```basic
  10 MODE 5 : OFF : G% = 153
  20 SYS G%, 1, 16, 2 TO ver%, m%, cnt%
  30 VDU 23, 27, 7, 2, 0,0,0,0,0,0 : REM Sprites 16x16
  40 VDU 23, 27, 10, 0, 0,0,0,0,0,0 : REM Definir patron 0 (32 bytes = 4 x 8B)
  50 FOR b% = 0 TO 3
  60   VDU 23, 28, &FF,&81,&BD,&A5,&A5,&BD,&81,&FF
  70 NEXT b%
  80 FOR i% = 0 TO 15
  90   SYS G%, 3, i% * 15 + 8, 100, 0, (i% MOD 14) + 2
 100 NEXT i%
 110 ?&F3DB = 0
 120 REPEAT
 130   SYS G%, 31, 0 TO cur%, trig%
 140   SYS G%, 2, 1, 1 TO dt%, jf%
 150 UNTIL (cur% AND 128) <> 0
 160 ?&F3DB = 1 : ?&F3FA = ?&F3F8 : MODE 0 : ON
```

&nbsp;

---

### Test 2 — Tilemap Interno \+ Colisiones `COL_SPR_MAP` \+ `VDP_BLIT` \+ `TRIG_LUT` / `RND16` (Bloques 2, 3 y 5\)

Verifica `MAP_CONFIG` sobre el buffer interno (`0`), `MAP_FILL`, `MAP_SET_TILE`, `COL_SPR_MAP`, `VDP_BLIT` (`HMMV`), `TRIG_LUT` y `RND16`:

```basic
  10 MODE 5 : OFF : G% = 153
  20 SYS G%, 1, 32, 1 TO ver%, m%, cnt%
  30 REM --- Crear tiles 0 (fondo) y 128 (muro solido) en Atlas Page 1 ---
  40 SYS G%, 32, 1, 0, 0, 256, 8, 8, 2     : REM Tile 0: negro (HMMV en P1 Y=0)
  50 SYS G%, 32, 6, 0, 0, 288, 8, 8, 2     : REM Tile 128 (fila 4 col 0 -> Y=32+256=288): rojo
  60 SYS G%, 9, 0, 32, 26, 0, 1, 0, 128    : REM Mapa 32x26 en buffer interno, solid_thr=128
  70 SYS G%, 16, 0                         : REM Rellenar con tile 0
  80 FOR x% = 0 TO 31 : SYS G%, 12, x%, 0, 128, 0 : SYS G%, 12, x%, 25, 128, 0 : NEXT x%
  90 FOR y% = 0 TO 25 : SYS G%, 12, 0, y%, 128, 0 : SYS G%, 12, 31, y%, 128, 0 : NEXT y%
 100 SYS G%, 10, 0, 0, 0, 0, 32, 26        : REM Dibujar mapa en Page 0
 110 px% = 120 : py% = 100 : a% = 0 : ?&F3DB = 0
 120 REPEAT
 130   SYS G%, 31, 0 TO cur%, trig%
 140   nx% = px% : ny% = py%
 150   IF (cur% AND 1) THEN ny% = ny% - 2
 160   IF (cur% AND 2) THEN ny% = ny% + 2
 170   IF (cur% AND 4) THEN nx% = nx% - 2
 180   IF (cur% AND 8) THEN nx% = nx% + 2
 190   SYS G%, 14, nx%, ny%, 8, 8 TO mask%, tid%
 200   IF mask% = 0 THEN SYS G%, 32, 1, 0, px%, py%, 8, 8, 2 : px% = nx% : py% = ny%
 210   SYS G%, 32, 15, 0, px%, py%, 8, 8, 2
 220   SYS G%, 34, a% TO sn%, cs% : a% = (a% + 4) AND 255
 230   SYS G%, 2, 1, 0
 240 UNTIL (cur% AND 128) <> 0
 250 ?&F3DB = 1 : ?&F3FA = ?&F3F8 : MODE 0 : ON
```

&nbsp;

---

### Test 3 — Demo Integrada: Scroll 2D Unificado MSX2 / MSX2+ en Caliente \+ `HUD_TOP` \+ `INPUT_READ` \+ `HUD_NUM` \+ Silencio de Teclado (Bloques 4, 5 y 5B)

Programa completo verificado en `SCREEN 5` con mapa de `64×48` tiles (`512×384` píxeles) en `INTERNAL_MAP_BUF`, marcador superior fijo (`Y = 0..35` en Página 1 con borde exterior negro estable `flags = 17`), área de scroll de `22` filas exactas (`Y = 36..211` sobre Páginas 2 y 3), contadores en vivo `cx%`, `cy%` y modo activo (`0` \= MSX2, `1` \= MSX2+), conmutación en caliente pulsando **Espacio**, fade de entrada y silencio completo de clic de teclado:

```basic
  10 MODE 5 : OFF : G% = 153
  20 SYS G%, 1, 32, 1 TO ver%, m%, cnt%
  30 SYS G%, 24, 2, 0, 0, 0 : SYS G%, 25, 0, 0, 16, 0 : REM Paleta a negro antes de dibujar
  40 REM --- Page 1: tiles 8x8 (Y=0..7), digitos 0..9 (Y=8..15) y HUD (Y=160..195) ---
  50 VDU 23, 31, 8, 1, 0, 0, 0, 0, 0, 0 : CLG
  60 GCOL 0, 4  : RECTANGLE FILL 0, 1023, 39, 39
  70 GCOL 0, 15 : PLOT 69, 15, 1040
  80 GCOL 0, 12 : RECTANGLE FILL 40, 1023, 39, 39
  90 GCOL 0, 3  : RECTANGLE 40, 1020, 39, 39
 100 GCOL 0, 6  : RECTANGLE FILL 80, 1023, 39, 39
 110 GCOL 0, 10 : RECTANGLE 80, 1020, 39, 39
 120 GCOL 0, 14 : RECTANGLE FILL 120, 1023, 39, 39
 130 FOR d% = 0 TO 9
 140   READ b0%,b1%,b2%,b3%,b4%,b5%,b6%,b7%
 150   VDU 23, 32 + d%, b0%,b1%,b2%,b3%,b4%,b5%,b6%,b7%
 160   VDU 23, 30, &FC,&FC,&BC,&BC,&FC,&FC,&BC,&BC
 170 NEXT d%
 180 GCOL 0, 12 : RECTANGLE FILL 0, 75, 1280, 180
 190 GCOL 0, 15 : RECTANGLE 20, 95, 1239, 145
 200 VDU 23, 31, 8, 0, 0, 0, 0, 0, 0, 0
 210 REM --- Mapa 64x48 (512x384 px) en buffer interno (map_addr = 0) ---
 220 SYS G%, 9, 0, 64, 48, 0, 1, 0, 128
 230 SYS G%, 16, 0
 240 FOR x% = 0 TO 63
 250   SYS G%, 12, x%, 0, 2, 0 : SYS G%, 12, x%, 47, 2, 0
 260   IF (x% MOD 6) = 0 THEN FOR y% = 2 TO 45 STEP 4 : SYS G%, 12, x%, y%, 3, 0 : NEXT y%
 270   IF (x% MOD 4) = 2 THEN SYS G%, 12, x%, (x% MOD 40) + 4, 1, 0
 280 NEXT x%
 290 FOR y% = 0 TO 47 : SYS G%, 12, 0, y%, 2, 0 : SYS G%, 12, 63, y%, 2, 0 : NEXT y%
 300 REM --- Split HUD_TOP en Y=36 (flags=17: HUD_TOP+SPD, borde negro fijo) ---
 310 SYS G%, 27, 36, 1, 160, 2, 0, 17, 12 TO st%
 320 REM --- Silenciar clic de teclado (CLIKSW=&F3DB) y arrancar en MSX2 (hm%=0) ---
 330 ?&F3DB = 0 : hm% = 0 : cx% = 0 : cy% = 0 : ox% = -1 : oy% = -1 : oa% = -1
 340 SYS G%, 37, 2, 3, 22, cx%, cy%, hm% TO cx%, cy%, act%
 345 SYS G%, 25, 7, 0, 16, 2 : REM Fade-in suave a brillo normal (7)
 350 REPEAT
 360   SYS G%, 31, 0 TO cur%, trig%
 370   IF (trig% AND 16) THEN hm% = 1 - hm% : SYS G%, 37, 2, 3, 22, cx%, cy%, hm% TO cx%, cy%, act%
 380   IF (cur% AND 1) THEN cy% = cy% - 1
 390   IF (cur% AND 2) THEN cy% = cy% + 1
 400   IF (cur% AND 4) THEN cx% = cx% - 1
 410   IF (cur% AND 8) THEN cx% = cx% + 1
 420   SYS G%, 38, cx%, cy% TO cx%, cy%
 430   SYS G%, 2, 1, 0
 440   IF cx% <> ox% THEN SYS G%, 33, cx%, 4, 21, 3, 32, 1 : ox% = cx%
 450   IF cy% <> oy% THEN SYS G%, 33, cy%, 12, 21, 3, 32, 1 : oy% = cy%
 460   IF act% <> oa% THEN SYS G%, 33, act%, 22, 21, 1, 32, 1 : oa% = act%
 470 UNTIL (cur% AND 128) <> 0
 480 SYS G%, 25, 0, 0, 16, 2 : SYS G%, 29, 0 : ?&F3DB = 1 : ?&F3FA = ?&F3F8 : MODE 0 : ON
 490 DATA &3C,&66,&6E,&76,&66,&66,&3C,&00,&18,&38,&18,&18,&18,&18,&7E,&00
 500 DATA &3C,&66,&06,&1C,&30,&60,&7E,&00,&3C,&66,&06,&1C,&06,&66,&3C,&00
 510 DATA &0C,&1C,&3C,&6C,&7E,&0C,&0C,&00,&7E,&60,&7C,&06,&06,&66,&3C,&00
 520 DATA &3C,&60,&7C,&66,&66,&66,&3C,&00,&7E,&06,&0C,&18,&30,&30,&30,&00
 530 DATA &3C,&66,&66,&3C,&66,&66,&3C,&00,&3C,&66,&66,&3E,&06,&0C,&38,&00
```

&nbsp;

---

## 10\. Índice de Referencia Rápida (`E = 0..38`)

| `E` | Función | Bloque | Firma BBC BASIC (`G% = 153`) |
| :---: | :---- | :---: | :---- |
| **0** | `FUNC_PRESENCE` | 1 | Estándar EXTBIO (`A = 153`, `BC = 0162h`, `"MSX AGX Engine"`) |
| **1** | `GAME_INIT` | 1 | `SYS G%, 1, max_spr, rot_mode TO ver%, scrmod%, count%` |
| **2** | `GAME_VSYNC` | 1 | `SYS G%, 2, frames, auto_flush TO delta%, jiffy%` |
| **3** | `SPR_SET` | 1 | `SYS G%, 3, id, x, y, pat [, col]` |
| **4** | `SPR_HIDE` | 1 | `SYS G%, 4, id` (`0..31`, o `-1` \= todos) |
| **5** | `SPR_COL_SOLID` | 1 | `SYS G%, 5, id, col` |
| **6** | `SPR_COL_LOAD` | 1 | `SYS G%, 6, id, ram_addr` |
| **7** | `SPR_FLUSH` | 1 | `SYS G%, 7, rot_step_override` |
| **8** | `SPR_CONFIG` | 1 | `SYS G%, 8, max_spr, rot_mode, rot_step` |
| **9** | `MAP_CONFIG` | 2 | `SYS G%, 9, map_addr, w, h, tile_sz [, atlas_pg, dest_pg, solid_thr]` |
| **10** | `MAP_DRAW` | 2 | `SYS G%, 10, cam_tx, cam_ty, dst_tx, dst_ty [, cols, rows]` |
| **11** | `MAP_GET_TILE` | 2 | `SYS G%, 11, tx, ty TO tile_id%, is_solid%` |
| **12** | `MAP_SET_TILE` | 2 | `SYS G%, 12, tx, ty, tile_id [, draw_flag, dst_tx, dst_ty]` |
| **13** | `COL_AABB` | 2 | `SYS G%, 13, x1, y1, w1, h1, x2, y2, w2, h2 TO hit%` |
| **14** | `COL_SPR_MAP` | 2 | `SYS G%, 14, px, py, w, h TO hit_mask%, tile_id%` |
| **15** | `COL_SPR_RANGE` | 2 | `SYS G%, 15, x, y, w, h, id0, id1, sw, sh TO hit_id%` |
| **16** | `MAP_FILL` | 3 | `SYS G%, 16, tile_id` |
| **17** | `MAP_SEEK` | 3 | `SYS G%, 17, tx, ty` |
| **18** | `MAP_WRITE` | 3 | `SYS G%, 18, count, t0 [, t1..t6]` |
| **19** | `DISK_LOAD_MAP` | 3 | `SYS G%, 19, name_addr, zx0_flag, skip_hdr TO err%, bytes%` |
| **20** | `DISK_LOAD_VRAM` | 3 | `SYS G%, 20, name_addr, vram_lo, vram_hi, skip_hdr, max_len TO err%, bytes%` |
| **21** | `ZX0_DECOMP` | 3 | `SYS G%, 21, src_addr, dst_addr TO out_bytes%` |
| **22** | `VRAM_UPLOAD` | 3 | `SYS G%, 22, src_addr, vram_lo, vram_hi, length` |
| **23** | `PAL_SET` | 4A | `SYS G%, 23, col, r, g, b [, apply]` |
| **24** | `PAL_LOAD` | 4A | `SYS G%, 24, mode, arg2, arg3 [, apply]` |
| **25** | `PAL_FADE` | 4A | `SYS G%, 25, target_lvl, first_col, count, speed` |
| **26** | `PAL_ROTATE` | 4A | `SYS G%, 26, first_col, count, dir [, apply]` |
| **27** | `SPLIT_ON` | 4B | `SYS G%, 27, split_y, top_pg, top_sy, bot_pg, bot_vy, flags, hud_bg TO st%` |
| **28** | `SPLIT_UPDATE` | 4B | `SYS G%, 28, top_sy, game_pg, split_y, bot_vy TO st%` |
| **29** | `SPLIT_OFF` | 4B | `SYS G%, 29, 0` |
| **30** | `SET_ADJUST` | 4B | `SYS G%, 30, dx [, dy]` |
| **31** | `INPUT_READ` | 5 | `SYS G%, 31, mode TO cur%, trig%` |
| **32** | `VDP_BLIT` | 5 | `SYS G%, 32, sx_o_col, sy, dx, dy, w, h, op` |
| **33** | `HUD_NUM` | 5 | `SYS G%, 33, val, tx, ty, digits, base_tile [, dst_pg]` |
| **34** | `TRIG_LUT` | 5 | `SYS G%, 34, angle TO sin%, cos%` |
| **35** | `RND16` | 5 | `SYS G%, 35, seed TO val%` |
| **36** | `DISK_SAVE_MEM` | 5 | `SYS G%, 36, name_addr, src_addr, length TO err%, bytes%` |
| **37** | `SCROLL_INIT` | 5B | `SYS G%, 37, pg_a, pg_b, view_rows, cam_x, cam_y [, h_mode] TO cx%, cy%, act%` |
| **38** | `SCROLL_SET` | 5B | `SYS G%, 38, cam_x, cam_y TO cx%, cy%` |

&nbsp;