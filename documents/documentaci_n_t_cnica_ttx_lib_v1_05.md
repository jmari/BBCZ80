# TTX.LIB v1.05 — Extensión Teletexto / Viewdata (SAA5050) para BBC BASIC (MSX-DOS 2)

`TTX.LIB` es un controlador residente (`EXTBIO`, **Device ID `154` / `&9A`**) para **BBC BASIC (Z80) v5.0 en MSX-DOS 2 / Nextor** que implementa un motor completo de **Teletexto Nivel 1 (Mullard SAA5050)** y **Viewdata/Prestel** sobre el VDP **V9938/V9958** en modo gráfico **SCREEN 7** (`512×212` / `512×424i`, 4 bpp).

---

## 1. Arquitectura General

### 1.1. Mapa de Memoria y Convivencia
* **Código y datos residentes:** Se cargan en **Página 1 (`4000h–7FFFh`)** mediante `LD TTX.LIB` (trampolín en `KBUF`, `&F41F–&F559`), consumiendo **0 bytes** del búfer de Página 3.
* **Comunicación con BBC BASIC (`SCRAP`):** Los argumentos y valores de retorno de `SYS 154, func, ... TO ...` se intercambian a través del bloque `SCRAP` en Página 0 (puntero recibido en `HL` y trasladado internamente a `DE`).
* **I/O de disco seguro (`DMA_BUF`):** Las operaciones de carga/guardado (`.TTX`/`.M7`) utilizan exclusivamente `0080h` (Página 0) como búfer de transferencia para llamadas BDOS de MSX-DOS 2, preservando `IX` e `IY`.
* **Framebuffer canónico (`TTX_BUF`):** Matriz interna de `40 × 25 = 1000` bytes en Página 1, acompañada de una caché de fila resuelta (`ROW_CACHE`, 120 bytes) y banderas de actualización sucia (`DIRTY_ROWS`) para redibujar únicamente las filas modificadas.

### 1.2. Geometría y VDP (V9938 / V9958)
* **Modo de vídeo:** **SCREEN 7 (Graphic 6)** — `512 × 212` píxeles a 16 colores (4 bpp, 2 píxeles por byte).
* **Área útil Teletexto:** `40 columnas × 25 filas` (`480 × 200` píxeles), centrada con un margen izquierdo de `16 px` (`8 bytes`) y un margen superior de `6 px`. Cada celda ocupa `12 × 8` píxeles (`6 bytes` horizontales por scanline).
* **Paleta de colores:** Colores `0..7` configurados con la paleta estándar Teletexto (Negro, Rojo, Verde, Amarillo, Azul, Magenta, Cian, Blanco) y espejados en `8..15` (`15` reservado para el sprite del cursor).
* **Cursor hardware (Sprite Mode 2):** Reside al final de la Página 1 VRAM (`SPT = 1F000h`, `SCT = 1F800h`, `SAT = 1FA00h`), evitando ensuciar el bitmap. Soporta estilo subrayado (`0`) y bloque (`1`).
* **Aceleración hardware:** Borrado de pantalla mediante `HMMV` y desplazamiento vertical (*scroll*) mediante `HMMM` cuando las filas `0..23` están limpias.

### 1.3. Modos de Vídeo Integrados (`MODE &87` y `MODE &88`)
El núcleo de BBC BASIC (`msx.asm`) enlaza directamente con `TTX.LIB` mediante dos modos nativos:

| Modo | Resolución | Parpadeo (*Flash*) | Suavizado de fuente | Uso recomendado |
| :--- | :--- | :--- | :--- | :--- |
| **`MODE &87`** | `512 × 212` progresivo | **Hardware (0% CPU):** `H.TIMI` alterna `R#2` entre Página 0 (`1Fh`, ON) y Página 1 (`3Fh`, OFF) con ciclo 3:1 (38/12 ticks). | Píxeles nítidos `5×8` escalados a `10×8` (+2 px espacio). | Juegos, editores, pantallas sin parpadeo entrelazado. |
| **`MODE &88`** | `512 × 424` entrelazado (`IL+EO`) | **Selectivo por software:** `SYS 154, 13, 255` redibuja solo las filas marcadas en `ROW_HAS_FL`. | **Redondeo diagonal SAA5050** en tiempo real combinando campos par e impar. | Navegación Viewdata/Prestel y lectura de páginas Teletexto. |

### 1.4. Motor Serial SAA5050 y Fidelidad Viewdata
* **Atributos seriales:** Al inicio de cada fila se reinician los estados (Blanco sobre Negro, Alfanumérico, Altura normal, Fijo, Contiguo, Visible). Se respetan estrictamente las reglas **Set-At** (`Steady`, `Normal Height`, `Conceal`, `Contiguous/Separated`, `Black/New Background`, `Hold Graphics`) y **Set-After** (`Alpha/Graphics Color`, `Flash`, `Double Height`, `Release Graphics`).
* **Doble altura (*Double Height*):** Si una fila contiene el código `0Dh` (`8Dh`), la fila inmediatamente inferior se renderiza como su mitad inferior y sus propios bytes se ignoran.
* **Mosaicos 6-sixel y bloque `&7F`:** Soporta mosaicos contiguos y separados, *Blast-Through Alphanumerics* (`40h..5Fh`), color negro en primer plano (`00h` / `10h`) y el bloque mosaico sólido `&7F` en modo Viewdata (sin interpretarlo como `DEL`).
* **Juegos de caracteres:**
  * `0` = **UK BBC Micro** (`£`, `←`, `½`, `→`, `↑`, `#`, `—`, `¼`, `‖`, `¾`, `÷`).
  * `1` = **Español / Catalán (ETS 300 706 Opción 5)** (`ç`, `¡`, `á`, `é`, `í`, `ó`, `ú`, `¿`, `ü`, `ñ`, `è`, `à`).

---

## 2. Instalación y Puesta en Marcha

1. **Compilar el driver (opcional, si partes del fuente):**
   ```bash
   z88dk-z80asm -b -ottx.lib extensions/ttxbios.asm
   ```
2. **Cargar en MSX-DOS 2 antes de iniciar BBC BASIC:**
   ```text
   LD TTX.LIB
   BBCBASIC
   ```
3. **Verificar presencia desde BBC BASIC:**
   ```bbcbasic
   SYS 154, 0 TO id%, ver%
   PRINT "ID="; id%; " VER=&"; ~ver%
   ```
   Debe devolver `ID=154 VER=&105`.

---

## 3. Referencia Completa de Funciones (`SYS 154, func`)

Todas las llamadas siguen el formato estándar:
```bbcbasic
SYS 154, func [, arg1 [, arg2 [, arg3]]] [TO ret1 [, ret2 [, ret3]]]
```

| `func` | Nombre interno | Parámetros de entrada | Valores de retorno (`TO`) | Descripción |
| :---: | :--- | :--- | :--- | :--- |
| **`0`** | `FUNC_PRESENCE` | *(ninguno)* | `id%`, `ver%` | Comprueba presencia del driver (`154`, `&0105`). También copia el nombre en `KFUNC` (`F87Fh`). |
| **`1`** | `FUNC_VDU_OUT` | `byte%` | *(ninguno)* | Envía un byte al motor de terminal (soporta BBC MODE 7, Viewdata `ESC` y filtro Telnet `IAC`). |
| **`2`** | `FUNC_INIT` | `mode%`, `charset%` | `ver%`, `mode%` | Inicializa SCREEN 7, paleta y cursor. `mode%`: `0`=progresivo, `1`=entrelazado. `charset%`: `0`=UK, `1`=ES. |
| **`3`** | `FUNC_EXIT` | `0` | *(ninguno)* | Desactiva entrelazado (`IL=0, EO=0`), oculta cursor y restaura `R#2=1Fh` y `R#15=0`. |
| **`4`** | `FUNC_FLUSH` | *(ninguno)* | *(ninguno)* | Renderiza en VRAM todas las filas marcadas como sucias y actualiza el cursor. |
| **`5`** | `FUNC_POKE` | `col%`, `row%`, `byte%` | *(ninguno)* | Escribe `byte%` en `TTX_BUF(col%, row%)` (`0..39`, `0..24`) y marca la fila como sucia (no hace *flush*). |
| **`6`** | `FUNC_PEEK` | `col%`, `row%` | `val%` | Lee el byte almacenado en `TTX_BUF(col%, row%)` (`0` si está fuera de rango). |
| **`7`** | `FUNC_WRITE_ROW` | `row%`, `ram_addr%` | *(ninguno)* | Copia 40 bytes desde `ram_addr%` (Pág. 0/2/3) a la fila `row%` y la marca sucia. |
| **`8`** | `FUNC_CLS` | *(ninguno)* | *(ninguno)* | Rellena `TTX_BUF` con espacios (`20h`), borra ambas páginas VRAM con `HMMV` y sitúa el cursor en `(0, 0)`. |
| **`9`** | `FUNC_LOCATE` | `col%`, `row%` | *(ninguno)* | Mueve el cursor lógico y el sprite hardware a `(col%, row%)`. |
| **`10`** | `FUNC_GET_POS` | *(ninguno)* | `col%`, `row%` | Devuelve la posición actual del cursor (`0..39`, `0..24`). |
| **`11`** | `FUNC_CURSOR` | `on_off%`, `style%` | *(ninguno)* | Controla el cursor sprite. `on_off%`: `0`=oculto, `1`=visible. `style%`: `0`=subrayado, `1`=bloque. |
| **`12`** | `FUNC_REVEAL` | `state%` | *(ninguno)* | Activa (`1`) o desactiva (`0`) la revelación de texto oculto (*Conceal*, `98h`) y refresca la pantalla. |
| **`13`** | `FUNC_FLASH_TICK` | `phase%` | `cur_phase%` | Controla el parpadeo. `phase%`: `0`=forzar ON, `1`=forzar OFF, `255`=automático por `JIFFY` (necesario en `MODE &88`). |
| **`14`** | `FUNC_LOAD_FILE` | `name_addr%`, `skip_hdr%` | `err%`, `bytes%` | Carga un archivo `.TTX`/`.M7` (hasta 1000 B) y refresca. Si `name_addr% = 0`, lee el nombre desde `$&80`. `skip_hdr%` salta cabecera inicial. |
| **`15`** | `FUNC_SAVE_FILE` | `name_addr%` | `err%`, `bytes%` | Guarda los 1000 bytes actuales de `TTX_BUF` a disco. Si `name_addr% = 0`, usa la ruta en `$&80`. |
| **`16`** | `FUNC_CONFIG` | `flags%` | `old_flags%` | Configura los bits de comportamiento del motor y devuelve la máscara anterior (ver tabla 3.1). |
| **`17`** | `FUNC_LOAD_MEM` | `ram_addr%`, `count%` | *(ninguno)* | Copia `count%` bytes (`0` = 1000) desde `ram_addr%` a `TTX_BUF`. Hace *flush* automático si el bit 0 de `flags%` está activo. |
| **`18`** | `FUNC_VDU_RAW_L` | *(uso interno)* | *(ninguno)* | Gancho rápido usado por `msx.asm` para redirigir `PRINT` / `VDU` directamente (byte en registro `L`). |
| **`19`** | `FUNC_INFO` | *(ninguno)* | `id%`, `ver%`, `mode%` | Consulta no destructiva de identificación, versión y modo actual (`0` = prog, `1` = entrelazado). |

### 3.1. Máscara de Configuración (`FUNC_CONFIG`, `E = 16`)

| Bit | Valor | Nombre | Efecto cuando está a `1` |
| :-: | :-: | :--- | :--- |
| **0** | `1` | `AUTO_FLUSH` | Redibuja la fila tras cada carácter escrito por `VDU`/`FUNC_VDU_OUT`. Ponlo a `0` para cargas por ráfagas (*burst*) y llama luego a `SYS 154, 4`. |
| **1** | `2` | `CHARSET_ES` | Activa el parche español/catalán ETS 300 706 (`0` = UK BBC Micro). |
| **2** | `4` | `VIEWDATA` | Activa modo Viewdata/Prestel: decodifica `ESC` (`1Bh`) + `40h..5Fh` como `80h..9Fh`, trata `&7F` como bloque sólido, envuelve en 24 filas (`0..23`) y acepta `DC1`/`DC4`. |
| **3** | `8` | `TELNET_IAC` | Filtra secuencias de negociación Telnet (`FFh`, `FBh..FEh` + opción). |
| **4** | `16` | `FLASH_1_1` | Ciclo de parpadeo simétrico 1:1 (`25/25` ticks) en lugar del 3:1 estándar (`38/12` ticks). |

---

## 4. Códigos de Control Teletexto (Nivel 1)

En BBC BASIC puedes imprimirlos directamente con `CHR$(n)` dentro de `MODE &87` o `MODE &88`:

| Código | Efecto | Código | Efecto |
| :---: | :--- | :---: | :--- |
| `128` (`&80`) | Alfanumérico Negro | `144` (`&90`) | Gráficos Negro |
| `129` (`&81`) | Alfanumérico Rojo | `145` (`&91`) | Gráficos Rojo |
| `130` (`&82`) | Alfanumérico Verde | `146` (`&92`) | Gráficos Verde |
| `131` (`&83`) | Alfanumérico Amarillo | `147` (`&93`) | Gráficos Amarillo |
| `132` (`&84`) | Alfanumérico Azul | `148` (`&94`) | Gráficos Azul |
| `133` (`&85`) | Alfanumérico Magenta | `149` (`&95`) | Gráficos Magenta |
| `134` (`&86`) | Alfanumérico Cian | `150` (`&96`) | Gráficos Cian |
| `135` (`&87`) | Alfanumérico Blanco | `151` (`&97`) | Gráficos Blanco |
| `136` (`&88`) | **Flash** (parpadeo ON) | `152` (`&98`) | **Conceal** (ocultar texto) |
| `137` (`&89`) | **Steady** (parpadeo OFF) | `153` (`&99`) | Mosaicos contiguos |
| `140` (`&8C`) | Altura normal | `154` (`&9A`) | Mosaicos separados |
| `141` (`&8D`) | **Double Height** (doble altura) | `156` (`&9C`) | Fondo negro (*Black BG*) |
| `157` (`&9D`) | **New Background** (fondo = color actual) | `158` (`&9E`) / `159` (`&9F`) | Hold / Release Graphics |

---

## 5. Ejemplos Sencillos desde BBC BASIC

### Ejemplo 1: Hola Mundo con colores, doble altura y parpadeo (`MODE &87`)
```bbcbasic
   10 MODE &87
   20 PRINT CHR$(132);CHR$(157);CHR$(141);CHR$(131);"   MSX TELETEXTO MODE &87   "
   30 PRINT
   40 PRINT CHR$(134);"Texto normal en cian sobre negro."
   50 PRINT CHR$(129);CHR$(136);"ATENCION: ";CHR$(137);CHR$(135);"Parpadeo hardware a 0% CPU!"
   60 PRINT
   70 PRINT CHR$(130);"Pulsa una tecla para volver a MODE 0..."
   80 k% = GET
   90 MODE 0
```

### Ejemplo 2: Modo entrelazado con suavizado (`MODE &88`), juego español y *Reveal*
```bbcbasic
   10 MODE &88
   20 REM Activar auto-flush (1) + charset ES (2) = 3
   30 SYS 154, 16, 3 TO old%
   40 PRINT CHR$(131);"Pregunta: ";CHR$(135);"¿En qué año nació el estándar MSX?"
   50 PRINT CHR$(134);"Respuesta: ";CHR$(152);CHR$(130);"1983 (pulsa R para revelar)"
   60 PRINT : PRINT CHR$(133);"Pulsa R = Reveal, ESC = Salir"
   70 rev% = 0
   80 REPEAT
   90   SYS 154, 13, 255 TO ph%
  100   k% = INKEY(0)
  110   IF k% = 82 OR k% = 114 THEN rev% = 1 - rev% : SYS 154, 12, rev%
  120 UNTIL k% = 27
  130 MODE 0
```

### Ejemplo 3: Escritura rápida por bloque (`FUNC_WRITE_ROW`) y guardado a disco
```bbcbasic
   10 MODE &87
   20 DIM buf% 40
   30 s$ = CHR$(134)+CHR$(157)+CHR$(128)+" BARRA ESCRITA POR BLOQUE (40 BYTES)   "
   40 FOR i% = 0 TO 39 : buf%?i% = ASC(MID$(s$, i% + 1, 1)) : NEXT
   50 SYS 154, 7, 10, buf%
   60 SYS 154, 4
   70 $&80 = "CAPTURA.TTX"
   80 SYS 154, 15, 0 TO err%, bytes%
   90 PRINT TAB(0, 22); CHR$(131); "Guardado: err="; err%; " bytes="; bytes%
  100 k% = GET : MODE 0
```

### Ejemplo 4: Cargar una página `.TTX` desde disco
```bbcbasic
   10 MODE &88
   20 $&80 = "CAPTURA.TTX"
   30 SYS 154, 14, 0, 0 TO err%, bytes%
   40 IF err% <> 0 THEN MODE 0 : PRINT "Error DOS2:"; err% : END
   50 REPEAT
   60   SYS 154, 13, 255 TO ph%
   70 UNTIL INKEY(0) <> -1
   80 MODE 0
```