# Manual de Arquitectura y Uso — Comandos `*` e Integración MSX-DOS 2 (`cmos.asm` + `DOS.LIB`)

Manual técnico de referencia para el subsistema de comandos del sistema operativo (`OSCLI`), la extensión **`DOS.LIB` v1.0** (`DEVICE_ID = 155` / `9Bh`) y el motor de captura de consola en BBC BASIC (Z80) v5.00 para MSX2 / MSX-DOS 2 y Nextor.

---

## 1. Arquitectura del Sistema

### 1.1. Mapa de memoria y separación por páginas

El intérprete (`bbcbasic.com`) y la extensión (`DOS.LIB`) operan respetando estrictamente la arquitectura de mapeo de MSX-DOS 2 y los trampolines `EXTBIO` instalados por `ld.com` en `KBUF` (`0F41Fh`):

| Página Z80 | Rango | Contenido en ejecución | Regla crítica |
| :--- | :--- | :--- | :--- |
| **Página 0** | `0000h–3FFFh` | Vectores MSX-DOS 2 (`0005h`), `DMA_BUF` (`0080h–00FFh`), `dist`, `net`, `cmos` (`08ABh–1752h`), `mapper`, `msx`, `execloop` y `main` (`31AEh–3FDDh`) | Siempre visible. Toda ruta, `FIB` o bloque pasado a BDOS (`0005h`) desde `DOS.LIB` debe residir aquí (`0080h–00FFh`). |
| **Página 1** | `4000h–7FFFh` | En BASIC: `exec`, `eval`, `asmb`, `math`, `data` (`ACCS=7800h`, `BUFFER=7900h`, `STAVAR=7A00h`, `USER=7B05h`). Al invocar `EXTBIO D=155`: **segmento de `DOS.LIB`** (`4000h–5F14h`, 7.956 B, con 4 KB de `CAP_BUF`) | **Nunca** pasar punteros de `4000h–7FFFh` (ni variables `DIM` situadas en Página 1) a `DOS.LIB` ni a BDOS. |
| **Página 2** | `8000h–BFFFh` | Programa BBC BASIC, variables dinámicas y librerías `INSTALL` | Visible durante llamadas a `DOS.LIB` (no conmutada por `DOS.LIB`). |
| **Página 3** | `C000h–FFFFh` | Pila (`SP` en `HIMEM`), tablas del sistema MSX (`HOKVLD`, `EXTBIO`, `KBUF`, `FNKSTR`) | **`DOS.LIB` reserva 0 bytes en Página 3** (no interfiere con la ISR de `AGX.LIB` en `BUF`). |

### 1.2. Uso de `DMA_BUF` (`0080h–00FFh`) y registro en `EXTBIO`

* **Identificación EXTBIO:** `DOS.LIB` usa `DEVICE_ID = 155` (`9Bh`), versión `0100h` (v1.0), y escribe su nombre `"MSX DOS2 Driver"` en `KFUNC = 0F8BFh` (slot 4 de `FNKSTR`), evitando colisiones con `GRX` (`150`), `SOUND`/`FM` (`151`), `PPI` (`152`), `AGX` (`153`) y `TTX` (`154`).
* **Autocontenido sin `mapper.asm`:** `DOS.LIB` resuelve su segmento de Página 1 en `E = 0` mediante `GET_P1_SEG` (`EXTBIO D=4, E=2`, sumando el offset `+21h` de `GET_P1`) sin tocar `CSRSW`.
* **Particionado de `DMA_BUF` (128 B en Página 0):**
  * `0080h–00BFh` (`DMA_PATH1`, 64 B): rutas ASCIIZ, nombres de variables de entorno, línea de comando `OSCLI` y mensajes `_EXPLAIN`.
  * `00A0h–00FFh` (`DMA_VAL`, 96 B): buffer de valor para `_GENV` (`6Bh`) y `_SENV` (`6Ch`).
  * `00C0h–00FFh` (`DMA_FIB`, 64 B): bloque `FIB` para `_FFIRST` (`40h`) / `_FNEXT` (`41h`) en `*LS` y destino por defecto de `FUNC_COPY`.
  * `0080h–00FFh` (`DMA_BUF`, 128 B): ventana de transferencia por bloques de 128 B en `*COPY` / `FUNC_COPY` y buffer por defecto de retorno (`dst% = 0`) en `SYS 155`.

### 1.3. Flujo de despacho `OSCLI` y captura de consola (sin reentrancia)

1. **Sincronización diferida (`DOS_SYNC_HOOK`):** durante `COLD`, BBC BASIC sitúa temporalmente `SP` en `STAVAR` (`7A00h`, Página 1) antes de llamar a `OSINIT`, por lo que `OSINIT` **no** invoca `EXTBIO`. El enlace entre `cmos.asm` y `DOS.LIB` (`E = 11`, pasando `HL = &CAP_FLAG` y `BC = BDOS0`) se ejecuta una sola vez desde `OSLINE` o `OSCLI_EXT` cuando `SP` ya reside en Página 3.
2. **Resolución de comandos `*`:** `cmos.asm::OSCLI` busca primero en su tabla alfabética `COMDS` (admitiendo abreviaturas con `.`). Si no encuentra coincidencia, `OSCLI_EXT` copia la línea (hasta `CR`, máx. 126 B, terminada en `00h`) a `0080h` y llama a `EXTBIO` (`D = 155, E = 1`) con centinela `A = 0FFh`. Si `DOS.LIB` reconoce y ejecuta el verbo, devuelve `A = 0`; en caso contrario (o si no está cargada), `cmos.asm` lanza `Bad command` (`ERR 254`).
3. **Captura de consola (`CAP_BUF`, 4.096 B en Página 1):**
   * **Salida desde BBC BASIC / comandos nativos (`cmos.asm::WRCH`):** si `CAP_FLAG == 0`, coste mínimo sin llamada `EXTBIO`. Si `CAP_FLAG == 1` (*tee*) o `2` (*silent*), envía cada carácter a `DOS.LIB` (`E = 15`) preservando todos los registros; en modo `2` retorna sin escribir en pantalla.
   * **Salida desde `DOS.LIB` (`DOS_PUTC`):** escribe directamente en `CAP_BUF` y, si corresponde eco, invoca `BDOS0` (`A = 2`) en Página 0 (evitando reentrar en `WRCH`/`EXTBIO` y manteniendo compatibilidad con modos gráficos `GRX.LIB` y ventanas `VDU 28`).
   * **Seguridad frente a `ESC`:** `cmos.asm::ABORT` fuerza `(CAP_FLAG) = 0`; como `DOS.LIB` lee `*CAP_FLAG_PTR` en Página 0 como fuente de verdad, abortar con `ESC` nunca deja la consola bloqueada en silencio.

### 1.4. Compilación y carga

En tu `Makefile` (`dos.lib` es autocontenido, sin `mapper.asm`):

```makefile
SRCSH = ./extensions/dosbios.asm

dos.lib: $(SRCSH)
	$(AS) -s -m -l -mz80 -b $(SRCSH) -o$@
	mv ./$@ $(BINFOLDER)
```

En MSX-DOS 2, antes de arrancar BBC BASIC:

```text
A>ld dos.lib
A>bbcbasic
```

*(Si no ejecutas `ld dos.lib`, `bbcbasic.com` sigue funcionando con normalidad con todos los comandos nativos de `cmos.asm`.)*

---

## 2. Catálogo Completo de Comandos `*`

### 2.1. Resumen rápido (con o sin `DOS.LIB`)

| Comando `*` | Alias / Sintaxis breve | ¿Sin `DOS.LIB`? | Origen |
| :--- | :--- | :---: | :--- |
| `*\| texto` | Comentario OSCLI | **Sí** | Núcleo (`cmos.asm`) |
| `*. [ruta]` | Listado corto (`*DIR`) | **Sí** | Núcleo (`cmos.asm`) |
| `*BYE` | Salir a MSX-DOS 2 | **Sí** | Núcleo (`cmos.asm`) |
| `*CD [ruta]` | `*CHDIR [ruta]` | **Sí** | Núcleo (`cmos.asm`) |
| `*DIR [ruta]` | `*. [ruta]` | **Sí** | Núcleo (`cmos.asm`) |
| `*DRIVE X[:]` | Cambiar unidad (`A..H`) | **Sí** | Núcleo (`cmos.asm`) |
| `*ERA ruta` | `*ERASE ruta` | **Sí** | Núcleo (`cmos.asm`) |
| `*ESC [O]n` | `*ESC ON` / `*ESC OFF` | **Sí** | Núcleo (`cmos.asm`) |
| `*EXEC [fich]` | Entrada desde archivo | **Sí** | Núcleo (`cmos.asm`) |
| `*HELP` | Versión de BBC BASIC | **Sí** | Núcleo (`cmos.asm`) |
| `*LOAD fich dir [fin\|+lon]` | Cargar binario en RAM | **Sí** | Núcleo (`cmos.asm`) |
| `*MD ruta` | `*MKDIR ruta` | **Sí** | Núcleo (`cmos.asm`) |
| `*OPT n` | Modo de salida BDOS (`0..3`) | **Sí** | Núcleo (`cmos.asm`) |
| `*PWD` | Mostrar ruta actual | **Sí** | Núcleo (`cmos.asm`) |
| `*QUIT` | Alias de `*BYE` | **Sí** | Núcleo (`cmos.asm`) |
| `*RD ruta` | `*RMDIR ruta` | **Sí** | Núcleo (`cmos.asm`) |
| `*REN a=b` / `*REN a b` | `*RENAME ...` | **Sí** | Núcleo (`cmos.asm`) |
| `*RESET` | Volcar cachés de disco | **Sí** | Núcleo (`cmos.asm`) |
| `*SAVE fich ini fin\|+lon` | Guardar RAM a archivo | **Sí** | Núcleo (`cmos.asm`) |
| `*SPOOL [fich]` | Grabar consola a archivo | **Sí** | Núcleo (`cmos.asm`) |
| `*TYPE fich` | Mostrar archivo o `TCP:` | **Sí** | Núcleo (`cmos.asm`) |
| `*ATTRIB [flags] ruta` | Ver/cambiar atributos `R/H/S` | **No (requiere `DOS.LIB`)** | `DOS.LIB` (`dosbios.asm`) |
| `*CAP [modo]` | Control de captura de consola | **No (requiere `DOS.LIB`)** | `DOS.LIB` (`dosbios.asm`) |
| `*COPY orig dest` | Copiar archivo (exacto) | **No (requiere `DOS.LIB`)** | `DOS.LIB` (`dosbios.asm`) |
| `*DATE` | Fecha del reloj RTC | **No (requiere `DOS.LIB`)** | `DOS.LIB` (`dosbios.asm`) |
| `*DRIVERS` | Listar drivers EXTBIO (`KBUF`) | **No (requiere `DOS.LIB`)** | `DOS.LIB` (`dosbios.asm`) |
| `*FREE [unidad:]` | Espacio libre/total en KB | **No (requiere `DOS.LIB`)** | `DOS.LIB` (`dosbios.asm`) |
| `*LS [ruta]` | Listado largo (tamaño/fecha) | **No (requiere `DOS.LIB`)** | `DOS.LIB` (`dosbios.asm`) |
| `*MEM` | Memoria Mapper libre/total | **No (requiere `DOS.LIB`)** | `DOS.LIB` (`dosbios.asm`) |
| `*SET [var[=val]]` | Variables de entorno DOS2 | **No (requiere `DOS.LIB`)** | `DOS.LIB` (`dosbios.asm`) |
| `*TIME` | Hora del reloj RTC | **No (requiere `DOS.LIB`)** | `DOS.LIB` (`dosbios.asm`) |
| `*VER` | Versión MSX-DOS 2 / Nextor | **No (requiere `DOS.LIB`)** | `DOS.LIB` (`dosbios.asm`) |

---

### 2.2. Comandos nativos de `cmos.asm` (disponibles SIEMPRE, sin extensión)

Todos los comandos de esta sección aceptan abreviatura con punto (`.`) por orden alfabético (p. ej. `*D.`, `*TY.`, `*SA.`, `*L.`), admiten `/` o `\` como separador de rutas y comillas `"` alrededor de rutas. En los comandos que indican **`.BBC` por defecto**, si el nombre no contiene `.` tras el último `\` o `:` se añade `.BBC` automáticamente (para indicar extensión vacía explícita, termina el nombre con un punto solitario, p. ej. `README.`).

* **`*| comentario`** — Ignora el resto de la línea (comentario compatible con BBC Micro).
* **`*BYE` / `*QUIT`** — Cierra el intérprete, restaura los hooks y `FNKSTR`, y vuelve a MSX-DOS 2 con código de salida `0`.
* **`*CD [ruta]` / `*CHDIR [ruta]`** — Cambia el directorio actual vía BDOS `_CHDIR` (`5Ah`, ruta literal sin `.BBC`). Sin argumento muestra la unidad y ruta actual (equivale a `*PWD`).
* **`*DIR [ruta|patrón]` / `*. [ruta|patrón]`** — Listado nativo de MSX-DOS 2 en **2 columnas × 19 caracteres** (38 cols, apto para 40 y 80 columnas). Marca archivos de solo lectura con `*` y directorios con `<DIR>`. Si se indica un subdirectorio sin comodines (p. ej. `*DIR LIBS`), lo expande automáticamente a `LIBS\*.*`. Cancelable con `ESC`.
* **`*DRIVE X[:]`** — Selecciona la unidad por defecto (`A`..`H`, dos puntos opcionales) vía BDOS `_SELDSK` (`0Eh`).
* **`*ERA [ruta\]archivo` / `*ERASE [ruta\]archivo`** — Elimina un archivo o patrón con comodines vía `_DELETE` (`4Dh`). Añade `.BBC` por defecto si no hay extensión.
* **`*ESC [O]n`** — Controla la tecla `ESC`: `n = 0` la habilita, `n != 0` la deshabilita (`n` en hexadecimal). Admite el prefijo opcional `O`, de modo que `*ESC ON` habilita (`0`) y `*ESC OFF` deshabilita (`FFh`).
* **`*EXEC [archivo]`** — Redirige la lectura de teclado al archivo indicado (canal 8 compartido con `*SPOOL`, `.BBC` por defecto). Al llegar a EOF se cierra solo; sin argumento detiene el `*EXEC` activo.
* **`*HELP`** — Imprime la cadena de versión de BBC BASIC (`VERMSG`, 32 bytes).
* **`*LOAD archivo dir [fin|+lon]`** — Carga un archivo binario en la dirección `dir` (en **hexadecimal**). Sin tercer parámetro el límite es `FFFFh - dir`; con `fin` o `+lon` verifica que quepa o lanza `No room`. Añade `.BBC` por defecto.
* **`*MD ruta` / `*MKDIR ruta`** — Crea un subdirectorio (`_CREATE` `44h` con atributo `10h`, ruta literal).
* **`*OPT n`** — Fija `OPTVAL = n AND 3` (hexadecimal). Con `0` (por defecto) `WRCH` usa BDOS `02h`/`06h` estándar; otros valores ajustan el canal de salida BDOS.
* **`*PWD`** — Imprime la unidad y directorio actual (`A:\RUTA\ACTUAL`) vía `_CURDRV` (`19h`) y `_GETCD` (`59h`).
* **`*RD ruta` / `*RMDIR ruta`** — Elimina un subdirectorio vacío (`_DELETE` `4Dh`, ruta literal).
* **`*REN nuevo=viejo` / `*REN viejo nuevo` (y `*RENAME`)** — Renombra archivos o directorios vía `_RENAME` (`4Eh`). Detecta automáticamente si usas sintaxis BBC (`nuevo=viejo`) o sintaxis MSX-DOS (`viejo nuevo`). Añade `.BBC` por defecto a cada operando sin punto.
* **`*RESET`** — Vuelca las cachés de disco de todas las unidades sin invalidar buffers (`_FLUSH` `5Fh`, `B=0, D=0`).
* **`*SAVE archivo inicio fin` / `*SAVE archivo inicio +lon`** — Guarda el bloque de memoria con precisión de 1 byte (`inicio`, `fin` y `+lon` en **hexadecimal**), añade `.BBC` por defecto y ejecuta `_FLUSH` al cerrar para garantizar la escritura en SD/disco.
* **`*SPOOL [archivo]`** — Copia toda la salida de consola al archivo indicado (canal 8 compartido con `*EXEC`, `.BBC` por defecto). Sin argumento cierra el archivo de spool.
* **`*TYPE archivo`** — Muestra el contenido de un archivo de texto (`.BBC` por defecto) o un flujo de red `TCP:host:puerto` por consola. Se puede interrumpir con `ESC`.

---

### 2.3. Comandos extendidos de `DOS.LIB` (requieren `LD DOS.LIB`)

Los comandos de `DOS.LIB` se resuelven sin distinción de mayúsculas/minúsculas, requieren el nombre completo del verbo (sin abreviatura `.`), tratan todas las rutas como **literales** (no añaden `.BBC`), admiten comillas `"` y convierten `/` en `\`.

* **`*ATTRIB [+R|-R|+H|-H|+S|-S] ruta`** — Sin modificadores muestra los atributos actuales (`RHS ruta`). Con uno o varios modificadores (`R`=solo lectura, `H`=oculto, `S`=sistema) aplica los cambios vía `_ATTR` (`50h`) y muestra el estado resultante.
* **`*CAP [ON|SILENT|OFF|SHOW|CLEAR]`** — Controla el buffer de captura de 4 KB en Página 1:
  * Sin argumento: muestra `CAP mode=M LEN/4096 B`.
  * `ON`: limpia el buffer y activa modo `1` (*tee*: captura y muestra en pantalla).
  * `SILENT`: limpia el buffer y activa modo `2` (captura sin eco en pantalla).
  * `OFF`: detiene la captura (`0`) conservando el contenido capturado.
  * `SHOW`: imprime en pantalla todo el contenido capturado sin re-capturarlo.
  * `CLEAR`: vacía el buffer y reinicia el cursor de lectura sin cambiar el modo.
* **`*COPY orig dest`** — Copia un archivo completo en bloques de 128 B a través de `DMA_BUF` (`0080h`), vuelca cachés con `_FLUSH` e imprime `<N> bytes copied` (o el mensaje nativo de error vía `_EXPLAIN`).
* **`*DATE`** — Consulta el RTC vía `_GDATE` (`2Ah`) e imprime `DD/MM/AAAA`.
* **`*DRIVERS`** — Muestra los slots ocupados en `KBUF` (`KBUF slots: N/9` desde `0F55Ch`) y sondea los `DEVICE_ID` `150..158`, listando cada driver detectado con su versión (`ID 155 v1.00`, etc.).
* **`*FREE [unidad:]`** — Consulta BDOS `_ALLOC` (`1Bh`) para la unidad actual o la indicada (`A:`..`H:`) e imprime `Free: <libres> KB / <totales> KB` en aritmética de 32 bits.
* **`*LS [ruta|patrón]`** — Listado largo en 40 columnas: nombre (12 chars), `<DIR>` o tamaño exacto en bytes (8 dígitos, 32 bits), atributos `RHS` y fecha/hora (`DD/MM/AA HH:MM`). Incluye archivos ocultos y de sistema (`attr = 16h`) y expande directorios automáticamente a `\*.*`.
* **`*MEM`** — Recorre la tabla de mappers de MSX-DOS 2 (`EXTBIO D=4, E=1`), suma todos los segmentos de 16 KB libres y totales e imprime `Mapper: <libres> KB / <totales> KB`.
* **`*SET [var[=val]]`** — Sin argumento lista todas las variables de entorno (`_FENV` `6Dh` + `_GENV` `6Bh`). Con `var` muestra `VAR=VALOR`. Con `var=val` crea o actualiza la variable (`_SENV` `6Ch`); con `var=` la elimina.
* **`*TIME`** — Consulta el RTC vía `_GTIME` (`2Ch`) e imprime `HH:MM:SS`.
* **`*VER`** — Consulta `_DOSVER` (`6Fh`) con firma Nextor e imprime `MSX-DOS X.XX` (añadiendo `(Nextor Y.YY)` si corre sobre Nextor).

---

## 3. Referencia de la API Programática (`SYS 155, E, ...`)

Para usar `DOS.LIB` desde programas BBC BASIC, recuerda las **dos reglas de oro**:
1. **Buffers en Página 0 (`&80`) o Página 2/3 (`>= &8000`):** pasa `0` como dirección para usar automáticamente `DMA_BUF` (`&80`) y lee/escribe cadenas con `$&80`. **No pases un `DIM` que caiga en Página 1 (`&4000..&7FFF`)**.
2. **Variables en la cláusula `TO`:** usa preferentemente variables enteras estáticas (`A%..Z%`) y evita nombres que empiecen por palabras clave de BBC BASIC (p. ej. `TOT%` se tokeniza como `TO` + `T%`).

| `E` | Función | Sintaxis `SYS 155` | Entradas / Salidas detalladas |
| :-: | :--- | :--- | :--- |
| **0** | `FUNC_PRESENCE` | *(EXTBIO interno)* | Devuelve `A=155`, `BC=0100h`, `L=seg P1`; copia nombre a `0F8BFh`. |
| **1** | `FUNC_OSCLI` | *(Hook `cmos.asm`)* | `HL=0080h` (comando ASCIIZ), `BC=BDOS0` → `A=0` ejecutado, `FFh` desconocido. |
| **2** | `FUNC_DOS_VER` | `SYS 155, 2 TO D%, N%, X%` | `D%`=versión DOS (`hi.lo` BCD), `N%`=versión Nextor, `X%`=`1` si Nextor / `0` si MSX-DOS 2. |
| **3** | `FUNC_GETENV` | `$&80="VAR" : SYS 155, 3, A% TO E%, L%` | `A%`: dirección nombre/destino (`0`=`&80`). Devuelve valor en `$A%` (term `CR`+`0`), `E%`=error DOS2, `L%`=longitud. |
| **4** | `FUNC_SETENV` | `$&80="V=1" : SYS 155, 4, A% TO E%` | `A%`: dirección de `"NOMBRE=VALOR"` (`0`=`&80`). `E%`=error DOS2 (`0`=OK). |
| **5** | `FUNC_FREE` | `SYS 155, 5, U% TO L%, H%, E%` | `U%`: unidad (`0`=actual, `1`=A:, `2`=B:...). `L%`/`H%`=KB libres (32 bits: `L%+65536*H%`), `E%`=`0` OK / `255` error. |
| **6** | `FUNC_ATTR` | `$&80="F" : SYS 155, 6, A%, S%, V% TO E%, R%` | `A%`: ruta (`0`=`&80`), `S%`: `0`=leer / `1`=fijar, `V%`: nuevo atributo (`b0=R, b1=H, b2=S`). `E%`=error, `R%`=atributo actual. |
| **7** | `FUNC_COPY` | `SYS 155, 7, S%, D% TO E%, L%, H%` | `S%`: ruta origen (`0`=`&80`), `D%`: ruta destino (`0`=`&C0`). `E%`=error DOS2, `L%`/`H%`=bytes copiados (32 bits). |
| **8** | `FUNC_DATETIME` | `SYS 155, 8 TO Y%, M%, H%, S%` | `Y%`=año, `M%`=`mes*256+día`, `H%`=`hora*256+min`, `S%`=segundos. |
| **9** | `FUNC_DRIVERS` | `SYS 155, 9, I% TO F%, V%, K%` | `I%`=ID a sondear (`150..158`). `F%`=`1` presente/`0` ausente, `V%`=versión, `K%`=slots ocupados en `KBUF` (`0..9`). |
| **10** | `FUNC_EXIT` | `SYS 155, 10, C%` | Termina `bbcbasic.com` vía `_TERM` (`62h`) devolviendo `ERRORLEVEL = C%` (0..255) al sistema / `.BAT`. |
| **11** | `FUNC_HOOK_INIT` | *(Hook `cmos.asm`)* | Registra `HL=&CAP_FLAG` y `BC=BDOS0` desde Página 0. |
| **12** | `FUNC_CAP_CTL` | `SYS 155, 12, M% TO L%, O%, C%` | `M%`: `0`=OFF, `1`=limpiar+ON(*tee*), `2`=limpiar+ON(*silent*), `3`=estado, `4`=rebobinar lectura (`CAP_RD=0`). `L%`=bytes, `O%`=overflow (`0/1`), `C%`=modo actual. |
| **13** | `FUNC_CAP_LINE` | `SYS 155, 13, D%, X% TO N%, R%` | Lee siguiente línea sin `CR`/`LF` en `D%` (`0`=`&80`), máx. `X%` bytes (`0`=`127`), añade `CR` para `$D%`. `N%`=chars leídos, `R%`=bytes restantes en buffer. |
| **14** | `FUNC_CAP_READ` | `SYS 155, 14, D%, X% TO N%, R%` | Lee bloque crudo de hasta `X%` bytes en `D%` (`0`=`&80`). `N%`=bytes copiados, `R%`=bytes restantes. |
| **15** | `FUNC_CAP_PUTC` | *(Hook `cmos.asm::WRCH`)* | Añade byte `A` a `CAP_BUF` (4.096 B). |

---

## 4. Programas de Prueba

### Prueba 1 — Diagnóstico rápido de comandos `*` y captura silenciosa (`*PWD` + `*LS`)
*Requiere `DOS.LIB` cargada. Verifica tanto la captura de comandos nativos (`cmos.asm`) como de comandos extendidos (`DOS.LIB`) y la lectura línea a línea por `&80`.*

```basic
  10 REM === PRUEBA 1: CAPTURA SILENCIOSA DE *PWD Y *LS ===
  20 SYS 155, 12, 2                 : REM Captura silenciosa ON (limpia buffer)
  30 *PWD
  40 SYS 155, 12, 0 TO N%           : REM Captura OFF
  50 SYS 155, 13, 0, 127 TO N%, R%  : REM Leer linea 1 en &80
  60 D$ = $&80
  70 PRINT "Directorio actual: "; D$
  80 REM --- Capturar listado largo *LS *.BBC ---
  90 SYS 155, 12, 2
 100 *LS *.BBC
 110 SYS 155, 12, 0 TO T%, V%
 120 PRINT "Capturados "; T%; " bytes (ovf="; V%; "):"
 130 I% = 0
 140 IF T% = 0 THEN PRINT "(sin archivos .BBC)" : END
 150 REPEAT
 160   SYS 155, 13, 0, 127 TO N%, R%
 170   IF N% > 0 THEN I% = I% + 1 : PRINT I%; ": "; $&80
 180 UNTIL R% = 0
 190 REM --- Rebobinar (mode=4) y leer los primeros 32 bytes crudos ---
 200 SYS 155, 12, 4
 210 SYS 155, 14, 0, 32 TO N%, R%
 220 PRINT "Lectura cruda ("; N%; " B, restan "; R%; " B): ";
 230 FOR K% = 0 TO N% - 1
 240   C% = ?(&80 + K%)
 250   IF C% >= 32 THEN PRINT CHR$(C%); ELSE PRINT ".";
 260 NEXT : PRINT
```

---

### Prueba 2 — Panel de información del sistema vía `SYS 155` (sin usar comandos `*`)
*Requiere `DOS.LIB`. Ejercita `E=2` (versión), `E=5` (espacio libre), `E=8` (RTC) y `E=9` (sondeo de drivers `150..158`).*

```basic
  10 REM === PRUEBA 2: TELEMETRIA DEL SISTEMA VIA SYS 155 ===
  20 SYS 155, 2 TO D%, N%, X%
  30 PRINT "MSX-DOS v"; ~(D% DIV 256); "."; RIGHT$("0"+STR$~(D% AND 255),2);
  40 IF X% THEN PRINT " (Nextor v"; ~(N% DIV 256); "."; RIGHT$("0"+STR$~(N% AND 255),2); ")" ELSE PRINT
  50 SYS 155, 8 TO Y%, M%, H%, S%
  60 PRINT "Fecha RTC: "; RIGHT$("0"+STR$(M% AND 255),2); "/"; RIGHT$("0"+STR$(M% DIV 256),2); "/"; Y%
  70 PRINT "Hora  RTC: "; RIGHT$("0"+STR$(H% DIV 256),2); ":"; RIGHT$("0"+STR$(H% AND 255),2); ":"; RIGHT$("0"+STR$(S%),2)
  80 SYS 155, 5, 0 TO L%, H%, E%
  90 IF E% = 0 THEN PRINT "Disco libre: "; (L% AND &FFFF) + 65536 * (H% AND &FFFF); " KB"
 100 PRINT "Drivers EXTBIO instalados:"
 110 FOR I% = 150 TO 158
 120   SYS 155, 9, I% TO F%, V%, K%
 130   IF F% THEN PRINT "  ID "; I%; " -> v"; ~(V% DIV 256); "."; RIGHT$("0"+STR$~(V% AND 255),2)
 140 NEXT
 150 PRINT "Slots KBUF ocupados: "; K%; "/9"
```

---

### Prueba 3 — Variables de entorno, copia de archivos y atributos (`E=3, 4, 6, 7`)
*Requiere `DOS.LIB`. Crea un archivo de prueba, lo copia usando `&80` y `&C0`, le activa y retira el atributo solo lectura (`+R`/`-R`), lee `PATH` y prueba una variable temporal `BBCTEST`.*

```basic
  10 REM === PRUEBA 3: ENTORNO, COPY Y ATTRIB VIA SYS 155 ===
  20 REM 1. Leer PATH y crear/leer/borrar variable BBCTEST
  30 $&80 = "PATH" : SYS 155, 3, 0 TO E%, L%
  40 PRINT "PATH (err="; E%; ", len="; L%; "): "; $&80
  50 $&80 = "BBCTEST=OK_MSX2" : SYS 155, 4, 0 TO E%
  60 $&80 = "BBCTEST" : SYS 155, 3, 0 TO E%, L%
  70 PRINT "BBCTEST leida: "; $&80
  80 $&80 = "BBCTEST=" : SYS 155, 4, 0 TO E% : REM Borrar variable
  90 REM 2. Crear archivo de prueba y copiarlo con FUNC_COPY (E=7)
 100 F% = OPENOUT("TMP_SRC.TXT")
 110 PRINT#F%, "Prueba de copia desde DOS.LIB"
 120 CLOSE#F%
 130 $&80 = "TMP_SRC.TXT" : $&C0 = "TMP_DST.TXT"
 140 SYS 155, 7, 0, 0 TO E%, L%, H%
 150 PRINT "Copy err="; E%; " bytes="; (L% AND &FFFF) + 65536 * (H% AND &FFFF)
 160 REM 3. Poner atributo R/O (+1), verificar y quitarlo
 170 $&80 = "TMP_DST.TXT" : SYS 155, 6, 0, 1, 1 TO E%, A%
 180 PRINT "Atributo tras +R (esperado 1): "; A%; " (err="; E%; ")"
 190 $&80 = "TMP_DST.TXT" : SYS 155, 6, 0, 1, 0 TO E%, A%
 200 PRINT "Atributo tras -R (esperado 0): "; A%
 210 *ERA TMP_SRC.TXT
 220 *ERA TMP_DST.TXT
 230 PRINT "Limpieza completada."
```

---

### Prueba 4 — Uso como herramienta CLI con `PARAMETERS` y código de salida (`ERRORLEVEL`)
*Requiere `DOS.LIB`. Permite invocar un `.BBC` desde un fichero `.BAT` de MSX-DOS 2 pasando argumentos y devolviendo un código de retorno real vía `_TERM` (`62h`).*

```basic
  10 REM === PRUEBA 4: SCRIPT CLI CON PARAMETERS Y ERRORLEVEL ===
  20 REM Guardar como CHECK.BBC y probar desde MSX-DOS 2:
  30 REM   A>bbcbasic check.bbc hola
  40 $&80 = "PARAMETERS" : SYS 155, 3, 0 TO E%, L%
  50 P$ = $&80
  60 PRINT "Parametros recibidos: ["; P$; "]"
  70 IF INSTR(P$, "OK") > 0 THEN PRINT "Saliendo con ERRORLEVEL=0" : SYS 155, 10, 0
  80 PRINT "Saliendo con ERRORLEVEL=5"
  90 SYS 155, 10, 5
```

Ejemplo de fichero `.BAT` en MSX-DOS 2 para probarlo:

```bat
bbcbasic check.bbc OK
if errorlevel 1 echo Fallo con codigo >= 1
```

---

### Prueba 5 — Comandos nativos sin `DOS.LIB` (`*MD`, `*CD`, `*SAVE`/`*LOAD`, `*SPOOL`, `*REN`, `*ERA`, `*RD`)
*Funciona **sin cargar ninguna extensión** (100 % `cmos.asm`). Verifica directorios, volcado binario en hexadecimal, spool de consola y limpieza.*

```basic
  10 REM === PRUEBA 5: COMANDOS NATIVOS SIN EXTENSION ===
  20 *HELP
  30 *PWD
  40 *MD _TMPDIR
  50 *CD _TMPDIR
  60 *PWD
  70 REM Guardar y recargar 16 bytes desde &80 (DMA_BUF) en hexadecimal
  80 $&80 = "BBC-MSX2-TEST!!"
  90 *SAVE BIN.DAT 80 +10
 100 $&80 = "***************"
 110 *LOAD BIN.DAT 80
 120 PRINT "Recargado con *LOAD: "; $&80
 130 REM Probar *SPOOL y *TYPE
 140 *SPOOL LOG.TXT
 150 PRINT "Linea capturada por *SPOOL nativo"
 160 *SPOOL
 170 PRINT "Contenido de LOG.TXT:"
 180 *TYPE LOG.TXT
 190 REM Renombrar, listar y limpiar
 200 *REN LOG.TXT LOG2.TXT
 210 *DIR
 220 *ERA BIN.DAT
 230 *ERA LOG2.TXT
 240 *CD ..
 250 *RD _TMPDIR
 260 PRINT "Prueba nativa finalizada OK."
```