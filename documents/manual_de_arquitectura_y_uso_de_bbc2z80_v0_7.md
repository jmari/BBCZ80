# Manual de Arquitectura y Uso de `bbc2z80` v0.7
**Cross-compilador de BBC BASIC (Z80) para MSX2 y MSX-DOS 2**

> **Cómo leer este manual:** Este documento está diseñado para leerse **de menos a más**, acompañándote desde tu primer programa compilado hasta las tripas del mapa de memoria del MSX2. Si solo quieres compilar tus programas hoy mismo, las **Partes I y II** te bastarán; cuando empieces a usar gráficos, ficheros, teletexto o red, pasa a la **Parte III**; y cuando quieras exprimir los 50/60 FPS o entender cómo funciona el Z80 por dentro, las **Partes IV y V** te darán el control total.

---

## Mapa de aprendizaje progresivo

| Parte | Nivel | Qué aprenderás aquí |
| :--- | :--- | :--- |
| **Parte I** | **Básico** | Qué diferencia un compilador de un intérprete, cómo preparar el entorno y cómo generar tu primer ejecutable `.COM` en cinco minutos. |
| **Parte II** | **Intermedio** | Dominar tipos de datos (`%`, coma flotante, `$`), arrays, estructuras de control, procedimientos con `RETURN`, librerías `INSTALL` y el detokenizador `.BBC`/`.LIB`. |
| **Parte III** | **Práctico MSX2** | Usar todo tu ecosistema MSX2 desde código compilado: gráficos (`GRX`/`AGX`), sonido (`SOUND`), controles (`PPI`/`INKEY`), Teletexto (`MODE &87`/`&88`), ficheros MSX-DOS 2 y red TCP/UDP (InterNestor Lite). |
| **Parte IV** | **Arquitectura** | Entender el *pipeline* interno de `bbc2z80.py`, los seis módulos de *runtime*, el mapa de memoria del Z80, el secreto crítico de la **Página 0** y el *hook* compartido `H.TIMI`. |
| **Parte V** | **Guía de campo** | Patrones de optimización para 50/60 FPS, diferencias frente al intérprete, guía de las 6 demos y resolución de problemas habituales. |

---

# PARTE I — Los cimientos (Empezando desde cero)

## 1. ¿Qué es `bbc2z80` y por qué usarlo?

Cuando ejecutas un programa `.BAS` dentro de `BBCBASIC.COM` en tu MSX2, el intérprete lee cada línea de código, descifra qué significa, busca sus variables en memoria y ejecuta la operación **una y otra vez en cada vuelta del bucle**. Es como escuchar una conferencia con un traductor simultáneo: cómodo y flexible, pero lento cuando necesitas reaccionar 50 o 60 veces por segundo.

**`bbc2z80` es un cross-compilador.** «Cross» significa que trabaja en tu ordenador moderno (Linux, macOS o Windows) para fabricar programas destinados a otra máquina (tu MSX2 con procesador Z80). En lugar de traducir sobre la marcha, traduce todo el programa una sola vez a **ensamblador Z80 nativo** y lo ensambla en un archivo `.COM` ejecutable directamente desde el prompt `A>` de MSX-DOS 2.

### Intérprete vs. Compilador `bbc2z80`

| Aspecto | Intérprete (`BBCBASIC.COM`) | Compilador (`bbc2z80` -> `.COM`) |
| :--- | :--- | :--- |
| **Velocidad de ejecución** | Limitada (~10–15 FPS en juegos complejos). | Código máquina Z80 nativo (**50/60 FPS reales**). |
| **Cómo se lanza en MSX2** | Hay que cargar `BBCBASIC.COM` y luego `RUN`. | Se ejecuta directo desde MSX-DOS 2 (`A>MIJUEGO`). |
| **Memoria disponible** | Comparte RAM con el intérprete y sus tablas. | Todo el TPA de MSX-DOS 2 es para tu programa. |
| **Drivers `LD` (`GRX`, `AGX`, `SOUND`, `PPI`, `TTX`)** | Compatibles mediante `SYS` / VDU. | **100 % compatibles** vía `EXTBIO` directo y con comprobación automática al arrancar. |
| **Coma flotante** | Paquete FPP interno de 40 bits. | Enlaza directamente el mismo `math.asm` de R.T. Russell. |
| **Flexibilidad dinámica** | Permite `EVAL`, edición interactiva y `DIM` dinámico. | Compilación estática: tamaños de arrays y buffers fijados al compilar. |

> **Idea clave:** No tienes que elegir entre la comodidad de escribir en BBC BASIC y la velocidad del ensamblador Z80. Con `bbc2z80` escribes programas limpios, legibles y mantenibles en BBC BASIC, y obtienes el rendimiento de un binario Z80 hecho a medida.

---

## 2. Tu primer `.COM` en 5 minutos

### 2.1. Qué necesitas en tu PC y en tu MSX2

1. **Python 3** (3.8 o superior) instalado en tu PC. No requiere librerías externas: `bbc2z80.py` usa solo la biblioteca estándar de Python.
2. **Ensamblador `z88dk-z80asm`**: el `Makefile` incluido lo ejecuta automáticamente dentro de Docker (`z88dk/z88dk`), de modo que no necesitas compilar herramientas nativas.
3. **El archivo `math.asm`** (del código fuente de BBC BASIC Z80) ubicado en `../src/math.asm` respecto a la carpeta del compilador (solo es necesario si tu programa utiliza números decimales/coma flotante).
4. **MSX2 / MSX2+ o openMSX** ejecutando MSX-DOS 2 o Nextor, más las librerías `.LIB` cargadas con `LD` que tu programa concreto necesite.

### 2.2. Estructura recomendada de carpetas

```text
proyecto_bbcbasic/
├── src/
│   └── math.asm              <-- Paquete flotante 40-bit (montado en Docker en modo solo lectura)
└── compiler/                 <-- Aquí descomprimes bbc2z80_v07.zip
    ├── bbc2z80.py            <-- El cross-compilador v0.7
    ├── Makefile              <-- Automatización Python + Docker z88dk-z80asm
    ├── runtime.asm           <-- Núcleo Z80 (obligatorio, siempre incluido)
    ├── runtime_grx.asm       <-- Gráficos VDU / GRX.LIB (opcional, automático)
    ├── runtime_io.asm        <-- Ficheros MSX-DOS 2 (opcional, automático)
    ├── runtime_net.asm       <-- Red TCP/UDP UNAPI (opcional, automático)
    ├── runtime_str.asm       <-- Cadenas $ (opcional, automático)
    ├── runtime_fp.asm        <-- Puente a math.asm (opcional, automático)
    └── HOLA.BAS              <-- Tus programas .BAS o .BBC
```

### 2.3. Paso a paso: de `HOLA.BAS` a `HOLA.COM`

Crea un archivo de texto llamado `HOLA.BAS` (fíjate en las mayúsculas: en Linux, el `Makefile` distingue `.BAS` de `.bas`):

```basic
10 REM Mi primer ejecutable MSX-DOS 2 compilado
20 PRINT "Hola MSX2 desde codigo Z80 nativo!"
30 s% = 0
40 FOR i% = 1 TO 100
50   s% = s% + i%
60 NEXT i%
70 PRINT "La suma de 1 a 100 es: "; s%
80 END
```

Compílalo con una sola orden en tu terminal:

```bash
make HOLA.COM
```

El `Makefile` ejecutará dos pasos automáticamente:

1. **Traducir BASIC a Z80:** `python3 ./bbc2z80.py HOLA.BAS -o HOLA.asm`
2. **Ensamblar Z80 a `.COM`:** `docker run ... z88dk-z80asm -I/bbcsrc -s -m -l -mz80 -b -oHOLA.COM HOLA.asm`

Al terminar el paso 1 verás una línea de diagnóstico muy informativa:

```text
OK -> HOLA.asm (82 lineas | GRX=0 SND=0 PPI=0 AGX=0 TTX=0 STR=0 FLT=0 IO=0 NET=0 | DIM_P0=0B)
```

Esa línea te dice **exactamente qué módulos se han incluido**: como `HOLA.BAS` solo usa enteros y texto fijo en `PRINT`, todos los indicadores están a `0`, generando un ejecutable diminuto (~1,3 KB) que ni siquiera necesita cargar librerías `LD` en tu MSX2.

### 2.4. Cómo probarlo en openMSX sin corromper discos

Copiar `.COM` a una imagen `.dsk` o `.vhd` funciona, pero si cierras openMSX antes de que MSX-DOS haga *flush* puedes dañar la tabla FAT. El método más rápido y seguro durante el desarrollo es **DirAsDisk**: abre la consola de openMSX pulsando `F10` y escribe:

```text
diska /ruta/a/tu/carpeta/compiler
```

A partir de ese momento, cada vez que ejecutes `make HOLA.COM` en Linux, el nuevo binario estará disponible al instante en la unidad `A:` de tu MSX2 virtual.

### 2.5. Uso directo de `bbc2z80.py` y opciones de línea de comandos

Aunque normalmente usarás `make`, puedes pasar opciones adicionales con `FLAGS="..."` (por ejemplo, `make TTXBROWS.COM FLAGS="--str-size 128"`) o invocar `bbc2z80.py` directamente:

| Opción | Valor por defecto | Qué hace y cuándo usarla |
| :--- | :--- | :--- |
| `input` | *(obligatorio)* | Archivo fuente `.BAS` (texto ASCII) o `.BBC`/`.LIB` (binario tokenizado). |
| `-o`, `--output` | `<input>.asm` | Ruta del archivo ensamblador `.asm` de salida (o `.BAS` si usas `--detokenize`). |
| `--fast-div` | Desactivado | Convierte `DIV` por potencias de 2 (`2, 4, 8, 16...`) en desplazamientos `SRA/RR` ultrarrápidos. Útil en juegos donde el redondeo aritmético hacia $-\infty$ en negativos no molesta. |
| `--keep-all` | Desactivado | Desactiva la eliminación de código muerto (*dead-code elimination*) para conservar incluso `PROC`/`FN` no llamados. |
| `--str-size N` | `80` | Tamaño fijo (en bytes, incluido el `NUL` final) de cada variable string y de cada slot temporal. Súbelo a `128` o `160` en aplicaciones con URLs o cabeceras HTTP largas. |
| `--net` | Desactivado | Fuerza la inclusión de `runtime_net.asm` (TCP/UDP UNAPI) aunque el código no contenga los literales `"TCP:"` o `"UDP:"` escritos de forma fija. |
| `--ttx` | Desactivado | Fuerza la comprobación de `TTX.LIB` al arrancar cuando el modo `&87`/`&88` se pasa en una variable (`MODE m%`) en lugar de como constante. |
| `--detokenize` | Desactivado | No compila: convierte un archivo binario `.BBC` o `.LIB` a texto ASCII legible `.BAS`. |

### 2.6. Entendiendo el `Makefile` sin misterio

El `Makefile` solo tiene tres ideas sencillas que conviene conocer para adaptarlo a tus propios proyectos:

```makefile
SRC_DIR    ?= $(abspath ../src)        # Carpeta donde está math.asm (montada como /bbcsrc:ro)
PROGS      ?= DEMO DEMO2 DEMO_GRX DEMO_IO DEMO_NET DEMO_TTX
RUNTIMES    = $(wildcard runtime*.asm) $(SRC_DIR)/math.asm

%.asm: %.BAS $(BBC2Z80)                # Regla 1: cualquier .BAS -> .asm con Python
	$(PYTHON) $(BBC2Z80) $(FLAGS) $< -o $@

%.asm: %.BBC $(BBC2Z80)                # Regla 2: cualquier .BBC binario -> .asm (detokeniza solo)
	$(PYTHON) $(BBC2Z80) $(FLAGS) $< -o $@

%.COM: %.asm $(RUNTIMES)               # Regla 3: cualquier .asm -> .COM con z88dk-z80asm en Docker
	$(AS) -s -m -l -mz80 -b -o$@ $<
```

* **`-v "$(SRC_DIR):/bbcsrc:ro"` y `-I/bbcsrc`:** Docker solo ve las carpetas que le montas explícitamente. Con este montaje en modo solo lectura (`:ro`), cuando un programa con coma flotante incluye `INCLUDE "math.asm"`, el ensamblador lo encuentra en `../src/math.asm` sin que tengas que duplicar archivos.
* **`-s -m -l`:** además del ejecutable `.COM`, `z88dk-z80asm` genera el mapa de símbolos (`.sym`), el mapa de memoria (`.map`) y el listado ensamblado (`.lis`), oro puro para comprobar direcciones en Página 0 o depurar en OpenMSX Debugger.
* **`make clean`:** limpia todos los `.asm`, `.COM`, `.map`, `.lis`, `.sym` y `.o` de los programas listados en `PROGS`.

---

# PARTE II — El lenguaje BBC BASIC en `bbc2z80` (Programación práctica)

## 3. Tipos de datos: la regla de oro del rendimiento en Z80

El Z80 es un procesador de 8 bits con operaciones auxiliares de 16 bits, **sin unidad hardware de coma flotante**. Por eso, en `bbc2z80` elegir bien el sufijo de cada variable marca una diferencia abismal en tamaño y velocidad.

| Sufijo | Tipo | Tamaño | Representación interna | Velocidad | Cuándo usarlo |
| :--- | :--- | :---: | :--- | :---: | :--- |
| **`%`** (`x%`, `pts%`) | Entero con signo | 2 bytes | Complemento a 2 (`-32768` a `+32767`) en `HL`. | **Máxima** (nativo Z80) | Contadores, coordenadas, física de juegos, píxeles, canales, flags. |
| *(sin sufijo)* (`d`, `pi2`) | Flotante 40-bit | 5 bytes | Formato R.T. Russell (`math.asm` FPP) en `HLH'L'C`. | Media (~10–20 veces más lento) | Trigonometría (`SIN`, `COS`, `SQR`), divisiones exactas `/`, cálculo inicial de tablas. |
| **`$`** (`nombre$`) | Cadena de texto | `STR_SIZE` bytes (80 B) | ASCII terminado en `NUL` (`00h`), longitud máx. `STR_SIZE - 1`. | Alta | Menús, rutas de disco, URLs, protocolos HTTP/Viewdata, líneas de texto. |

> **Consejo práctico (el truco de *Night Driver*):** Si tu juego necesita trigonometría o perspectiva 3D, **calcula las tablas al arrancar con variables flotantes** (usando `SIN`, `COS`, `SQR`, `/`) y guarda los resultados redondeados en arrays de enteros (`yt%(z%)`, `rw%(z%)`). Después, el bucle principal a 50/60 FPS trabajará al 100 % con enteros `%` y desplazamientos `>>`/`<<`.

### 3.1. Literales, operadores y aritmética

* **Literales numéricos:** decimales (`42`, `-17`), decimales flotantes (`3.14`, `.5`, `1.5E-2`), hexadecimales (`&FF`, `&F3E0`) y binarios (`%10100101`).
* **Booleanos:** como en BBC BASIC estándar, `TRUE` equivale a **`-1` (`&FFFF`)** y `FALSE` equivale a **`0`**.
* **Operadores enteros:** `+`, `-`, `*`, `DIV` (división entera truncada hacia cero), `MOD` (resto con el signo del dividendo), `<<` (desplazamiento izquierdo), `>>` (desplazamiento aritmético derecho con signo), y operadores bit a bit `AND`, `OR`, `EOR`, `NOT`.
* **Operadores flotantes:** `+`, `-`, `*`, `/` (siempre produce float), `^` (potencia), más las funciones de `math.asm`: `PI`, `SIN`, `COS`, `TAN`, `ASN`, `ACS`, `ATN`, `SQR`, `EXP`, `LN`, `LOG`, `DEG`, `RAD`, `ABS`, `SGN`, `INT` (suelo hacia $-\infty$).
* **Plegado de constantes (*constant folding*):** si escribes `10 * 32 + 5` o `1 / 5.4`, el compilador calcula el resultado en Python durante la compilación y genera directamente la constante final en Z80 sin gastar un solo ciclo de CPU en el MSX.
* **Operaciones de cadenas (`$`):** concatenación (`a$ + b$`), comparaciones lexicográficas (`=`, `<>`, `<`, `<=`, `>`, `>=`), `LEN`, `ASC`, `VAL` (soporta decimal, científico y hexadecimal `"&1A"`), `CHR$`, `STR$`, `STR$~` (hexadecimal), `LEFT$`, `RIGHT$`, `MID$`, `INSTR` y `STRING$`.

### 3.2. Arrays tipados y buffers crudos de memoria (`DIM`)

En BBC BASIC, la palabra clave `DIM` tiene dos usos muy distintos y `bbc2z80` soporta ambos:

1. **Arrays tipados (1D y 2D):** se escriben **con paréntesis** y tienen índice base 0 (así `DIM a%(5)` reserva 6 elementos: `0..5`):
   ```basic
   DIM yt%(63), mat%(2, 2), tabla(10), hist$(8)
   mat%(2, 1) = 21
   hist$(1) = "vtx://glasstty.com:6502"
   ```
   El tamaño de cada dimensión debe ser una constante conocida en tiempo de compilación.

2. **Buffers crudos de memoria:** se escriben **sin paréntesis** (`DIM nombre% tamaño`) y asignan a `nombre%` la dirección base de un bloque contiguo de `tamaño + 1` bytes (como en BBC BASIC):
   ```basic
   DIM buf% 159, sat% 65
   buf%?0 = 255          : REM Escribe 1 byte en buf% + 0
   buf%!2 = -1234        : REM Escribe 2 bytes (16-bit LE) en buf% + 2
   $buf%  = "MSX-DOS 2"  : REM Escribe cadena terminada en CR (0Dh)
   x% = ?&FBED           : REM Lee 1 byte de la direccion fija &FBED
   a% = !&F928           : REM Lee 2 bytes de &F928
   ```
   **Ventaja clave de `bbc2z80`:** todos los buffers `DIM buf% N` se ubican automáticamente en **Página 0 (`< 4000h`)**, para que puedas pasarlos directamente a `AGX.LIB` o `TTX.LIB` sin problemas de paginación (lo verás en detalle en el Capítulo 8).

---

## 4. Control de flujo, modularidad y librerías

### 4.1. Decisiones y bucles

`bbc2z80` soporta toda la programación estructurada de BBC BASIC V para evitar el «código espagueti»:

* **`IF` en línea:** `IF x% > 10 THEN x% = 10 ELSE x% = x% + 1` (se pueden anidar varios `IF ... ELSE IF ...`).
* **`IF` en bloque multilínea:**
  ```basic
  IF gas% <> 0 THEN
    vel% = vel% + 2
    IF vel% > 120 THEN vel% = 120
  ELSE
    vel% = vel% - 2
  ENDIF
  ```
* **`CASE ... OF`:** funciona con enteros, flotantes y **cadenas**, admitiendo múltiples valores por rama `WHEN`:
  ```basic
  CASE cmd$ OF
    WHEN "GO", "RUN" : PROCiniciar
    WHEN "QUIT", "END" : salir% = TRUE
    OTHERWISE : PRINT "Comando desconocido"
  ENDCASE
  ```
* **Bucles:** `FOR i% = 0 TO 10 STEP 2 ... NEXT` (también `FOR x = 0.0 TO 1.0 STEP 0.1` en coma flotante), `REPEAT ... UNTIL cond`, `WHILE cond ... ENDWHILE`, además de `GOTO`, `GOSUB` y `RETURN`.

### 4.2. Procedimientos (`PROC`), funciones (`FN`), `LOCAL` y `RETURN`

* **Procedimientos (`DEF PROCnombre(...) ... ENDPROC`):** no devuelven valor. El tipo de cada parámetro se deduce de su sufijo (`%`, `$` o float).
* **Funciones (`DEF FNnombre(...) ... = expr`):** el tipo devuelto depende del nombre de la función (`FNcalc%` devuelve entero, `FNtrim$` devuelve string, `FNhip` devuelve float).
* **Variables locales (`LOCAL a%, s$, f`):** guardan el valor anterior de las variables globales homónimas al entrar y las restauran automáticamente al salir —incluso si sales antes de tiempo con un `ENDPROC` o `= expr` dentro de un `IF` o `CASE`.
* **Parámetros por referencia (`RETURN`, nuevo en v0.7):** igual que en BBC BASIC V, anteponer `RETURN` a un parámetro formal hace que las modificaciones dentro del procedimiento se escriban de vuelta en la variable (o elemento de array) del llamador:
  ```basic
  DEF PROCsplit_hp(s$, def_p$, RETURN h$, RETURN p$)
    LOCAL c%
    c% = INSTR(s$, ":")
    IF c% = 0 THEN h$ = s$ : p$ = def_p$ ELSE h$ = LEFT$(s$, c%-1) : p$ = MID$(s$, c%+1)
  ENDPROC
  ```
  Al llamar a `PROCsplit_hp("glasstty.com:6502", "80", host$, port$)`, el compilador guarda el contexto previo, ejecuta el procedimiento, copia los nuevos valores de `h$` y `p$` a temporales seguros, restaura las variables formales y finalmente escribe `"glasstty.com"` en `host$` y `"6502"` en `port$`.

### 4.3. Bloques `DATA`, `READ` y `RESTORE`

Puedes mezclar enteros, flotantes y cadenas en tus líneas `DATA` y saltar a etiquetas concretas con `RESTORE 5000`. El compilador genera una tabla interna etiquetada (3 bytes por ítem: `tag 0=INT / 1=STR / 2=FLT` + palabra de 16 bits con el valor o puntero), de forma que `READ` sabe convertir automáticamente un entero en `DATA` si lo lees sobre una variable flotante o string.

### 4.4. Librerías `INSTALL`, eliminación de código muerto y archivos `.BBC` binarios

* **Inclusión estática (`INSTALL`):** cuando escribes `INSTALL "UTIL.BAS"` o `INSTALL "UTIL.LIB"`, el compilador carga ese archivo (incluso si está en formato binario tokenizado) y lo une a tu programa antes de generar el `.asm`.
* **Eliminación de código muerto (*Dead-Code Elimination*):** el compilador analiza el grafo de llamadas desde tu programa principal y **descarta automáticamente** cualquier `PROC` o `FN` de una librería que no se utilice, ahorrando valiosa memoria en tu `.COM`. Si quieres conservar todo, pasa `--keep-all`.
* **Detokenizador nativo `.BBC`/`.LIB`:** no necesitas exportar tus programas antiguos desde BBC BASIC con `*SPOOL`. `bbc2z80.py` detecta automáticamente la estructura binaria de BBC BASIC Z80 v5.0 (cabeceras de longitud + número de línea + tabla exacta de 142 tokens de `main.asm` + saltos empaquetados `TLINO` `8Dh` + preservación literal tras `REM`, `DATA` y `*`). Puedes compilar un `.BBC` directamente (`make MIJUEGO.COM`) o convertirlo a texto legible:
  ```bash
  python3 bbc2z80.py PROGRAMA.BBC --detokenize -o PROGRAMA.BAS
  ```

---

# PARTE III — Aprovechando todo el hardware del MSX2

Uno de los grandes puntos fuertes de `bbc2z80` es que **no reinventa la rueda**: se apoya directamente en las librerías residentes de tu ecosistema MSX-DOS 2 (`LD GRX.LIB`, `SOUND.LIB`, `PPI.LIB`, `AGX.LIB` y `TTX.LIB`) mediante llamadas `EXTBIO` (`FFCAh`) y en las llamadas nativas BDOS/UNAPI.

Al inicio del `.COM`, la rutina `RT_INIT` comprueba automáticamente que los drivers necesarios estén cargados en memoria. Si falta alguno, muestra un aviso claro (por ejemplo, `Falta AGX.LIB (LD AGX.LIB)`) y regresa limpiamente a MSX-DOS 2 sin colgar el ordenador.

## 5. Gráficos, Sprites, Sonido y Controles

### 5.1. Gráficos vectoriales y VDU (`GRX.LIB`, EXTBIO ID `150`)

Cuando usas comandos gráficos de BBC BASIC, `bbc2z80` activa `REQ_GRX = 1` e incluye `runtime_grx.asm`. Todo viaja por el flujo VDU hacia `GRX.LIB` (función `E = 1`):

| Comando BBC BASIC | Qué hace en `GRX.LIB` | Ejemplo |
| :--- | :--- | :--- |
| **`MODE n`** | Cambia el modo de vídeo (`VDU 22, n`). | `MODE 5` (SCREEN 5, $256 \times 212$, 16 col.) |
| **`CLS` / `CLG`** | Borra pantalla texto (`VDU 12`) o ventana gráfica (`VDU 16`). | `CLG` |
| **`OFF` / `ON`** | Oculta o muestra el cursor (`VDU 23, 1, 0/1`). | `OFF` |
| **`GCOL [a,] c`** | Acción gráfica (`0..4`) y color (`0..127` FG, `128+c` BG). | `GCOL 0, 128 + 4` |
| **`COLOUR` / `COLOR`** | 1 arg: color texto (`VDU 17`); 2 args: paleta lógica/física; **4 args: RGB MSX2 `0..7`** (`VDU 19, l, 255, r, g, b`). | `COLOUR 4, 0, 1, 4` |
| **`ORIGIN x, y`** | Desplaza el origen de coordenadas (`VDU 29, x;, y;`). | `ORIGIN 640, 512` |
| **`MOVE [BY] x, y`** | Mueve el cursor gráfico sin pintar (`PLOT 4` / `PLOT 0`). | `MOVE 100, 100` |
| **`DRAW [BY] x, y`** | Traza línea sólida hasta `(x, y)` (`PLOT 5` / `PLOT 1`). | `DRAW BY 180, 0` |
| **`LINE x1,y1,x2,y2`** | Línea directa entre dos puntos absolutos. | `LINE 20, 20, 1259, 1000` |
| **`PLOT [BY] [k,] x, y`** | Primitiva general `VDU 25, k, x;, y;` (si se omite `k`, pinta punto `69`/`65`). | `PLOT 85, 230, 320` *(triángulo relleno)* |
| **`CIRCLE [FILL] x,y,r`** | Círculo hueco (`145`) o relleno (`153`) con corrección de aspecto. | `CIRCLE FILL 640, 512, 180` |
| **`ELLIPSE [FILL] x,y,a,b`** | Elipse hueca (`193`) o rellena (`201`). | `ELLIPSE FILL 1000, 512, 150, 90` |
| **`RECTANGLE [FILL] x,y,w[,h]`** | Rectángulo hueco con *clipping* (`217`) o relleno (`97`); si falta `h`, cuadrado. | `RECTANGLE FILL 80, 740, 240, 180` |
| **`RECTANGLE [FILL] ... TO nx,ny`** | Copia (`191`) o mueve (`189`) bloques VRAM por hardware (`LMMM`). | `RECTANGLE 80,740,240,180 TO 920,740` |
| **`FILL [BY] x, y`** | Relleno *flood fill* (`PLOT 133`). | `FILL 120, 120` |
| **`POINT(x, y)`** | Función entera: lee el color del píxel (`0..254`, o `-1` si fuera de pantalla). | `c% = POINT(640, 512)` |
| **`VDU lista`** | Flujo crudo: `,` = 1 byte, `;` = 16 bits LE, `\|` = nueve ceros. | `VDU 24, 100; 100; 1179; 923;` |
| **`PRINT TAB(x[,y])`** | Posiciona el cursor (`VDU 31, x, y` o `CR` + `x` veces `VDU 9`). | `PRINT TAB(2, 22); "OK";` |
| **`WAIT [n]`** | Espera `1` o `n` VBlanks con `EI : HALT` sobre `JIFFY` (`0FC9Eh`). | `WAIT 1` |

### 5.2. Gráficos de acción y sprites a 50/60 FPS (`AGX.LIB`, ID `153`)

Para juegos arcade como *Night Driver*, las llamadas directas con `SYS 153, func, arg1, ... [TO ret1, ...]` compilan directamente a cargas en `RT_SCRAP` (en Página 0) y `CALL RT_EXTBIO`. El compilador admite hasta **8 argumentos de entrada** y múltiples variables de retorno tras `TO`:

```basic
SYS 153, 2, 1, 0                       : REM Esperar 1 VBlank
SYS 153, 22, sb%, atr%, 0, 65          : REM Subir 65 bytes de SAT a VRAM de golpe
SYS 153, 33, pts%, 3, 1, 4, 1          : REM Dibujar marcador HUD
SYS 153, 35, 0 TO rn%                  : REM Obtener numero pseudoaleatorio 16-bit
```

### 5.3. Audio PSG / SCC / FM (`SOUND.LIB`, ID `151`)

Basta usar las sentencias estándar `SOUND canal, vol, tono, duracion` y `ENVELOPE n, ...` (14 parámetros). El compilador activa `REQ_SOUND = 1`, guarda el segmento de `SOUND.LIB` devuelto en `L` al arrancar e **instala automáticamente el *hook* `H.TIMI`** para que el motor de envolventes y colas avance 50/60 veces por segundo en segundo plano, exactamente igual que en `BBCBASIC.COM`. Al terminar el programa con `END`, `RT_EXIT` desinstala el *hook* de forma segura.

### 5.4. Teclado, Joystick y Arkanoid Vaus (`INKEY` y `PPI.LIB`, ID `152`)

`bbc2z80` v0.7 ofrece **tres formas complementarias** de leer entrada, según lo que necesite tu programa:

1. **Lectura instantánea de teclas en juegos — `INKEY(-n)`:**
   * Cuando `n` es una constante negativa (como `INKEY(-99)` para Espacio o `INKEY(-113)` para ESC), el compilador traduce el código en tiempo de compilación a la dirección exacta de la matriz `NEWKEY` (`FBE5h..FBEFh`) y su máscara de bit: **6 instrucciones Z80 directas sin llamadas al sistema**.
   * Si el argumento es una variable negativa, llama a `RT_INKEY_NEG` usando la tabla `RT_INKEY_TBL`.
2. **Lectura de texto, menús y cursores — `INKEY(0)` e `INKEY(t)` (nuevo en v0.7):**
   * `INKEY(0)` consulta inmediatamente el buffer de teclado de la ROM BIOS (`CHSNS 009Ch` + `CHGET 009Fh` vía `CALSLT`). Devuelve el código ASCII/MSX (`0..255`: `13` Enter, `27` ESC, `8` Backspace, `28`/`29` cursores, `32..126` caracteres imprimibles) o **`-1`** si no hay tecla pendiente.
   * `INKEY(t)` con `t > 0` espera hasta `t` centésimas de segundo sincronizado con `JIFFY` (`0FC9Eh`), devolviendo la tecla en cuanto se pulsa o `-1` si expira el tiempo.
3. **Joystick y Arkanoid Vaus — `ADVAL(n)`:**
   * Activa `REQ_PPI = 1` y llama a `PPI.LIB` (`DEV_PPI = 152, E = 1`): `ADVAL(3)` para botones/dirección de Joystick 1, `ADVAL(5)` para dial del Vaus P1 y `ADVAL(15)` para lectura combinada dial + botón.

---

## 6. Teletexto (`MODE &87`/`&88`), Ficheros MSX-DOS 2 y Red UNAPI

### 6.1. Teletexto SAA5050 (`TTX.LIB`, ID `154`)

A partir de v0.6, `MODE &87` (SCREEN 7 progresivo) y `MODE &88` (SCREEN 7 entrelazado $512 \times 424$i con redondeo SAA5050) están integrados de forma transparente en `runtime.asm`:

* **No necesitas `GRX.LIB`:** si tu programa solo usa `MODE &87`/`&88`, `PRINT`, `TAB`, `CLS`, `OFF`, `ON`, `VDU`, `SYS 154` y `MODE 0`/`1`, el compilador genera **`GRX=0 TTX=1`**. Solo tienes que cargar `LD TTX.LIB`.
* **Parpadeo hardware automático:** en `MODE &87`, el *hook* `H.TIMI` alterna automáticamente `VDP R#2` entre `1Fh` (38 ticks ON) y `3Fh` (12 ticks OFF). En `MODE &88` (`RG9SAV` bit 3 = 1) el parpadeo en `R#2` se desactiva solo para no interferir con el entrelazado hardware.
* **Protección de secuencias VDU (`RT_VDU_ARGC`):** `RT_VDU_BYTE` cuenta los bytes de parámetro de cada comando VDU (`0..31`), por lo que hacer `PRINT TAB(22, 8)` envía los 3 bytes `31, 22, 8` intactos a `TTX.LIB` sin confundir el `22` con `VDU 22` (`MODE`).
* **Función `MODE`:** puedes consultar el modo activo en cualquier expresión (`m% = MODE`), devolviendo `&87` (`135`), `&88` (`136`) o `(SCRMOD)`.
* **Charset UK vs. Español (ETS 300 706):** recuerda que al activar el juego español (`SYS 154, 16, 3`, bit 1 = 1), varios signos ASCII se remapean según la norma europea (`#` -> `ç`, `[` -> `á`, `]` -> `í`, `|` -> `ñ`, `\` -> `é`, `}` -> `ú`).
* **Salida limpia:** cambiar a `MODE 0` (40 cols) o `MODE 1` (80 cols) —o finalizar con `END`— llama automáticamente a `TTX.LIB` `FUNC_EXIT` (`E = 3`) y, si no está `GRX.LIB`, restaura `SCREEN 0` mediante la ROM BIOS `CHGMOD` (`005Fh`).

### 6.2. Ficheros nativos MSX-DOS 2 (`runtime_io.asm`)

Funciona directamente sobre llamadas nativas BDOS de MSX-DOS 2 / Nextor (`43h–4Ah, 5Fh`), **sin necesitar ningún driver `LD`**, con soporte de subdirectorios (convierte `/` en `\`), hasta **7 canales simultáneos (`1..7`)** y cierre + volcado `_FLUSH` automático en `RT_EXIT`:

| Sentencia / Función | Descripción |
| :--- | :--- |
| **`ch% = OPENIN(ruta$)`** | Abre archivo existente en solo lectura (`_OPEN`, modo 1). Devuelve `1..7` o `0` si no existe. |
| **`ch% = OPENOUT(ruta$)`** | Crea o sobrescribe archivo R/W (`_CREATE`). Devuelve `1..7` o `0` si hay error. |
| **`ch% = OPENUP(ruta$)`** | Abre archivo existente R/W (`_OPEN` modo 0, con *fallback* a solo lectura si es `.RDONLY`). |
| **`b% = BGET#ch%`** | Lee 1 byte (`0..255`), o `0` al llegar a EOF. |
| **`BPUT#ch%, b%`** | Escribe 1 byte (`b% AND 255`). |
| **`BPUT#ch%, s$ [;]`** | Escribe toda la cadena en bloque; añade `LF` (`0Ah`) salvo que pongas `;` al final. |
| **`l$ = GET$#ch%`** | Lee una línea completa (ignora `CR` `0Dh`, corta en `LF` `0Ah`, `NUL` o EOF). |
| **`e% = EOF#ch%`** | Devuelve `-1` (`TRUE`) si `PTR# >= EXT#` o canal cerrado; `0` si quedan bytes. |
| **`t% = EXT#ch%`** | Devuelve el tamaño del archivo en bytes (16 bits bajos) sin alterar el puntero actual. |
| **`p% = PTR#ch%` / `PTR#ch% = n%`** | Lee o mueve el puntero de lectura/escritura a cualquier posición (`0..65535`). |
| **`CLOSE#ch%`** | Cierra el canal indicado (o **todos los canales** de disco y red si `ch% = 0`) y ejecuta `_FLUSH`. |

### 6.3. Red TCP/IP y UDP UNAPI (`runtime_net.asm`)

Si tienes una pila TCP/IP UNAPI activa en tu MSX2 (**InterNestor Lite 2.0**, **GR8NET**, **MSXPi** o cartucho ROM UNAPI), puedes abrir conexiones TCP y UDP con exactamente los mismos comandos de ficheros:

```basic
ch% = OPENUP("TCP:example.com:80")
IF ch% = 0 THEN PRINT "Sin red UNAPI" : END
BPUT#ch%, "GET / HTTP/1.0" + CHR$(13)
BPUT#ch%, "Host: example.com" + CHR$(13)
BPUT#ch%, CHR$(13)
l1$ = GET$#ch%
CLOSE#ch%
```

* **Detección automática:** si el código contiene `"TCP:"` o `"UDP:"`, el compilador activa `REQ_NET = 1` y `REQ_IO = 1`. Si construyes el prefijo dinámicamente, pasa `--net`.
* **Canales virtuales `128..129` (`80h..81h`):** hasta **2 sockets simultáneos** conviven sin conflicto con los 7 canales de disco (`1..7`). `runtime_io.asm` inspecciona el bit 7 del canal para despachar a disco o a red.
* **Resolución DNS e IPv4 literal:** si pasas una IP (`UDP:192.168.1.1:7`), se parsea al instante sin consulta DNS; si pasas un dominio (`TCP:glasstty.com:6502`), se resuelve vía `TCPIP_DNS_Q`/`TCPIP_DNS_S`.
* **Sondeo no bloqueante y búferes:** `EXT#ch%` vacía primero cualquier envío pendiente y devuelve cuántos bytes hay listos para leer sin bloquear el programa (vital para clientes interactivos como `TTXBROWS`). En TCP, `BPUT#` vacía el buffer TX de 64 B al recibir `LF` (`0Ah`) o al llenarse; en UDP, los bytes se agrupan en un solo datagrama hasta que lees o cierras. Pulsar **`ESC`** aborta cualquier espera de red (`NET_CHK_ESC` lee directamente `NEWKEY_ROW7` en `0FBECh`).

---

# PARTE IV — Bajo el capó: Arquitectura interna

## 7. El viaje de tu código (*Pipeline* de compilación)

Cuando ejecutas `make PROG.COM`, tu archivo atraviesa seis etapas bien definidas:

```text
  [.BAS ASCII o .BBC/.LIB binario]
                 |
                 v
  +----------------------------------------------+
  | 1. Carga + Detokenizador + INSTALL estático  |  bbc2z80.py
  +----------------------+-----------------------+
                         v
  +----------------------------------------------+
  | 2. Prescan (REQ_*, DATA, DIM, Dead-Code)     |  bbc2z80.py
  +----------------------+-----------------------+
                         v
  +----------------------------------------------+
  | 3. Lexer + Parser AST + Constant Folding     |  bbc2z80.py
  +----------------------+-----------------------+
                         v
  +----------------------------------------------+
  | 4. Generador Z80 (HL / pila / HLH'L'C)       |  bbc2z80.py -> PROG.asm
  +----------------------+-----------------------+
                         v
  +----------------------------------------------+
  | 5. Ensamblado + INCLUDE selectivo runtimes   |  z88dk-z80asm (Docker)
  +----------------------+-----------------------+
                         v
             [PROG.COM + .sym + .map]
```

### 7.1. Convenciones internas de registros y evaluación

* **Expresiones enteras (`INT`):** toda subexpresión entrega su resultado de 16 bits con signo en **`HL`**. En operaciones binarias (`izq + der`), el lado izquierdo se apila (`PUSH HL`), se evalúa el lado derecho en `HL`, se recupera el izquierdo en `DE` (`POP DE`) y se opera. Los casos frecuentes (`+1`, `-1`, `*2/*4/*8/*16`, `<<`, `>>`, `AND/OR/EOR` con constante) evitan la pila y generan instrucciones directas (`INC HL`, `ADD HL, HL`, `SRA H / RR L`).
* **Expresiones de cadena (`STR`):** toda expresión string devuelve en **`HL`** un puntero a una cadena terminada en `NUL` (`00h`), ya sea una variable (`S_nombre`), un literal (`STR_n`) o uno de los **8 slots temporales rotativos** de `RT_STR_POOL`.
* **Expresiones flotantes (`FLT`):** siguen la convención exacta del paquete `FPP` de R.T. Russell (`math.asm`): el acumulador flotante de 40 bits reside en **`HLH'L'C`** (4 bytes de mantisa con signo en bit 7 de `H` + 1 byte de exponente sesgado en `C`, con `C = 0` indicando entero de 32 bits). El segundo operando va en `DED'E'B`, y los temporales se apilan mediante `RT_FP_PUSH` (6 bytes en la pila Z80).
* **Bloques de ensamblador *inline* (`[ OPT ... ]`):** si necesitas escribir unas líneas directas a puertos VDP (por ejemplo, activar sprites $32 \times 32$ `MAG=1` en `VDP R#1`), puedes incluir bloques `[ OPT 0 ... ]` en tu `.BAS`. El compilador adapta automáticamente los literales `&F3E0` -> `0F3E0h` y las etiquetas locales `.bucle` -> `INL_bucle:`.

### 7.2. Ejemplo real: cómo traduce `bbc2z80` una línea de BASIC a Z80

Para ver de forma tangible qué ocurre «bajo el capó», fíjate en cómo se traduce una fórmula típica de juego (como el cálculo horizontal 3D de *Night Driver*):

**Código fuente en BBC BASIC:**
```basic
x% = 128 + ((cv% * cf%(z%)) >> 4)
```

**Ensamblador Z80 generado por `bbc2z80.py`:**
```z80
    LD      HL, 0080h          ; 128 -> HL
    PUSH    HL                 ; Guardar operando izquierdo en la pila Z80
    LD      HL, (V_cv_i)       ; Leer variable entera cv%
    PUSH    HL                 ; Guardar cv%
    LD      HL, (V_z_i)        ; Leer índice z%
    ADD     HL, HL             ; z% * 2 (cada entero ocupa 2 bytes)
    LD      DE, ARR_cf_i       ; Base del array cf%()
    ADD     HL, DE             ; HL = dirección de cf%(z%)
    LD      E, (HL)            ; Leer byte bajo
    INC     HL
    LD      D, (HL)            ; Leer byte alto
    EX      DE, HL             ; HL = cf%(z%)
    POP     DE                 ; DE = cv%
    CALL    RT_MUL16           ; HL = cv% * cf%(z%)
    LD      B, 4
    CALL    RT_SAR16           ; Desplazamiento aritmético derecho >> 4
    POP     DE                 ; DE = 128
    ADD     HL, DE             ; HL = 128 + ((cv% * cf%(z%)) >> 4)
    LD      (V_x_i), HL        ; Guardar resultado en x%
```

Observa dos detalles clave de este código:
1. **Cero búsquedas en tiempo de ejecución:** las variables `V_cv_i`, `V_z_i`, `V_x_i` y el array `ARR_cf_i` ya son direcciones fijas de memoria resueltas por el ensamblador.
2. **Multiplicación por tamaño de elemento optimizada:** para un array de enteros (`2` bytes), el compilador emite un solo `ADD HL, HL` (11 ciclos) en lugar de llamar a `RT_MUL16`; para floats (`5` bytes) emite `ADD HL,HL / ADD HL,HL / ADD HL,DE`.

---

## 8. Mapa de memoria MSX-DOS 2 y el secreto de la Página 0

Esta es la pieza arquitectónica más importante de `bbc2z80`. Entenderla te ahorrará horas de depuración en MSX2.

### 8.1. Cómo divide el MSX2 sus 64 KB de direcciones

El procesador Z80 solo puede direccionar 64 KB a la vez, divididos en **cuatro páginas de 16 KB**:

| Página | Direcciones | Uso habitual en MSX-DOS 2 |
| :---: | :---: | :--- |
| **Página 0** | `0000h – 3FFFh` | `0000h–00FFh`: sistema MSX-DOS (`BDOS 0005h`, `CALSLT 001Ch`, `DMA 0080h`).<br>**`0100h–3FFFh`: inicio de tu `.COM` (~15,75 KB SIEMPRE visibles).** |
| **Página 1** | `4000h – 7FFFh` | **Zona conmutable:** aquí carga `ld.com` los drivers `GRX`, `AGX`, `SOUND`, `PPI`, `TTX`, y aquí mapea InterNestor Lite su pila TCP/IP al ser invocado. |
| **Página 2** | `8000h – BFFFh` | Continuación del código/datos de tu `.COM` (permanece visible durante llamadas `EXTBIO` a Página 1). |
| **Página 3** | `C000h – FFFFh` | Pila Z80 (`SP` baja desde ~`D800h`), variables del sistema MSX (`NEWKEY`, `JIFFY`, `SCRMOD`, `RG2SAV`, `RG9SAV`), RAM Helper UNAPI y ganchos (`EXTBIO FFCAh`, `H.TIMI FD9Fh`). |

### 8.2. El problema de Página 1 (y cómo lo resuelve `bbc2z80`)

Imagina que tu `.COM` mide 20 KB y tus buffers (`DIM buf% 159`, `NET_RX_POOL`) se hubieran guardado al final del programa, en `4B50h` (**Página 1**). Cuando llamas a `SYS 153, 22, buf%, ...` (`AGX.LIB`) o a `TCPIP_TCP_RCV` (InterNestor Lite):

1. El gestor `EXTBIO` o el RAM Helper **conmuta la Página 1 (`4000h–7FFFh`)** para hacer visible el código del driver.
2. El driver intenta leer tus datos en `4B50h`… ¡pero en `4B50h` ya no está tu buffer, sino el propio código máquina del driver!
3. Resultado: en pantalla aparece basura repetida (código Z80 subido a VRAM) o los paquetes TCP se pierden.

**La solución estructural de `bbc2z80`:** el compilador ordena físicamente el `.asm` para garantizar que **todo lo que debe leer o escribir un driver externo reside siempre en Página 0 (`0100h–3FFFh`)**:

```text
  0100h +----------------------------------------------------------+
        | Arranque: CALL RT_INIT / LD RT_DATA_PTR / JP PROG_START  |
        +----------------------------------------------------------+
        | runtime.asm (EXTBIO, H.TIMI ISR, RT_SCRAP, VDU/TTX)      |  <-- SIEMPRE EN
        +----------------------------------------------------------+      PÁGINA 0
        | BUF_* (Todos los buffers DIM buf% N)                     |      (< 4000h)
        +----------------------------------------------------------+      Visible para
        | runtime_net.asm (si REQ_NET=1: buffers RX/TX/PAR UNAPI)  |      todos los
        +----------------------------------------------------------+      drivers P1!
        | runtime_grx.asm / runtime_io.asm / runtime_str.asm       |
        | runtime_fp.asm + math.asm (solo si se usan)              |
        +----------------------------------------------------------+
        | PROG_START: Código Z80 compilado de tu programa .BAS     |  (puede cruzar
        +----------------------------------------------------------+   4000h a P1/P2
        | Cadenas literales, constantes float, tabla DATA          |   sin problema)
        +----------------------------------------------------------+
        | Variables (V_*, F_*, S_*) y Arrays estáticos (ARR_*)     |
        +----------------------------------------------------------+
```

> **Comprobación de seguridad:** Si la suma de tus buffers `DIM` supera los 12.000 bytes, `bbc2z80.py` te muestra un aviso automático para que verifiques en el archivo `.sym` que `BUF_*` y `NET_DBG_RX` quedan por debajo de `$4000`.

### 8.3. Los 6 módulos de *runtime* (inclusión selectiva)

`bbc2z80` nunca infla tu binario con código que no usas. Cada módulo entra solo cuando su indicador `REQ_*` vale `1`:

| Módulo | Indicador | Activación automática | Qué aporta |
| :--- | :---: | :--- | :--- |
| **`runtime.asm`** | *(siempre)* | Siempre incluido. | `RT_INIT`, `RT_EXIT`, `EXTBIO`, `H.TIMI` (`SOUND` + `TTX`), `RT_VDU_BYTE`, `INKEY` (`<0` y `>=0`), `ADVAL`, aritmética 16-bit y `DATA`. |
| **`runtime_grx.asm`** | `REQ_GRX` / `VDU` / `TAB` | Comandos `GCOL`, `COLOUR`, `PLOT`, `LINE`, `CIRCLE`, `ELLIPSE`, `RECTANGLE`, `POINT`, `VDU`, `TAB`. | Envoltorios compactos sobre `RT_VDU_BYTE` (~300 B). |
| **`runtime_io.asm`** | `REQ_IO` | `OPENIN`, `OPENOUT`, `OPENUP`, `BGET#`, `BPUT#`, `GET$#`, `EOF#`, `EXT#`, `PTR#`, `CLOSE#`. | Gestión de 7 canales MSX-DOS 2 + despacho por bit 7 a red. |
| **`runtime_net.asm`** | `REQ_NET` | Literales `"TCP:"` / `"UDP:"` o flag `--net`. | Pila TCP/UDP UNAPI en Página 0 (2 sockets, DNS, IPv4, `ESC`). |
| **`runtime_str.asm`** | `REQ_STR` | Variables `$`, funciones de cadena o `VAL`. | Pool temporal de 8 slots (`RT_STR_POOL`) + pila `LOCAL`/parámetros de 20 slots (`RT_STR_SAVESTK`). |
| **`runtime_fp.asm` + `math.asm`** | `REQ_FLOAT` | Variables sin sufijo, literales decimales, `/`, `^`, `PI`, `SIN`/`COS`/`SQR`... | Enlace 40-bit a `FPP` de R.T. Russell + `VAL("&XXXX")` autocontenido. |

### 8.4. El *hook* `H.TIMI` compartido (`RT_IRQ_ISR`)

En MSX, la interrupción vertical `H.TIMI` (`FD9Fh`) salta 50 veces por segundo (PAL) o 60 (NTSC). `runtime.asm` instala un único gancho `RST 30h` (`F7h`) apuntando a `RT_IRQ_ISR` en Página 0 cuando `REQ_SOUND = 1` o `REQ_TTX = 1`:

1. **Bloque Teletexto (sin tocar el mapper):** si `TTX_FLASH_EN = 1`, `SCRMOD = 7` y `RG9SAV` bit 3 = 0 (`MODE &87`), decrementa `TTX_FL_CNT` y al llegar a 0 alterna `VDP R#2` entre `1Fh` (38 ticks) y `3Fh` (12 ticks) bajo `DI`.
2. **Bloque Audio `SOUND.LIB`:** si `RT_HAS_SND = 1`, comprueba que el slot actual en Página 1 coincide con `RAMAD1` (incluso en subslots expandidos vía `SLTTBL`), guarda el segmento actual con `GET_P1`, mapea `RT_SND_SEG` con `PUT_P1`, llama a `TICK_CHANNELS_P1` (`4054h`) y restaura el segmento original.
3. **Encadenado limpio:** salta a los 5 bytes guardados en `RT_OLD_HTIMI` para no interferir con el reloj del sistema ni con otros drivers residentes.

---

# PARTE V — Guía de campo, optimización y solución de problemas

## 9. Patrones de optimización y buenas prácticas

1. **Separa inicialización (float) de bucle caliente (enteros `%`):** usa `math.asm` para precalcular tablas de senos, perspectivas o trayectorias en arrays `DIM tbl%(63)` al inicio; dentro del `REPEAT ... UNTIL` principal usa únicamente variables `%`.
2. **Sustituye divisiones por desplazamientos:** `x% >> 2` compila a 2 pares `SRA H / RR L` (~32 ciclos) frente a `RT_DIV16` (~400 ciclos). Si mantienes `DIV` por potencias de 2, compila con `FLAGS="--fast-div"`.
3. **Ajusta `--str-size` según el tipo de programa:** en juegos pequeños el defecto (`80` bytes) ahorra memoria; en navegadores o clientes HTTP (`TTXBROWS`) que arman cabeceras concatenadas en `req$`, usa `FLAGS="--str-size 128"` para evitar truncados.
4. **Cuidado con funciones sin sufijo `%`:** en BBC BASIC, escribir `DEF FNedit_url` (sin `%`) declara una función **flotante**, arrastrando `math.asm` (~3,6 KB) aunque solo devuelva `TRUE`/`FALSE`. Si la función devuelve un entero o booleano, nómbrala siempre **`DEF FNedit_url%`** para ahorrar memoria y ciclos.
5. **Revisa el mapa de símbolos `.sym`:** `make` genera `PROG.sym` automáticamente. Puedes comprobar en un segundo que tus buffers críticos están en Página 0:
   ```bash
   grep -E "BUF_|NET_DBG_RX" MIPROG.sym
   ```
   Todas esas direcciones deben ser estrictamente menores que `$4000`.

---

## 10. Límites conocidos, demos del kit y resolución de problemas

### 10.1. Qué NO soporta (o funciona distinto a `BBCBASIC.COM`)

| Característica | Estado en `bbc2z80` v0.7 | Alternativa recomendada |
| :--- | :--- | :--- |
| `EVAL("expr")` | No soportado (es un compilador estático). | Usa `CASE ... OF` o funciones `FN`. |
| `INPUT "x="; a%` | No implementado como sentencia bloqueante. | Usa un mini-editor con `INKEY(0)` (como `FNedit_url` en `TTXBROWS`). |
| `RND` / `TIME` | No implementados de serie. | `SYS 153, 35, 0 TO rn%` (`AGX.LIB`) para PRNG rápido; `!&FC9E` para leer `JIFFY`. |
| Arrays de 3+ dimensiones | Máximo 1D y 2D con tamaño constante. | Aplana índices (`arr%(z% * 64 + y%)`). |
| Límites de concurrencia | Máx. **7 ficheros** disco (`1..7`), **2 sockets** red (`128..129`), **20 niveles** `RT_STR_SAVESTK`, **8 temporales** `RT_STR_POOL`. | Cierra canales con `CLOSE#ch%` cuando no los necesites; evita anidar >20 `LOCAL s$` simultáneos. |

### 10.2. Las 6 demos incluidas en el kit (tu batería de pruebas)

| Demo | Drivers necesarios | Qué verifica |
| :--- | :--- | :--- |
| **`DEMO.BAS`** (+ `LIBTEST.BAS`) | `LD AGX.LIB` | Enteros 16-bit, `FOR`, `LOCAL`, `INSTALL`, *dead-code elimination*, `DIV`/`MOD`, `<<`/`>>`, `DATA`/`READ`, buffers `?`/`!`, `SYS 153`. |
| **`DEMO2.BAS`** | *(ninguno)* | Arrays 1D/2D, `CASE` (entero/string), bloque `IF..ENDIF`, cadenas completas (`CHR$`, `LEFT$`, `RIGHT$`, `MID$`, `INSTR`, `STR$~`, `VAL`), coma flotante 40-bit (`math.asm`). |
| **`DEMO_GRX.BAS`** | `LD GRX.LIB` | `MODE 5`, paleta RGB 4-args, `CLG`, `RECTANGLE [FILL] [TO]`, `LINE`, `CIRCLE`, `ELLIPSE`, `PLOT 85`, `ORIGIN`, `POINT(x,y)`, `VDU 4/5`, `TAB(x,y)`, `WAIT`. |
| **`DEMO_IO.BAS`** | *(ninguno)* | `OPENIN`/`OPENOUT`/`OPENUP`, `BGET#`, `BPUT#` (byte y string con/sin `;`), `GET$#`, `EXT#`, `PTR#` (seek), `EOF#`, `CLOSE#0` y auto-cierre al salir. |
| **`DEMO_NET.BAS`** | Pila UNAPI (INL 2.0) | Cliente TCP HTTP con DNS, cliente UDP con IPv4 literal, `EXT#` no bloqueante y escritura simultánea en disco MSX-DOS 2. |
| **`DEMO_TTX.BAS`** | `LD TTX.LIB` | `MODE &87` progresivo con parpadeo hardware `R#2`, charset español (`SYS 154, 16, 3`), escape `TAB(22,8)`, cambio en vivo a `MODE &88`, `m% = MODE` y retorno limpio a `MODE 0`. |

### 10.3. Diagnóstico rápido de errores frecuentes

| Síntoma / Error | Causa más probable | Solución |
| :--- | :--- | :--- |
| `make: No rule to make target 'PROG.COM'` | El archivo se llama `prog.bas` (minúsculas) o falta la regla `%.COM: %.asm` en el `Makefile`. | Renombra el fuente a `PROG.BAS` (o `PROG.BBC`) y usa el `Makefile` del kit v0.7. |
| `undefined symbol: FPP` | Docker no encuentra `../src/math.asm`. | Comprueba `SRC_DIR ?= $(abspath ../src)` en el `Makefile` y que `math.asm` existe en minúsculas. |
| Basura en pantalla al usar `SYS 153, 22` (`AGX`) o fallos UNAPI | Algún buffer de datos cayó en Página 1 (`>= 4000h`). | Declara buffers de transferencia con `DIM buf% N` (sin paréntesis) para que `bbc2z80` los ubique en Página 0; verifica en `.sym`. |
| El programa ignora el teclado o se cuelga esperando tecla | Usar una versión anterior a v0.7 con `INKEY(0)`. | Actualiza a `bbc2z80` v0.7 (`bbc2z80.py` + `runtime.asm` v0.7), que implementa `INKEY(0)`/`INKEY(t)` vía BIOS `CHSNS`/`CHGET`. |
| Cadenas corruptas o cuelgues en procedimientos anidados con `LOCAL s$` | `RT_STR_SAVESTK` lleno (versión anterior a v0.7) o cadena > `STR_SIZE - 1`. | Usa `runtime_str.asm` v0.7 (20 slots) y sube `--str-size 128` si manejas cadenas largas. |
| Caracteres raros (`ç`, `á`, `í`) en Teletexto `MODE &87`/`&88` | Charset español ETS 300 706 activo (`SYS 154, 16, 3`). | Es el comportamiento correcto de la norma Teletexto: usa `(` `)` en lugar de `[` `]` o cambia a UK (bit 1 = 0). |
| `Falta GRX.LIB` / `TTX.LIB` / `AGX.LIB` al ejecutar | El driver residente no estaba cargado en MSX-DOS 2. | Ejecuta `LD <DRIVER>.LIB` antes de lanzar tu `.COM`. |