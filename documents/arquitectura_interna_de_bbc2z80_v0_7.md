# Arquitectura Interna de `bbc2z80.py` v0.7
**Guía para leer, entender y modificar el código fuente del cross-compilador**

Este documento explica **cómo está programado por dentro `bbc2z80.py` v0.7** y cómo colabora con los seis módulos de *runtime* en ensamblador Z80 (`runtime*.asm`). A diferencia del manual de uso, aquí el foco está en las **estructuras de datos de Python, el flujo de ejecución, la generación de código Z80 y las decisiones de diseño**.

---

## 1. Visión general: un compilador en un solo archivo

Todo el cross-compilador vive en **`bbc2z80.py`** (~1.100 líneas de Python 3 puro, sin dependencias externas). Su diseño sigue el patrón clásico de un **compilador de una pasada con pre-escaneo**:

```text
                        bbc2z80.py (entrada: .BAS / .BBC)
                                        │
                                        ▼
  ┌─────────────────────────────────────────────────────────────────────────┐
  │  1. load_source()                                                       │
  │     - Lee bytes del archivo fuente                                      │
  │     - Si is_tokenized_bbc(raw) -> detokenize_bbc(raw)                   │
  │     - Expande INSTALL "lib.bas" / "lib.lib" recursivamente              │
  │     - Devuelve self.lines: List[Tuple[int, str]]  (linea, texto)        │
  └─────────────────────────────────────┬───────────────────────────────────┘
                                        │
                                        ▼
  ┌─────────────────────────────────────────────────────────────────────────┐
  │  2. prescan()                                                           │
  │     - Recolecta DATA / RESTORE / GOTO / GOSUB                           │
  │     - Registra firmas DEF PROC / DEF FN (incluyendo parametros RETURN)  │
  │     - Registra arrays DIM a%(N) / mat%(R,C) en self.arrays              │
  │     - Activa banderas REQ_GRX, REQ_SND, REQ_PPI, REQ_AGX, REQ_TTX,      │
  │       REQ_IO, REQ_NET, REQ_STR, REQ_FLOAT                               │
  │     - Ejecuta eliminacion de codigo muerto (grafo de llamadas BFS/DFS)  │
  └─────────────────────────────────────┬───────────────────────────────────┘
                                        │
                                        ▼
  ┌─────────────────────────────────────────────────────────────────────────┐
  │  3. Bucle principal en compile_file()                                   │
  │     Por cada (ln, body) en self.lines:                                  │
  │       - Si es bloque [ OPT ... ]: convert_bbc_asm_line() -> emit()      │
  │       - Si no: tokenize_expr_line() -> compile_stmts()                  │
  │            * Parser (descenso recursivo) construye AST de Expr          │
  │            * fold_expr() simplifica constantes en tiempo de compilacion │
  │            * gen_expr_as() / _gen_int_expr() / _gen_flt_expr() /        │
  │              _gen_str_expr() emiten instrucciones Z80 en body_out       │
  └─────────────────────────────────────┬───────────────────────────────────┘
                                        │
                                        ▼
  ┌─────────────────────────────────────────────────────────────────────────┐
  │  4. Ensamblaje del .asm final (en orden critico de memoria MSX-DOS 2)   │
  │     - Cabecera ORG 0100h + constantes EQU (REQ_*, STR_SIZE)             │
  │     - Arranque: CALL RT_INIT / LD RT_DATA_PTR / JP PROG_START           │
  │     - PAGINA 0: runtime.asm -> BUF_* -> runtime_net.asm                 │
  │     - Modulos opcionales: grx / io / str / fp + math.asm                │
  │     - PROG_START: body_out + JP RT_EXIT                                 │
  │     - Seccion de datos: STR_*, FLT_*, DATA_*, V_*, F_*, S_*, ARR_*      │
  └─────────────────────────────────────────────────────────────────────────┘
```

---

## 2. Estructuras de datos clave en `bbc2z80.py`

Si entiendes estas clases y diccionarios, entiendes el 80 % del compilador:

### 2.1. Tokens y árbol sintáctico (AST)

* **`Tok(kind, val)`:** token léxico con tipo (`"KW"`, `"ID"`, `"NUM"`, `"FLT"`, `"STR"`, `"OP"`).
* **Nodos del AST (`Expr`):**
  * `Num(val)` — entero 16 bits con signo (`%` o constante sin punto).
  * `Flt(val)` — constante en coma flotante Python (se codifica a 40 bits al emitir).
  * `StrLit(val)` — literal de cadena.
  * `Var(name)` — variable escalar; su tipo se deduce por sufijo con `var_type(name)`.
  * `ArrRef(name, indices)` — acceso a array 1D o 2D (`yt%(z%)`, `m%(r%, c%)`).
  * `Unary(op, expr)` — `-`, `NOT`, `?`, `!`, `$`.
  * `Bin(op, left, right)` — operadores aritméticos, lógicos, relacionales e indirección (`buf%?off%`).
  * `CallFn(name, args)` — llamada a función de usuario `FNnombre(...)`.
  * `Builtin(name, args, hex_flag)` — funciones integradas (`SIN`, `LEN`, `INKEY`, `POINT`, `OPENIN`, `BGET#`, etc.).

### 2.2. Estado del compilador (`BBCCompiler`)

| Atributo | Tipo | Función interna |
| :--- | :--- | :--- |
| `self.int_vars`, `flt_vars`, `str_vars` | `Set[str]` | Variables descubiertas; se declaran al final como `V_*`, `F_*`, `S_*`. |
| `self.dims` | `Dict[str, int]` | Buffers crudos `DIM buf% N`; se emiten en **Página 0** como `BUF_*`. |
| `self.arrays` | `Dict[str, ArrayInfo]` | Arrays 1D/2D (`typ`, `dims`, `sym`) emitidos al final como `ARR_*`. |
| `self.procs` | `Dict[str, ProcInfo]` | Tabla de `PROC:<nombre>` y `FN:<nombre>` con parámetros, flags `RETURN` y bit `called`. |
| `self.strings` / `self.floats` | `Dict` | Deduplicación de literales `STR_n` y constantes 40-bit `FLT_n`. |
| `self.for_stack`, `rep_stack`, `whl_stack` | `List` | Pilas de contexto para emparejar `FOR/NEXT`, `REPEAT/UNTIL`, `WHILE/ENDWHILE`. |
| `self.if_stack`, `case_stack` | `List` | Pilas para bloques multilínea `IF..ELSE..ENDIF` y `CASE..WHEN..ENDCASE`. |
| `self.req_*` | `bool` | Banderas que deciden qué archivos `runtime_*.asm` se incluyen y qué drivers comprueba `RT_INIT`. |

---

## 3. El detokenizador `.BBC` / `.LIB`

Ubicado al principio de `bbc2z80.py`, se ejecuta automáticamente dentro de `load_source()` o en solitario con `--detokenize`:

```text
  raw (bytes)
     │
     ▼
  is_tokenized_bbc(raw)
     │  Comprueba cadena valida: [len][lo][hi][payload...][0Dh] ... [00h]
     ├── False ──> Decodifica como texto ASCII/Latin-1 normal
     │
     └── True  ──> detokenize_bbc(raw)
                      │
                      ▼
                   Por cada linea:
                     - Lee lnum (16-bit LE) y payload
                     - Respeta comillas ("...") y literales tras REM / DATA / *
                     - Si byte == 8Dh (TLINO): decode_tlino(b1, b2, b3)
                     - Si byte in BBC_TOKENS (142 tokens de main.asm): expande palabra
                     - Inserta espacios si venian pegados (ej. 1TO -> 1 TO)
```

---

## 4. El analizador de expresiones (`Parser`) y `fold_expr()`

`Parser` es un **parser de descenso recursivo** donde la precedencia de operadores queda codificada en la propia cadena de llamadas:

```text
parse_expr()
  └── fold_expr( parse_or() )        ; OR, EOR
        └── parse_and()              ; AND
              └── parse_cmp()        ; =, <>, <, <=, >, >=
                    └── parse_add()  ; +, -
                          └── parse_mul()     ; *, /, <<, >>, DIV, MOD
                                └── parse_pow()       ; ^ (asociativo a la derecha)
                                      └── parse_unary()     ; -, +, NOT, ?, !, $
                                            └── parse_indir()     ; base?off, base!off
                                                  └── parse_primary()
                                                        (Num, Flt, StrLit, Var, ArrRef,
                                                         Builtins, FN, (expr))
```

Inmediatamente después de construir el árbol, `fold_expr()` lo recorre de abajo arriba (*bottom-up*):
* Si un operador binario tiene dos constantes (`Num` y `Num`, o `Flt` y `Flt`, o `StrLit` y `StrLit`), lo sustituye por un único nodo constante.
* Lo mismo aplica a unarios (`-5`, `NOT 0`) y funciones puras (`ABS`, `SGN`, `INT`, `LEN`, `ASC`).

---

## 5. Flujo de `prescan()` y eliminación de código muerto

Antes de emitir una sola instrucción Z80, `prescan()` recorre `self.lines` dos veces:

1. **Primera pasada (inventario):**
   * Recolecta `DATA` (guardando `(tipo, valor)`), `RESTORE <ln>`, `GOTO <ln>` y `GOSUB <ln>`.
   * Registra cada `DEF PROC` / `DEF FN` en `self.procs`, anotando qué parámetros llevan la palabra clave `RETURN` en `param_returns`.
   * Registra las dimensiones constantes de arrays en `self.arrays` (`_prescan_dim`).
   * Detecta qué librerías y *runtimes* se necesitan (`req_grx`, `req_ttx`, `req_sound`, `req_ppi`, `req_agx`, `req_io`, `req_net`, `req_str`, `req_float`).
   * Detecta si hay literales `"TCP:"` o `"UDP:"` en cualquier cadena para activar `req_net = True`.
2. **Segunda pasada (grafo de llamadas / *dead-code elimination*):**
   * Recoge las llamadas `PROC`/`FN` hechas desde el programa principal (`root_calls`) y las aristas `caller -> callee` dentro de cada procedimiento (`proc_refs`).
   * Lanza un recorrido en grafo desde `root_calls` marcando `called = True`.
   * Si un `PROC`/`FN` no es alcanzable (y no se pasó `--keep-all`), `compile_file()` lo salta emitiendo `; [Eliminado codigo muerto: ...]`.

---

## 6. Generación de código Z80: convenciones por tipo

El método `gen_expr_as(expr, target)` garantiza que el resultado quede en el registro estándar de `target` (haciendo conversión `INT <-> FLT` automática si hace falta):

| Tipo | Dónde devuelve el resultado | Cómo se combinan `izq op der` |
| :--- | :--- | :--- |
| **`INT`** (`%`) | **`HL`** (16-bit con signo) | `PUSH HL` (izq) -> eval `der` en `HL` -> `POP DE` -> opera `HL`/`DE`. |
| **`FLT`** (sin sufijo) | **`HLH'L'C`** (40-bit FPP) | `RT_FP_PUSH` (6 B) -> eval `der` en `HLH'L'C` -> `RT_FP_BIN` (llama a `FPP`). |
| **`STR`** (`$`) | **`HL`** (puntero a cadena `NUL`) | `PUSH HL` (izq) -> eval `der` en `HL` -> `POP DE` -> `RT_STR_CAT` / `RT_STR_EQ`... |

### 6.1. Cómo se compilan `LOCAL`, parámetros y `RETURN`

Como los parámetros y variables locales usan direcciones fijas (`V_*`, `F_*`, `S_*`), la recursividad y el anidamiento se implementan guardando y restaurando en pila:

```text
  LLAMADOR (_gen_call_proc / _gen_call_fn)
    1. _save_var(pm) por cada parametro formal (pila Z80 o RT_STR_SAVESTK)
    2. Evalua cada argumento y lo guarda temporalmente
    3. Asigna los argumentos a los parametros formales (en orden inverso)
    4. CALL PROC_nombre  (o FN_nombre)
       │
       ├──> DENTRO DE PROC/FN:
       │      - LOCAL x%, s$: _save_var() al entrar
       │      - Cuerpo del procedimiento
       │      - ENDPROC / =expr: _restore_var() en orden inverso + RET
       │
    5. _writeback_return_args():
       - Si NO hay parametros RETURN: _restore_var() de todos y listo.
       - Si HAY parametros RETURN:
           a) Copia el nuevo valor de cada param RETURN a __ret_*
           b) _restore_var() de todos los parametros formales
           c) Escribe __ret_* en la variable o array del llamador
```

### 6.2. Cómo funciona `compile_stmts()`

`compile_stmts(toks, ln)` recorre las sentencias separadas por `:` en una línea usando un bucle `while p.peek() is not None`. Cada sentencia es un bloque `if t.kind == "KW" and t.val == ...:` directo y legible:

* **Control de flujo:** `IF` (en línea o bloque vía `self.if_stack`), `CASE/WHEN/OTHERWISE/ENDCASE` (vía `self.case_stack`), `FOR/NEXT`, `REPEAT/UNTIL`, `WHILE/ENDWHILE`, `GOTO`, `GOSUB`, `RETURN`.
* **Hardware y drivers:** `MODE`, `CLS`, `CLG`, `OFF`, `ON`, `ORIGIN`, `GCOL`, `COLOUR`, `VDU`, `MOVE`, `DRAW`, `FILL`, `PLOT`, `LINE`, `CIRCLE`, `ELLIPSE`, `RECTANGLE`, `SOUND`, `ENVELOPE`, `SYS`.
* **E/S y red:** `OPENIN`/`OPENOUT`/`OPENUP` (como expresiones `Builtin`), `CLOSE#`, `BPUT#`, `BGET#`, `GET$#`, `EOF#`, `EXT#`, `PTR#`.
* **Memoria y asignación:** `?addr = v`, `!addr = v`, `$addr = s$`, `buf%?off = v`, `arr(i,j) = v`, `var = expr`.

---

## 7. Arquitectura de los 6 módulos de *runtime* (Z80)

Los archivos `runtime*.asm` se ensamblan junto al `.asm` generado mediante `INCLUDE`:

```text
  0100h ┌──────────────────────────────────────────────────┐
        │ Arranque (.asm generado)                         │
        ├──────────────────────────────────────────────────┤
        │ runtime.asm                                      │  <-- SIEMPRE
        │   RT_INIT, RT_EXIT, RT_CHECK_DRV, RT_EXTBIO      │
        │   RT_HOOK_IRQ / RT_IRQ_ISR (H.TIMI: TTX + SOUND) │
        │   RT_VDU_BYTE (enruta TTX / GRX / DOS + ARGC)    │
        │   RT_INKEY_POS (BIOS) / RT_INKEY_NEG (NEWKEY)    │
        │   RT_MUL16, RT_DIVMOD16, RT_CMP_*, RT_DATA_NEXT  │
        ├──────────────────────────────────────────────────┤
        │ BUF_* (DIM buf% N)                               │  <-- PAGINA 0
        ├──────────────────────────────────────────────────┤      (< 4000h)
        │ runtime_net.asm (si REQ_NET = 1)                 │
        │   Puente RT_NET_* + pila UNAPI TCP/UDP           │
        │   NET_SOCK_TBL, NET_RX_POOL, NET_TX_POOL         │
        ├──────────────────────────────────────────────────┤
        │ runtime_grx.asm (si REQ_GRX o VDU/TAB)           │
        │   RT_PLOT, RT_POINT, RT_LINE, RT_CIRCLE,         │
        │   RT_ELLIPSE, RT_RECT, RT_RECT_TO, RT_TAB_*      │
        ├──────────────────────────────────────────────────┤
        │ runtime_io.asm (si REQ_IO = 1)                   │
        │   Canales 1..7 (BDOS 43h-4Ah, 5Fh)               │
        │   Despacho por BIT 7 a RT_NET_* (128..129)       │
        ├──────────────────────────────────────────────────┤
        │ runtime_str.asm (si REQ_STR = 1)                 │
        │   RT_STR_POOL (8 slots) + RT_STR_SAVESTK (20)    │
        │   CPY, CAT, CMP, LEFT, RIGHT, MID, INSTR, VAL    │
        ├──────────────────────────────────────────────────┤
        │ runtime_fp.asm + math.asm (si REQ_FLOAT = 1)     │
        │   Puente 40-bit a FPP de R.T. Russell            │
        └──────────────────────────────────────────────────┘
```

### Flujo de `RT_VDU_BYTE` (en `runtime.asm`)

Cada carácter impreso por `PRINT`, `MODE`, `CLS`, `TAB`, `PLOT` o `VDU` pasa por `RT_VDU_BYTE`:

```text
  A = byte a emitir (preserva BC, DE, HL, IX, IY; devuelve A)
     │
     ├─► ¿TTX_WAIT_M == 1?  ──Sí──► RT_TTX_GOT_MODE
     │                                - Si E == 87h / 88h -> FUNC_INIT TTX.LIB
     │                                - Si otro modo -> FUNC_EXIT + delegar a GRX/BIOS
     │
     ├─► ¿TTX_VDU_SKIP > 0? ──Sí──► Decrementa contador y reenvía parametro
     │                                (evita que TAB(22,8) dispare VDU 22)
     │
     ├─► ¿E == 22?          ──Sí──► Pone TTX_WAIT_M = 1 y retorna
     │
     ├─► ¿E < 32?           ──Sí──► Carga RT_VDU_ARGC[E] en TTX_VDU_SKIP
     │
     └─► Despacho final:
           - Si TTX_ACTIVE == 1 -> EXTBIO D=154, E=18 (FUNC_VDU_RAW_L)
           - Si RT_HAS_GRX == 1 -> EXTBIO D=150, E=1  (GRX.LIB)
           - Si no              -> BDOS 02h (consola MSX-DOS 2)
```

---

## 8. Por dónde empezar si quieres modificar el compilador

* **Añadir una nueva palabra clave o comando:** añádela al conjunto `KEYWORDS` en `bbc2z80.py`, añade su rama en `compile_stmts()` (si es sentencia) o en `Parser` + `_gen_*_expr()` (si es función), y si requiere una librería externa activa el flag `self.req_*` correspondiente en `prescan()`.
* **Optimizar un patrón Z80 concreto:** edita el caso correspondiente dentro de `_gen_int_expr()` (por ejemplo, multiplicaciones o desplazamientos por constantes).
* **Añadir un nuevo driver MSX-DOS 2:** sigue el patrón de `DEV_TTX` en `runtime.asm` y añade su `REQ_*` en `prescan()` y en la cabecera generada por `compile_file()`.
* **Depurar lo que genera el compilador:** cada línea BASIC queda como comentario `; [linea] codigo` en el `.asm` generado, lo que hace trivial rastrear qué instrucciones Z80 corresponden a cada sentencia.