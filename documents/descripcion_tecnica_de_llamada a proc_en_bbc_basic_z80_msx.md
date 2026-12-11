# Descripción Técnica Detallada de `PROC:` en BBC BASIC (Z80) para MSX-DOS 2

Este documento analiza en detalle la implementación de las llamadas a procedimientos (`PROC`) en `exec.asm` y `execloop.asm`, cubriendo tanto las **llamadas locales** (dentro del mismo segmento) como las **llamadas remotas** (hacia librerías cargadas con `INSTALL` en segmentos de 16 KB en Página 2), así como el paso de parámetros por valor, por referencia (`RETURN`) y el desenrollado de la pila en `ENDPROC`.

---

## 1. Puntos de entrada a `PROC:`

El intérprete llega a la etiqueta `PROC:` en `exec.asm` por dos vías:

1. **Llamada directa (`PROCnombre...`):** Desde el bucle principal `XEQ1` (`execloop.asm`), al decodificar el token `TPROC` (`0F2h`) a través de la tabla `CMDTAB`. En este caso, el registro `A` contiene un valor distinto de `TON`.
2. **Llamada indexada (`ON expr PROC1, PROC2...`):** Desde `ONPROC:` (`exec.asm`), que carga `LD A, TON` (`0EEh`) antes de saltar a `PROC`. Este valor se guarda en la pila para que, tras ejecutar el procedimiento elegido, `PROC5` sepa que debe saltar el resto de la lista de procedimientos con `SPAN`.

---

## 2. Resolución del procedimiento (`PROC:` a `PROC3:` en `exec.asm`)

### 2.1. `PROC:` y el marcador `PROCHK`
```asm
PROC:   PUSH    AF      ; Reserva 2 bytes en pila: byte alto = flag ON (TON o no)
        CALL    PROC1   ; Apila la dirección de retorno (PROCHK) como marcador de marco
PROCHK  EQU     $
```
* **Truco de pila:** Al hacer `CALL PROC1` a la instrucción inmediatamente siguiente, la CPU Z80 empuja la dirección `PROCHK` a la pila. Este valor de 16 bits actúa como **centinela de marco de procedimiento** para que `ENDPROC` y `LOCAL` sepan dónde empieza el marco del `PROC` actual.
* El `PUSH AF` previo reserva el hueco donde `PROC5` escribirá el puntero de texto de retorno (`IY` del llamador) una vez procesados los argumentos.

### 2.2. `PROC1:` — Comprobación de pila y búsqueda en caché
```asm
PROC1:  CALL    CHECK   ; Verifica que SP > FREE + 256 (evita Stack Overflow)
        DEC     IY      ; Retrocede IY para apuntar al token TPROC
        PUSH    IY      ; Salva la posición original del llamador
        CALL    GETDEF  ; Busca el nombre en la tabla hash/caché local (PROCPTR)
        POP     BC      ; Recupera IY original en BC
        JR      Z,PROC4 ; Z=1 -> Encontrado en caché; HL apunta a la entrada (2 bytes)
```
* Si `GETDEF` devuelve `Z=1`, la dirección del `DEF PROC` ya estaba cacheada en el heap del segmento activo y se salta directamente a `PROC4`.
* Si devuelve `C=1`, el nombre es sintácticamente inválido y lanza el error 30 (`Bad call`).

### 2.3. `PROC2:` y `PROC6:` — Escaneo lineal de `DEF` en el segmento activo
Si el procedimiento no estaba en caché, el intérprete recorre todo el código del segmento actual desde `(PAGE)`:

* **`PROC2:`** llama a `SEARCH` buscando el token `TDEF` (`0DDh`) al inicio de cada línea.
* Cuando encuentra un `DEF`, apunta `IY` tras `TDEF`, llama a `GETDEF` para leer el nombre del `DEF` y, si no existía en caché, lo registra con `CREATE`, escribiendo en `(HL)` y `(HL+1)` la dirección exacta del texto justo después del nombre del `DEF PROC`.
* **`PROC6:`** usa `CPIR` buscando `CR` (`0Dh`) para saltar al final de la línea y seguir escaneando todas las definiciones del segmento (rellenando la caché de golpe).

### 2.4. `PROC3:` — Reintento local y derivación a librerías remotas
Cuando `SEARCH` llega al final del programa (`Carry = 1`), salta a `PROC3:`:

```asm
PROC3:  POP     IY          ; Restaura IY al token TPROC/TFN original
        CALL    GETDEF      ; Reintenta en caché (por si se acaba de registrar en PROC2)
        JR      Z,PROC4     ; Encontrado en el segmento local
        LD      A,(IY)
        CP      TPROC
        JP      Z,FIND_REMOTE_PROC
        CP      TFN
        JP      Z,FIND_REMOTE_PROC
        LD      A,29
        JR      ERROR3      ; "No such FN/PROC"
```
Si tras escanear todo el segmento local el procedimiento sigue sin aparecer, el control se transfiere a **`FIND_REMOTE_PROC`** en `execloop.asm`.

---

## 3. Ejecución local y paso de parámetros (`PROC4:` a `PROC5:` en `exec.asm`)

Si el procedimiento es local, `PROC4` prepara el salto y gestiona los argumentos:

### 3.1. Intercambio de punteros y comprobación de paréntesis
1. Lee la dirección del cuerpo/parámetros del `DEF` desde `(HL)` a `DE`.
2. Calcula en `HL` la dirección del hueco de retorno en la pila (`HL = SP + 2`, justo sobre `PROCHK`).
3. Intercambia `IY` y `DE`: a partir de aquí, **`IY` apunta al `DEF PROC`** y **`DE` apunta al texto de la llamada**.
4. Comprueba si el llamador tiene `'('`. Si **no tiene parámetros**, salta directamente a `PROC5`. Si tiene `'('`, verifica que el `DEF` también empiece por `'('` (si no, `SYNTAX`).

### 3.2. `SAVLOC:` — Guardado de variables formales en la pila
Antes de asignar los argumentos, `PROC4` pone a 0 el contador de `RETURN` en `A'` y llama a **`SAVLOC`**:

* Recorre la lista de parámetros formales del `DEF`: `(var1, RETURN var2, ...)`.
* Si encuentra el token `TRETURN` (`0F8h`), incrementa `A'` y salta el token.
* Llama a `VAR` para localizar (o crear en el heap) cada variable formal, obteniendo su `VARPTR` en `IX` y su tipo en `A`.
* Apila el valor previo de la variable según su tipo:
  * **Numérico (10 bytes en pila):** `H'L'` (LSW), `HL` (MSW), `BC` (tipo/exponente), `IX` (`VARPTR`), marcador `LOCCHK`.
  * **Array (8 bytes en pila):** puntero al descriptor (2 bytes), tipo (`AF`), `IX` (`VARPTR`), marcador `LOCCHK`.
  * **String (6 + longitud bytes en pila):** reserva `len` bytes bajando `SP`, copia el contenido desde `ACCS` con `LDIR`, apila `BC` (`B=tipo`, `C=len`), `IX` (`VARPTR`), marcador `LOCCHK`.

### 3.3. Reserva de la tabla `RETURN` y marcador `RETCHK`
Al volver de `SAVLOC`, `PROC4` consulta `A'` (número de parámetros `RETURN`):

* Si `A' == 0`, salta a `PROC4A`.
* Si `A' > 0`:
  1. Reserva `B * 8` bytes en la pila (`SP -= B * 8`) y apunta `IX` al inicio de ese bloque.
  2. Apila `BC` (con el contador `B` en el byte alto) y llama a `RETCHK` para apilar el marcador `RETCHK`.

### 3.4. `ARGUE:` y `SAVRET:` — Evaluación y asignación de argumentos
`PROC4A` comprueba el `')'` del `DEF`, restaura `IY` al inicio de la lista formal y llama a **`ARGUE`**:

1. Apila el centinela `-1` (`0FFh`).
2. Recorre en paralelo los parámetros formales (`IY`) y los argumentos reales (`DE`):
   * **Si el formal lleva `RETURN` (`SAVRET`):** guarda en el bloque `(IX)` de 8 bytes:
     * `IX+0..1`: `Formal VARPTR`, `IX+2`: `Formal TYPE`.
     * Evalúa la variable real del llamador con `VAR` y guarda en `IX+4..5`: `Actual VARPTR`, `IX+6`: `Actual TYPE`.
     * Avanza `IX += 8` y continúa evaluando el valor inicial del argumento para asignarlo al formal.
   * **Evaluación del valor:** evalúa cada argumento en el llamador (`EXPRN` para números, `EXPRS`+`PUSHS` para strings, `GETVAR` para punteros de array) y lo apila junto con el `VARPTR` formal y su tipo.
3. **`UNSTAK` (`ARGUE6`..`ARGUE8`):** Al llegar al `')'`, desapila todos los valores en **orden inverso** hasta encontrar el centinela `-1` y los escribe en las variables formales (`STOREN`, `STACCS` o puntero de array). Hacerlo vía pila garantiza que cruces de nombres como `PROCswap(a%, b%)` → `DEF PROCswap(b%, a%)` funcionen correctamente.

### 3.5. El *Fix* de seguridad `BIT 4` (`PROC4L`..`PROC4D`)
Cuando una variable se pasa por `RETURN` con el **mismo nombre** que el parámetro formal (ej. `PROCmismo(k%)` → `DEF PROCmismo(RETURN k%)`), `SAVLOC` ha guardado el valor antiguo de `k%` en un marco `LOCCHK`. Al hacer `ENDPROC`, `RESRET` devolvería el valor nuevo a `k%`, pero acto seguido `RESLOC` restauraría el valor antiguo desde `LOCCHK`, machacando el resultado.

Para evitarlo, tras `CALL ARGUE`:
1. Comprueba si en la cima de la pila está el marcador `RETCHK`.
2. Localiza el contador `B` (`[SP+9]`) y el inicio de la tabla `RETURN` (`[SP+10]`), y calcula el inicio de los marcos `LOCCHK` (`tabla + B * 8`).
3. Recorre cada marco `LOCCHK` comparando su `VARPTR` (`IX+2..3`) contra todos los `Actual VARPTR` (`IY+4..5`) de la tabla `RETURN`.
4. Si coinciden, activa **`SET 4, (IX+5)`** (el bit 4 del byte de tipo). Cuando `RESLOC` encuentre ese bit activo al salir, descartará el valor guardado sin sobreescribir la variable.

### 3.6. `PROC5:` — Cierre y salto al cuerpo del `DEF`
* Escribe `DE` (el puntero de texto tras el `')'` en el llamador) en el hueco de retorno `(HL)` de la pila.
* Comprueba si el byte alto que había ahí era `TON` (`ON PROC`); si lo era, llama a `SPAN` para saltar el resto de la lista de procedimientos y actualiza el puntero de retorno.
* Salta a `XEQ` (`XEQGO`), iniciando la ejecución de las sentencias del procedimiento.

### 3.7. Estado de la pila Z80 durante una llamada local (crece hacia abajo)
```text
+------------------------------------------+  Direcciones altas
| CALLER_RET_IY (2 bytes)                  |  <- Escrito por PROC5
+------------------------------------------+
| Marcador PROCHK (2 bytes)                |  <- Apilado por CALL PROC1
+------------------------------------------+
| Marco LOCCHK #1 (valor previo + VARPTR)  |  <- Apilado por SAVLOC
| ...                                      |
| Marco LOCCHK #N (valor previo + VARPTR)  |
+------------------------------------------+
| Tabla RETURN: N_ret * 8 bytes            |  <- Solo si hay RETURN
|   [Formal_PTR(2), Type(1), pad(1),       |
|    Actual_PTR(2), Type(1), pad(1)]       |
+------------------------------------------+
| BC (B = N_ret) (2 bytes)                 |  <- Solo si hay RETURN
+------------------------------------------+
| Marcador RETCHK (2 bytes)                |  <- Solo si hay RETURN
+------------------------------------------+
| Variables LOCAL / bucles del cuerpo      |  <- SP actual durante el PROC
+------------------------------------------+  Direcciones bajas
```

---

## 4. Retorno local (`ENDPRO:`, `RESLOC:` y `RESRET:` en `exec.asm`)

Al ejecutar `ENDPROC`:

1. **`ENDPRO:`** extrae la palabra superior de la pila (`POP BC`):
   * Si es `PROCHK` → salta a **`ENDPR1`**, que hace `POP IY` (restaurando el puntero de texto del llamador) y `JP XEQ`.
   * Si es `RPROCHK` → salta a **`ENDPR_REM`** en `execloop.asm` (retorno de procedimiento remoto).
   * Si no es ninguno de los dos → devuelve `BC` a la pila y llama a **`RESLOC`** para desenrollar un elemento local, repitiendo el bucle hasta encontrar el marcador (o error 13 `No PROC` si la pila no contiene un marco válido).

2. **`RESLOC:`** reconoce tres tipos de marcadores:
   * **`LOCCHK`:** Restaura la variable numérica (`STOREN`), array o string (`STORES`) desde la pila, **salvo si `BIT 4` del tipo está a 1**, en cuyo caso simplemente descarta los bytes de la pila.
   * **`RETCHK` → `RESRET` → `RETXFR`:** Copia los valores finales de las variables formales `RETURN` de vuelta a las variables reales del llamador. Lo hace en dos pasadas a través de la pila (`RETXFR` + `UNSTAK`) y preservando `ACCS` en `BUFFER`, lo que garantiza que `PROCswap(a%, b%)` con `DEF PROCswap(RETURN b%, RETURN a%)` funcione sin pisarse.
   * **`ARRCHK` → `RESARR`:** Libera memoria de arrays locales (`LOCAL` + `DIM`) y limpia cadenas con `FREESA` si era un array de strings.

---

## 5. Llamadas remotas a librerías en Página 2 (`FIND_REMOTE_PROC` en `execloop.asm`)

Cuando `PROC3` no encuentra el procedimiento en el segmento activo, salta a `FIND_REMOTE_PROC` en `execloop.asm`.

### 5.1. Fase 0 — Captura del nombre y búsqueda entre segmentos
1. Verifica que `TOTAL_SEGMENTS > 0` (si no, error 29 `No such FN/PROC`).
2. Copia el token (`TPROC`/`TFN`) y el nombre del procedimiento en `REM_NAME_BUF` (terminado en `CR`), replicando las reglas de `CREATE`/`LOCATE` para incluir `'('` si va pegado.
3. Registra `REM_IS_FN` (`0` para `PROC`, `1` para `FN`), `REM_HAS_ARGS` (`1` si sigue `'('`), `REM_CALLER_IY` y el segmento actual `REM_CALLER_SEG`.
4. Guarda el contexto `STAVAR..USER` del llamador con **`SAVE_CTX_CUR`** (en `CONTEXT_COPY` si es `MAIN_SEGMENT`, o en `8000h + (STAVAR - ACCS)` si el llamador es a su vez otra librería).
5. **`@SCAN_SEGS`:** Recorre `RESERVED_SEGMENTS` **desde el más reciente (`TOTAL_SEGMENTS - 1`) hasta el `0`**, saltando `REM_CALLER_SEG`:
   * Conmuta Página 2 al segmento candidato (`SELECT_SEGMENT_P2`) y carga su contexto (`LOAD_CTX_CUR`).
   * Busca en su caché local (`GETDEF`). Si no está, escanea sus `DEF` desde `(PAGE)` con `SEARCH_TOK` rellenando su tabla local y vuelve a consultar `GETDEF`.
   * Si no lo encuentra, guarda la caché actualizada (`SAVE_CTX_CUR`) y pasa al siguiente segmento.
   * Si ningún segmento lo contiene, salta a `@RESTORE_AND_ERROR` (restaura el llamador y lanza error 29).

### 5.2. `@FOUND_REMOTE:` — Sustitución de marco y caso sin argumentos
Al encontrarlo en el segmento destino (`DEST_SEG`, ya mapeado en Página 2):
* Descarta el marco local antiguo (`POP BC` para `PROCHK`/`FNCHK` y `POP AF` de `PROC:`/`FN:`).
* Apunta `IY` al `DEF` encontrado (`DE`) y verifica coherencia de `'('` entre llamada y definición (si no coinciden, error 31 `Bad arguments`).
* **Sin argumentos:** Apila `[REM_CALLER_IY]`, `[REM_CALLER_SEG]` y `[RPROCHK / RFNCHK]`, y salta directamente a `XEQ`.

### 5.3. `@HAS_REMOTE_ARGS:` — Paso de parámetros reentrante en 3 fases
Para soportar expresiones anidadas entre segmentos (como `PROC1(FN2(X), FN3$(A$))`), no se pueden mantener variables estáticas vivas durante la evaluación de argumentos. Todo el estado se guarda en la pila Z80:

#### Fase A — Preparación en `DEST_SEG`
1. Apila el marco remoto con un hueco (`0000h`) para `CALLER_RET_IY` (guardando su dirección exacta de pila en `REM_RET_SLOT`), seguido de `REM_CALLER_SEG` y `RPROCHK`/`RFNCHK`.
2. Llama a **`SAVLOC`** (de `exec.asm`) para apilar los valores previos de los parámetros formales de la librería (`LOCCHK`). Comprueba `')'` en el `DEF` y guarda el inicio del cuerpo en `REM_BODY_IY`.
3. Guarda el contexto actualizado de `DEST_SEG` (`SAVE_CTX_CUR`, ya que `SAVLOC` pudo crear variables en el heap de la librería).
4. Apila un **descriptor reentrante de 4 palabras** + **centinela `0FFh`**:
   * `+6`: `REM_RET_SLOT` (dirección en pila donde parchear `CALLER_RET_IY`)
   * `+4`: `REM_BODY_IY` (inicio del cuerpo del `DEF`)
   * `+2`: `REM_FORMAL_IY` (inicio de `'('` en el `DEF`)
   * `+0`: `DEST_SEG` (segmento de la librería)
   * Cima: `0FFh` (centinela de fin de argumentos)

#### Fase B — Evaluación de argumentos en `CALLER_SEG` (reentrante)
1. Conmuta Página 2 a `REM_CALLER_SEG`, carga su contexto (`LOAD_CTX_CUR`) y restaura `IY = REM_CALLER_IY`.
2. En el bucle `@EVAL_ARG_LP`, evalúa cada argumento con **`EXPR`** (puede invocar otras `FN` remotas de forma anidada sin romper nada):
   * **Numérico:** apila `LSW` (`H'L'`), `MSW` (`HL`) y `BC` (`B = 00h` tag numérico, `C = exponente`), comprobando pila con `CHECK`.
   * **String:** verifica margen contra `FREE + 256`, baja `SP` en `len` bytes, copia el texto desde `ACCS` con `LDIR` y apila `BC` (`B = 81h` tag string, `C = len`).
3. Al terminar los argumentos separados por `','`, llama a `BRAKET` para consumir `')'`.

#### Fase C — Enlace y asignación en `DEST_SEG`
1. Guarda el `IY` definitivo tras `')'` en `REM_CALLER_IY` y salva el contexto del llamador (`SAVE_CTX_CUR`).
2. **`@WALK_ARGS`:** Recorre los argumentos apilados (sin desapilarlos aún) hasta el centinela `0FFh` para contar cuántos son (`REM_ARGC`) y leer el descriptor reentrante que está justo debajo.
3. Parchea `REM_CALLER_IY` directamente en la dirección `RET_SLOT` del marco remoto en la pila.
4. Conmuta Página 2 a `DEST_SEG` y carga su contexto (`LOAD_CTX_CUR`).
5. **`@COLLECT_FORMALS`:** Recorre los formales desde `REM_FORMAL_IY` con `GETVAR`, guardando `[VARPTR_LO, VARPTR_HI, TYPE]` en `REM_FORMALS` (máx. 32). Rechaza arrays (`BIT 6, A`) y verifica que el número de formales coincida con `REM_ARGC`.
6. **`@UNSTACK_ARGS`:** Desapila cada argumento (del último al primero) hasta `0FFh`, comprueba coincidencia de tipo (numérico vs. string; si no, error 6 `Type mismatch`) y lo asigna al formal correspondiente con `STOREN` o `STACCS`.
7. **`@UNSTACK_DONE`:** Descarta las 4 palabras del descriptor reentrante (cargando `IY = BODY_IY`). En ese instante, `SP` apunta exactamente al primer `LOCCHK` de `SAVLOC`, listo para saltar a `JP XEQ`.

> **Manejo seguro de errores (`@BIND_UNWIND`):** Si falla el número o tipo de argumentos en la Fase C, `@DRAIN_ARGS` vacía los argumentos pendientes hasta `0FFh`, descarta el descriptor, `@UNWIND_LOCALS` desenrolla `SAVLOC` con `RESLOC`, guarda el contexto de `DEST_SEG`, restaura `CALLER_SEG` y su contexto, recupera `CALLER_RET_IY` y salta a `ERROR`.

### 5.4. Estado de la pila Z80 durante una llamada remota
```text
+------------------------------------------+  Direcciones altas
| CALLER_RET_IY (2 bytes)                  |  <- Parcheado en Fase C (RET_SLOT)
+------------------------------------------+
| CALLER_SEG (2 bytes, byte alto = seg)    |  <- Segmento del llamador
+------------------------------------------+
| Marcador RPROCHK (2 bytes)               |  <- Reconocido por ENDPRO y LOCAL
+------------------------------------------+
| Marco LOCCHK #1..#N (formales DEST_SEG)  |  <- Apilados por SAVLOC en Fase A
+------------------------------------------+
| Variables LOCAL / bucles del cuerpo      |  <- SP actual durante el PROC remoto
+------------------------------------------+  Direcciones bajas
```

---

## 6. Retorno remoto (`ENDPR_REM` en `execloop.asm`)

Cuando el procedimiento remoto ejecuta `ENDPROC`:
1. `ENDPRO:` (`exec.asm`) desenrolla con `RESLOC` todas las variables `LOCAL` y los parámetros formales (`LOCCHK`) **mientras todavía está mapeado `DEST_SEG`** (restaurando las variables en el heap privado de la librería).
2. Al encontrar `RPROCHK`, salta a **`ENDPR_REM:`** en `execloop.asm`:
   ```asm
   ENDPR_REM:
       CALL    SAVE_CTX_CUR    ; Guarda estado actualizado de la librería en Página 2
       POP     AF              ; Recupera CALLER_SEG
       CALL    SELECT_SEGMENT_P2
       CALL    LOAD_CTX_CUR    ; Restaura STAVAR..USER del llamador
       POP     IY              ; Restaura CALLER_RET_IY (tras nombre o ')')
       JP      XEQ             ; Continúa ejecución en el llamador
   ```
3. De este modo, el llamador recupera su segmento, sus variables y su puntero de ejecución intactos, pudiendo incluso encadenar llamadas `Principal -> Librería A -> Librería B -> Librería A -> Principal` de forma transparente.