# Manual de Arquitectura: Librerías en Página 2, Heap y Ámbito en BBC BASIC (Z80) para MSX-DOS 2

Este documento describe la arquitectura real implementada en `exec.asm` y `execloop.asm` para la carga de librerías mediante `INSTALL`, el aislamiento de memoria y heap por segmentos del mapper en Página 2, el paso de parámetros reentrante y la visibilidad de variables.

---

## 1. Mapa de memoria y ubicación del Heap

A diferencia del BBC BASIC (Z80) estándar —donde las librerías comparten el heap del programa principal—, esta implementación aísla cada librería en su propio **segmento de RAM de 16 KB del mapper de MSX-DOS 2**, mapeado dinámicamente en **Página 2 (`8000h–BFFFh`)**.

### Distribución de un segmento de librería (16 KB en Página 2)

```
+-------------------------------------------------------------+ BFFFh
| Espacio libre restante dentro del segmento de 16 KB         |
+-------------------------------------------------------------+ FREE
| Heap privado de la librería                                 | <- Crece hacia ARRIBA
| Variables dinámicas (DYNVAR), arrays, strings, caché PROC/FN|
+-------------------------------------------------------------+ LOMEM (= TOP)
| Código binario .BBC tokenizado de la librería               |
+-------------------------------------------------------------+ PAGE (8000h + USER - ACCS + 3)
| HIMEM del contexto anterior (2 bytes: +1..+2)               |
+-------------------------------------------------------------+ 8000h + (USER - ACCS)
| Copia privada del contexto del intérprete (ACCS..USER)      |
| (STAVAR..USER se guarda/restaura en cada conmutación)       |
+-------------------------------------------------------------+ 8000h (START_OF_P2)
```

* **Contexto del programa principal (`MAIN_SEGMENT`):** Cuando se conmuta Página 2 a una librería, el bloque `STAVAR..USER` del programa principal se guarda en el buffer fijo `CONTEXT_COPY` (1.028 bytes) mediante `SAVE_CTX_CUR` y se restaura al volver con `LOAD_CTX_CUR`, sin alterar `ACCS` ni `BUFFER`.
* **Pila Z80 (`SP`) compartida:** Aunque cada segmento tiene su propio código y su propio heap privado, la pila del sistema (`SP`) es única y compartida entre el programa principal y todas las librerías.

---

## 2. Carga e inicialización de librerías con `INSTALL`

El comando `INSTALL "fichero"` funciona como un `CHAIN` aislado en un segmento nuevo de Página 2:

1. **Reserva de segmento:** Evalúa el nombre de archivo (`EXPRS`), guarda `IY` y el segmento actual (`CURRENT_SEG`), solicita un segmento de 16 KB de RAM de usuario mediante `ALLOCATE_SEGMENT` y lo registra en la tabla `RESERVED_SEGMENTS` (incrementando `TOTAL_SEGMENTS`).
2. **Cambio de contexto:** Incrementa la bandera `IN_INSTALL`, mapea el nuevo segmento en Página 2 (`SELECT_SEGMENT_P2`), copia el contexto activo a Página 2 e inicializa el nuevo `PAGE` (`8000h + USER - ACCS + 3`) y `HIMEM` (`SP + 2`) mediante `INIT_CONTEXT_IN_A_SEGMENT`.
3. **Carga y preparación del heap:** Carga el archivo `.BBC` en `PAGE` (`LOAD0`), ejecuta `CLEAR` para inicializar el heap privado (`LOMEM`/`FREE`) y las tablas de variables de la librería, desactiva `ERRTRP` y busca sentencias `DATA` locales con `DSRCH` (`DATPTR`).
4. **Ejecución del código de inicialización:** Salta a `XEQ0` y **ejecuta el cuerpo principal de la librería** hasta encontrar `END` (o el final del programa). Esto permite que la librería inicialice sus propios arrays (`DIM`), constantes o variables privadas al instalarse.
5. **Retorno al llamador:** Al llegar a `END`, como el segmento activo es distinto de `MAIN_SEGMENT` y `IN_INSTALL > 0`, `SWAP_CONTEXT` → `RESTORE_HIMEM` → `BACK_TO_P2` guarda el contexto ya inicializado de la librería en su segmento de Página 2, restaura el contexto y segmento del llamador y continúa la ejecución del programa principal.

> **Comportamiento frente a `CLEAR` y `RUN`:** Hacer `CLEAR` o `RUN` en el programa principal solo limpia el heap del programa principal; **no borra el código ni el heap privado de las librerías ya instaladas en sus segmentos de Página 2**.

---

## 3. Resolución de llamadas remotas (`PROC` y `FN`)

Cuando el programa principal (o una librería) invoca un `PROC` o `FN`:

1. **Búsqueda local primero (`exec.asm`):** `PROC1` busca en la caché local (`GETDEF`) y, si no está, escanea `DEF` desde `PAGE` en el segmento activo.
2. **Búsqueda remota (`FIND_REMOTE_PROC` en `execloop.asm`):** Si no se encuentra localmente (`PROC3`), copia el token (`TPROC`/`TFN`) y el nombre a `REM_NAME_BUF`, guarda el contexto del llamador (`SAVE_CTX_CUR`) y recorre `RESERVED_SEGMENTS` **desde la librería más reciente (`TOTAL_SEGMENTS - 1`) hasta la más antigua (`0`)**, omitiendo el propio segmento llamador.
3. **Caché por segmento:** En cada segmento candidato mapea Página 2, carga su contexto (`LOAD_CTX_CUR`), consulta `GETDEF` y, si no está cacheado, escanea `DEF` con `SEARCH_TOK` rellenando su tabla local (`CREATE`). Si no existe en ningún segmento, restaura el llamador y lanza el error 29 (`No such FN/PROC`).
4. **Marcos de pila remotos:** Al encontrarlo, sustituye el marcador local (`PROCHK`/`FNCHK`) por el marcador remoto (`RPROCHK` o `RFNCHK`) apilando `[CALLER_RET_IY]`, `[CALLER_SEG]` y `[RPROCHK / RFNCHK]`.
5. **Retorno (`ENDPR_REM` / `FNEND_REM`):** Al ejecutar `ENDPROC` o `=`, `exec.asm` desenrolla todas las variables `LOCAL` con `RESLOC` hasta encontrar `RPROCHK` o `RFNCHK`, guarda el contexto de la librería (`SAVE_CTX_CUR`), conmuta Página 2 de vuelta a `CALLER_SEG`, restaura el contexto del llamador (`LOAD_CTX_CUR`) y devuelve el control (preservando `A'B'C'D'E'` y `ACCS` en el caso de funciones `FN`).

---

## 4. Paso de parámetros: local vs. remoto reentrante

### 4.1. Llamadas locales (`exec.asm`)

En llamadas dentro del mismo segmento, `PROC4` utiliza el mecanismo clásico de BBC BASIC:
* `SAVLOC` apila los valores previos de los parámetros formales con el marcador `LOCCHK`.
* `ARGUE` evalúa los argumentos, los apila y los asigna en orden inverso, soportando paso por valor, paso por referencia (`RETURN` mediante `SAVRET`/`RETCHK`) y paso de arrays completos.

### 4.2. Llamadas remotas (`execloop.asm` + `SAVLOC`)

Para permitir expresiones anidadas entre segmentos —como `FN1(FN2(X), FN3$(A$))`— sin corromper variables estáticas, el paso de parámetros remoto (`@HAS_REMOTE_ARGS`) se ejecuta en **tres fases 100% reentrantes sobre la pila Z80**:

1. **Fase A — Preparación en el segmento destino (`DEST_SEG`):**
   * Apila el marco remoto con un hueco (*placeholder*) para `CALLER_RET_IY`, seguido de `CALLER_SEG` y `RPROCHK`/`RFNCHK`.
   * Llama a `SAVLOC` (de `exec.asm`) para guardar en la pila los valores previos de las variables formales de la librería (con marcadores `LOCCHK`).
   * Guarda el contexto de `DEST_SEG` y apila un **descriptor reentrante** de 4 palabras (`RET_SLOT`, `BODY_IY`, `FORMAL_IY`, `DEST_SEG`) rematado por el centinela `0FFh`.

2. **Fase B — Evaluación de argumentos en el llamador (`CALLER_SEG`):**
   * Conmuta Página 2 al llamador y restaura su contexto.
   * Evalúa cada argumento con `EXPR` (que puede invocar otras `FN` remotas de forma recursiva) y apila su valor etiquetado:
     * **Numérico (`tag = 00h`):** `LSW` (`H'L'`), `MSW` (`HL`) y `BC` (`B = 00h`, `C = exponente`).
     * **String (`tag = 81h`):** copia literal de los bytes desde `ACCS` a la pila + `BC` (`B = 81h`, `C = longitud`).

3. **Fase C — Enlace y asignación en el segmento destino (`DEST_SEG`):**
   * Recorre la pila hasta el centinela `0FFh` para contar argumentos (`REM_ARGC`) y leer el descriptor reentrante, parcheando el `CALLER_RET_IY` definitivo en `RET_SLOT`.
   * Conmuta a `DEST_SEG`, recopila los parámetros formales `[VARPTR_LO, VARPTR_HI, TYPE]` en `REM_FORMALS` y verifica que el número de argumentos coincida exactamente con el de formales.
   * Desapila los argumentos en orden inverso (del último al primero), comprueba coincidencia de tipo (numérico vs. string) y los asigna con `STOREN` o `STACCS`.
   * Descarta el descriptor reentrante (dejando `SP` justo sobre el primer `LOCCHK` de `SAVLOC`) y salta a `XEQ` para ejecutar el cuerpo del `DEF`.

Si ocurre un error de número o tipo de argumentos (`Bad arguments` / `Type mismatch`), `@BIND_UNWIND` vacía la pila hasta `0FFh`, descarta el descriptor, desenrolla `SAVLOC` con `RESLOC` y restaura el segmento del llamador antes de llamar a `ERROR`.

---

## 5. Visibilidad y ámbito de las variables

Gracias al cambio de contexto completo (`STAVAR..USER`) en cada conmutación de Página 2, **cada librería tiene un espacio de variables completamente aislado**:

| Elemento | Ámbito real en este port |
| :--- | :--- |
| **Variables dinámicas** (`x%`, `a$`, arrays `DIM`) | Privadas del segmento donde se crean (viven en el heap de ese segmento). No colisionan con el programa principal ni con otras librerías. |
| **Variables estáticas** (`A%`–`Z%`, `@%`) | También **privadas por segmento**, ya que `STAVAR` forma parte del bloque que guardan y restauran `SAVE_CTX_CUR` / `LOAD_CTX_CUR`. |
| **`DATA` / `READ` / `RESTORE`** | Privados de cada librería (`DATPTR` se inicializa con `DSRCH` al hacer `INSTALL` y se guarda en su contexto). |
| **`LOCAL var`** | Funciona dentro de `PROC` y `FN` remotos exactamente igual que en locales (`LOCAL` en `exec.asm` reconoce `RPROCHK` y `RFNCHK`). |

---

## 6. Limitaciones actuales de las librerías en Página 2

* **Límite de 16 KB por librería:** El contexto (`USER - ACCS + 3`), el código `.BBC` y todo el heap privado de la librería deben caber en un único segmento de 16 KB.
* **Sin arrays ni `RETURN` en parámetros remotos:** En `@COLLECT_FORMALS` (`execloop.asm`), los arrays se rechazan explícitamente (`BIT 6, A` → error 31 `Bad arguments`) y la Fase C remota solo asigna parámetros por valor (numéricos y strings), sin soporte de paso por referencia `RETURN`.
* **Máximo 32 parámetros formales** por `PROC`/`FN` remoto (`REM_MAX_PARAMS EQU 32`).
* **Sin descarga individual (`UNINSTALL`):** Los segmentos se acumulan en `RESERVED_SEGMENTS` (hasta 249 entradas) sin rutina de liberación individual.
* **Prioridad en colisiones de nombres:** Un `PROC`/`FN` definido en el segmento activo siempre prevalece; entre librerías, prevalece la instalada más recientemente.
* **Uso de pila compartida:** Pasar strings largos como argumentos remotos o anidar muchas llamadas remotas consume espacio de la pila Z80 (`SP`), controlada por `CHECK` contra `FREE + 256`.