# Manual Técnico: Cálculo Matricial, Optimizaciones y Gestión de Memoria en BBC BASIC (Z80) para MSX-DOS 2

Este manual reúne la arquitectura, las mejoras aplicadas en `eval.asm`, los resultados de rendimiento en **MSX2 (Z80)** y **MSX turbo R (FS-A1GT)**, las pautas de uso en BBC BASIC y las precauciones de memoria y pila (`SP`) para desarrollar programas y librerías en MSX-DOS 2.

---

## 1. Arquitectura y Mejoras Realizadas en `eval.asm`

La optimización del cálculo matricial en `eval.asm` se ha centrado en eliminar cuellos de botella estructurales del bucle de producto matricial (`.`), evitar el paso innecesario por el motor de coma flotante (`FPP`) en tipos enteros y de bytes, acelerar las operaciones vectoriales y de acumulación (`SUM`), y aprovechar la instrucción hardware de multiplicación cuando se ejecuta en modo **R800** del MSX turbo R, manteniendo la compatibilidad total con **Z80** estándar.

### 1.1. Eliminación de `MOD16` y `X14OR5` en `ARRDOT`
En la implementación original de `ARRDOT`, el bucle externo recalculaba y dividía mediante `MOD16` (`X14OR5`) en cada elemento de salida para detectar el cambio de fila en la matriz resultado y reposicionar el puntero de columna/fila.

* **Mejora aplicada:** se precalculan una sola vez al inicio de `ARRDOT` el número de columnas (`DOT_N`), el paso de fila de `B` (`DOT_STR_B` y `DOT_STR_B3`), el ancho interno `K` (`DOT_K`) y el paso de fila de `A` (`DOT_STR_A`).
* **Resultado:** cada iteración externa decrementa un contador (`DOT_COL`) y solo reinicia `DOT_B_COL` y avanza `DOT_A_ROW` cuando llega a cero, eliminando divisiones software dentro del bucle.

### 1.2. Rutas Especializadas por Tipo de Dato
Al entrar en `ARRDOT`, se bifurca hacia un bucle dedicado según el tipo de los elementos:

1. **Enteros con signo de 32 bits (`%`, `DOT_INT`):**
   * Omite términos donde `a == 0` o `b == 0` sin entrar en multiplicación ni acumulación.
   * Dispone de una ruta rápida para operandos en rango de 16 bits con signo (`-32768..+32767`):
     * En **R800** (`CHK_R800` detecta `MULUW HL, BC`), ejecuta multiplicación sin signo de `16×16 → 32` bits en 36 ciclos de reloj.
     * En **Z80**, despacha a caminos optimizados (`8×8 → 16` con salida temprana, `16×8 → 24` o `16×16 → 32`).
   * Si algún operando excede `±32767`, conmuta automáticamente al respaldo completo de `32×32 → 32` bits (`SMUL32`) y verifica desbordamiento con signo (`Error 20: Number too big`).
2. **Bytes sin signo de 8 bits (`&`, `DOT_BYTE`):**
   * Acumula en registro evitando `FPP` y saltando operandos nulos en Z80.
   * En **R800**, emplea `MULUB A, B` (`ED C1`) para acelerar el producto de 8 bits.
3. **Coma flotante de 40 bits (`DOT_FLOAT`):**
   * Conserva la aritmética `FPP` para mantener la precisión decimal, pero elimina `MOD16`, reduce el tráfico de pila y salta pares cuyo valor sea `0.0`.

### 1.3. Operaciones Vectoriales (`LETARR` / `EXPRA2` / `ITEMA2` / `ITEMA7`) y `SUM()`
* **Puesta a cero y copias en bloque:** se utiliza `LDIR` para limpiar el espacio temporal reservado en pila (`LETA0`), copiar arrays (`=`) y difundir escalares enteros (`T%() = k`).
* **Operaciones compuestas en enteros de 32 bits:** se añaden bucles directos sin `FPP` para `+=`, `-=` y `*=`.
* **`SUM()` directo:** rutas rápidas para arrays `&` y `%`, con retorno automático a `FPP` si una suma entera supera el rango de 32 bits.

---

## 2. Benchmarks: MSX2 (Z80) vs. MSX turbo R (FS-A1GT)

Las pruebas se ejecutaron con `BENCHMAT.BBC` verificando en todos los casos los mismos valores de comprobación (`CHK=`) para garantizar que la aceleración no altera los resultados numéricos.

### 2.1. Resultados en MSX2 — Sony HB-F900 (Z80 puro)

| Prueba | Sin optimizar (`ticks`) | Optimizado (`ticks`) | Ganancia | `CHK=` |
| :--- | :---: | :---: | :---: | :---: |
| **1. `8x8 INT` (x10)** | `1426` | `208` | **6,86×** | `277` |
| **2. `8x8 BYTE` (x10)** | `1346` | `64` | **21,03×** | `2035` |
| **3. `8x8 FLT` (x10)** | `1636` | `1580` | **1,04×** | `155` |
| **4. `16x16 INT` (x2)** | `2194` | `308` | **7,12×** | `304` |
| **5. `3D 100x4` (x5)** | `2414` | `480` | **5,03×** | `14451704` |
| **6. `VEC 16x16` (x10)** | `1066` | `218` | **4,89×** | `-177` |
| **7. `8x8 FOR` (x1)** | `746` | `746` | **1,00×** | `277` |
| **TOTAL NATIVO (1..6)** | **`10082`** | **`2858`** | **3,53×** | — |

### 2.2. Resultados en MSX turbo R — Panasonic FS-A1GT

| Prueba | Sin optimizar (`ticks`) | Optimizado (`ticks`) | Ganancia | `CHK=` |
| :--- | :---: | :---: | :---: | :---: |
| **1. `8x8 INT` (x10)** | `188` | `30` | **6,27×** | `277` |
| **2. `8x8 BYTE` (x10)** | `176` | `6` | **29,33×** | `2035` |
| **3. `8x8 FLT` (x10)** | `218` | `208` | **1,05×** | `155` |
| **4. `16x16 INT` (x2)** | `288` | `44` | **6,55×** | `304` |
| **5. `3D 100x4` (x5)** | `316` | `54` | **5,85×** | `14451704` |
| **6. `VEC 16x16` (x10)** | `150` | `34` | **4,41×** | `-177` |
| **7. `8x8 FOR` (x1)** | `108` | `108` | **1,00×** | `277` |
| **TOTAL NATIVO (1..6)** | **`1336`** | **`376`** | **3,55×** | — |

### 2.3. Lectura Comparativa Entre Ambas Plataformas
* **Factor global estable (~3,5×):** tanto en Z80 puro (`3,53×`) como en turbo R (`3,55×`), la mejora agregada de las pruebas `1..6` es prácticamente idéntica, lo que confirma que la mayor parte de la ganancia proviene de la eliminación de `MOD16`, de evitar `FPP` y de reducir la sobrecarga del bucle.
* **Impacto en `BYTE` (`21,0×` en Z80 / `29,3×` en turbo R):** es el escenario más beneficiado por el bucle directo de 8 bits y el uso de `MULUB` en R800.
* **Coma flotante (`~1,04×–1,05×`):** al seguir pasando por el motor `FPP` de 40 bits, su mejora es modesta; si el rango y la precisión lo permiten, conviene usar enteros (`%`) o punto fijo escalado.
* **Frente a bucles `FOR` en BASIC:** el producto matricial nativo (`.`) supera ampliamente a un bucle `FOR` anidado en BASIC (`746` ticks en Z80 o `108` ticks en turbo R para una sola pasada `8×8`).

---

## 3. Uso Práctico de Matrices en BBC BASIC

### 3.1. Tipos de Array y Tamaño en Memoria
* **Enteros (`%`):** 4 bytes por elemento (entero con signo de 32 bits). Ideal para álgebra lineal, transformaciones 3D (por ejemplo, punto fijo Q8.8) y acumulación sin `FPP`.
* **Bytes (`&`):** 1 byte por elemento (`0..255`). Ideal para mapas, tablas o matrices compactas donde no se exceda el rango de 8 bits.
* **Coma flotante (sin sufijo):** 5 bytes por elemento. Útil cuando necesitas decimales no escalados, asumiendo un coste mayor en tiempo y memoria.

### 3.2. Operaciones Matriciales y Vectoriales Nativas
```basic
10 DIM A%(7,7), B%(7,7), C%(7,7), T%(7,7)
20 A%() = 1
30 B%() = 2
40 C%() = A%() . B%()
50 T%() = C%()
60 T%() += A%()
70 T%() *= 3
80 PRINT "Suma T%: "; SUM(T%())
```

### 3.3. Consejos de Diseño para Programas y Juegos
* **Prefiere operadores sobre arrays** (`C%() = A%() . B%()`, `T%() += A%()`, `T%() *= k`, `SUM()`) frente a bucles `FOR` manuales.
* **Compón transformaciones antes de aplicarlas a lotes:** si transformas un conjunto de vértices `V%(N-1,3)` con varias matrices `4×4`, multiplica primero las matrices `4×4` entre sí y aplica una multiplicación final al bloque `V%() . M%()`.
* **Reutiliza matrices temporales:** evita dimensionar arrays nuevos repetidamente dentro de rutinas o bucles.

---

## 4. Memoria, Pila (`SP`) y Librerías en Página 2

En tu configuración de referencia en MSX-DOS 2, el inicio de programa está en **`29960`** (`&7508`) y **`HIMEM`** en **`54784`** (`&D600`), ofreciendo un espacio bruto de **24.824 bytes** (~24 KB) para el programa, variables, arrays y margen de pila.

### 4.1. Cómo Inspeccionar Memoria Libre (`HIMEM - END`)
* `HIMEM - END` indica los bytes libres aproximados entre el final de lo asignado (`END`) y el límite superior `HIMEM`.
* Reservar matrices grandes reduce `HIMEM - END` de forma directa: por ejemplo, tres matrices `24×24` de enteros (`3 × 576 × 4 = 6.912` bytes más descriptores) reducen el espacio libre en ~`6,9 KB` en una sola reserva.

```basic
10 DEF PROCmem(tag$)
20   PRINT tag$;" -> LIBRE=";HIMEM-END;" B (END=";~END;", HIMEM=";~HIMEM;")"
30 ENDPROC
```

### 4.2. Dirección de la Pila (`SP`) y Convivencia con Página 2 (`&8000–&BFFF`)
* La pila (`SP`) en BBC BASIC se sitúa en la zona alta (alrededor de `&D56C`–`&D5B6`, por debajo de `HIMEM = &D600`) y **crece hacia direcciones menores** (hacia `&7508`–`&BFFF`).
* Durante una operación matricial (`LETARR`), el intérprete reserva temporalmente en la pila un bloque equivalente al tamaño del array destino/resultado y comprueba el margen frente a `(FREE)`. Al finalizar la sentencia, `SP` vuelve a su valor inicial (`diff: 0` al medir antes y después).
* **Relación con librerías en Página 2 (`&8000–&BFFF`):** aunque `SP` parte de la zona alta (`&D5xx`), un descenso excesivo de `SP` (por bloques temporales muy grandes cuando queda poca memoria libre) o el uso de rutinas en Página 2 (`&8000–&BFFF`) que manipulen `SP`, bancos/segmentos o buffers compartidos exige precaución:
  1. Mantén siempre margen libre en `HIMEM - END` (al menos `1.5×`–`2×` el tamaño en bytes de la mayor matriz operada más un colchón de seguridad).
  2. Si tus librerías en Página 2 conmutan segmentos/bancos o emplean una pila/variables propias, restáuralos siempre al salir hacia BBC BASIC.
  3. Evita encadenar demasiadas expresiones complejas sobre matrices grandes en una sola línea si vas ajustado de memoria.

---

## 5. Precauciones y Errores Frecuentes

1. **Re-dimensionar un array ya existente (`Bad subscript`):** en BBC BASIC no puedes ejecutar `DIM A%(...)` dos veces sobre el mismo array sin reiniciar/limpiar el entorno (`NEW` o `CLEAR`) o usar nombres distintos para cada tamaño.
2. **Quedarse sin espacio temporal en pila (`No room`):** ocurre si el bloque temporal requerido por una operación sobre un array grande más las llamadas/expresiones supera el margen disponible frente a `FREE` y `HIMEM - END`. Reduce el tamaño de los arrays, divide pasos o libera memoria previa.
3. **Desbordamiento en enteros de 32 bits (`Number too big`):** si el producto acumulado o las operaciones `+=` / `-=` / `*=` superan el rango de un entero con signo de 32 bits (`-2.147.483.648` a `2.147.483.647`), se dispara el error correspondiente. Escala tus valores (por ejemplo, en punto fijo) o usa coma flotante si necesitas rangos mayores.
4. **Nombres de archivo con caracteres especiales al guardar (`SAVE`):** en la consola del emulador/MSX, evita caracteres no ASCII (como `¥` en lugar de `\`) en nombres de fichero y comprueba con `*DIR` el nombre exacto grabado en disco.
5. **Validación tras cada parche en `eval.asm`:** después de recompilar `BBCBASIC.COM`, ejecuta siempre `BENCHMAT.BBC` y contrasta los `CHK=` de todas las pruebas para verificar la integridad aritmética antes de usar el binario en producción.