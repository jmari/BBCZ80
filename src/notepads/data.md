# DATA

```bbcbasic
100 DATA 1,1, 1,-1, -1,-1, -1,1
110 DATA "HOLA", "BBC", 42
```

- Si una cadena contiene comas, dos puntos o espacios significativos al inicio, conviene encerrarla entre comillas dobles (`"..."`).
- Las líneas `DATA` no se ejecutan por sí solas cuando el flujo del programa pasa por ellas; simplemente actúan como almacén de datos.

### 2. Leer datos con `READ`

`READ` toma el siguiente elemento disponible de la secuencia de `DATA` y lo asigna a una variable (numérica o de cadena, según corresponda):

```bbcbasic
200 FOR I%=1 TO 4
210   READ X(I%), Y(I%)
220 NEXT I%
```

- En cada vuelta se leen **dos** valores (`X(I%)` y `Y(I%)`), avanzando el puntero interno de lectura.
- Si intentas ejecutar `READ` cuando ya no quedan más elementos en todo el programa, BBC BASIC detiene la ejecución con el error `Out of data`.

### 3. Reiniciar o saltar con `RESTORE`

BBC BASIC mantiene un puntero interno que recorre todas las sentencias `DATA` en orden de número de línea:

- **`RESTORE`** (sin argumentos): devuelve el puntero de lectura al **primer** elemento `DATA` del programa.
- **`RESTORE <número_de_línea>`**: sitúa el puntero de lectura en la primera sentencia `DATA` a partir de ese número de línea (o en esa misma línea si contiene `DATA`), lo cual es muy útil cuando una rutina o procedimiento tiene su propio bloque `DATA`:

```bbcbasic
6530 RESTORE 6540
6540 DATA 5,5, 5,-5, -5,-5, -5,5
```

### 4. Buenas prácticas en BBC BASIC

- **Usar `RESTORE <línea>` dentro de procedimientos (`DEF PROC...`):** Si un procedimiento lee un bloque `DATA` concreto y puede llamarse más de una vez, hacer `RESTORE <línea_data>` al inicio garantiza que siempre lea desde el principio de su tabla y no dependa de dónde quedó el puntero antes.
- **Ahorrar memoria:** Cada línea `DATA` ocupa RAM del programa. En programas grandes del BBC Micro, agrupar valores en bloques o eliminar comentarios (`REM`) innecesarios ayuda a no quedarse sin memoria.
