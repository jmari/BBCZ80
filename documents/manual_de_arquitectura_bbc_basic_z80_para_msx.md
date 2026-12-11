# Manual de Arquitectura: Librerías, Heap y Ámbito en BBC BASIC (Z80) para MSX

Este documento detalla la arquitectura interna de **BBC BASIC (Z80) v5.00** en MSX-DOS 2 respecto a la organización de la memoria (heap y pila), la carga y ciclo de vida de librerías mediante `INSTALL`, el mecanismo de paso de parámetros en procedimientos y funciones, y las reglas de visibilidad de variables.

---

## 1. Mapa de memoria y ubicación del Heap

En el port de BBC BASIC (Z80) sobre MSX-DOS 2, el espacio de trabajo disponible para el usuario (aproximadamente ~26 KB útiles) se distribuye de forma lineal entre `PAGE` y `HIMEM`:

```text
+-------------------------------------------------------+  HIMEM (tope de RAM)
| Pila del sistema (Stack)                              |  <- Crece hacia ABAJO (SP)
| Marcos PROC/FN, GOSUB, FOR, REPEAT, valores LOCAL     |
+-------------------------------------------------------+  SP
|                                                       |
|               ESPACIO LIBRE DISPONIBLE                |
|                                                       |
+-------------------------------------------------------+  FREE (VARTOP)
| Heap (Variables dinámicas y Librerías INSTALL)        |  <- Crece hacia ARRIBA
| Variables, arrays, buffers DIM, cadenas, librerías    |
+-------------------------------------------------------+  LOMEM (por defecto = TOP)
| Programa principal tokenizado                         |
| (en el build actual, PAGE ≈ &7508)                    |
+-------------------------------------------------------+  PAGE
```

### Puntos clave de memoria
* **Relación `TOP` y `LOMEM`:** Al iniciar o cargar un programa, `LOMEM` se fija igual a `TOP` (el final del programa principal). En cuanto se crea la primera variable dinámica, se dimensiona un array o se ejecuta `INSTALL`, el heap comienza a crecer desde `LOMEM` hacia arriba.
* **Variables estáticas residentes (`A%`–`Z%` y `@%`):** No residen en el heap. Ocupan una tabla fija dentro de la RAM interna del intérprete. Por ello:
  * No consumen espacio del heap.
  * No se borran al ejecutar `CLEAR` ni `CHAIN`.
  * Su acceso es más rápido que el de las variables dinámicas.

---

## 2. Carga de librerías con `INSTALL`

El comando `INSTALL "nombre"` carga un archivo BBC BASIC **tokenizado** (`.BBC`) en memoria para que sus procedimientos (`DEF PROC`) y funciones (`DEF FN`) puedan invocarse desde el programa principal como si formaran parte de él.

### Funcionamiento interno
1. **Asignación en el Heap:** El intérprete reserva espacio en la cima actual del heap (`FREE`), carga el archivo completo desde disco mediante `OSLOAD` y actualiza el puntero de fin de heap.
2. **Lista enlazada de librerías (`LIBASE`):** Cada librería instalada se enlaza en una lista interna. Cuando el programa ejecuta una llamada a `PROCnombre` o `FNnombre`:
   * Primero busca `DEF PROCnombre` o `DEF FNnombre` en el programa principal (`PAGE` → `TOP`).
   * Si no la encuentra, recorre secuencialmente la lista de librerías instaladas en el heap.
   * **Prioridad:** Si existe una definición con el mismo nombre en el programa principal y en una librería, **siempre prevalece la del programa principal** (lo que permite sobreescribir rutinas de librería).
3. **Caché de punteros:** Tras la primera búsqueda lineal, el intérprete registra la dirección de la rutina en las tablas de procedimientos/funciones dentro del heap para acelerar llamadas posteriores.

### Ciclo de vida frente a `CLEAR` y `RUN`
* Dado que las librerías instaladas viven en el heap, **`CLEAR` y `RUN` reinician el heap** (`FREE = LOMEM`), descartando cualquier librería instalada previamente.
* **Buena práctica:** Ejecutar las sentencias `INSTALL` al inicio del programa principal (tras arrancar con `RUN` y antes de invocar ninguna rutina de la librería).
* Si se instalan librerías desde el modo inmediato para usarlas en pruebas, hay que evitar ejecutar `CLEAR` o `RUN` (o bien elevar `LOMEM` manualmente por encima de las librerías instaladas).

---

## 3. Limitaciones de las librerías `INSTALL`

1. **Solo accesibles mediante `PROC` y `FN`:** No se puede saltar a una librería con `GOTO` ni `GOSUB` desde el programa principal. El código suelto fuera de un `DEF PROC` / `DEF FN` dentro de la librería no se ejecuta automáticamente al hacer `INSTALL`.
2. **Formato tokenizado obligatorio:** El archivo debe haberse guardado previamente con `SAVE` (`.BBC` binario tokenizado), no como texto plano ASCII.
3. **Invisibles para `LIST` y `SAVE`:** Al guardar el programa principal con `SAVE`, solo se vuelca el rango `PAGE` → `TOP`. Las librerías cargadas con `INSTALL` no se incluyen en el archivo guardado.
4. **Restricciones con `DATA` / `READ` / `RESTORE`:** El puntero de lectura de `DATA` opera sobre el programa principal. Usar `RESTORE línea` apuntando a una línea dentro de una librería fallará o leerá datos erróneos del programa principal. Si una librería necesita tablas constantes, conviene inicializarlas en un `PROCinit` o almacenarlas en arrays/bloques `DIM`.
5. **Consumo directo de la RAM del usuario (~26 KB):** A diferencia de los drivers en segmentos del mapper de MSX-DOS 2 (como `sound.lib` o `ppi.lib`), las librerías `INSTALL` consumen directamente la memoria libre del heap entre `LOMEM` y `HIMEM`.
6. **Depuración y `ERL`:** Si se produce un error en tiempo de ejecución dentro de una librería, `ERL` devolverá el número de línea interno de dicha librería, no la línea del programa principal desde la que se realizó la llamada.
7. **Sin descarga selectiva:** No existe un comando `UNINSTALL`. Para liberar la memoria ocupada por librerías instaladas es necesario reiniciar el heap con `CLEAR` o `NEW`.

---

## 4. Paso de parámetros entre funciones y procedimientos

El paso de parámetros en BBC BASIC (Z80) v5.00 se realiza íntegramente utilizando la **pila del sistema (`SP`)**.

### 4.1. Paso por valor (por defecto)
```bbcbasic
PROCmover(x%, y%)
...
DEF PROCmover(px%, py%)
  px% = px% + 1
ENDPROC
```
1. El llamador evalúa las expresiones de los argumentos (`x%`, `y%`) de izquierda a derecha y apila los resultados temporales.
2. El intérprete guarda en la pila los **valores previos** de las variables formales (`px%`, `py%`), actuando como un `LOCAL` implícito.
3. Asigna los valores evaluados a `px%` y `py%`.
4. Al ejecutar `ENDPROC` (o `=expresión` en una `FN`), restaura los valores previos de `px%` y `py%` desde la pila.

### 4.2. Paso por referencia (`RETURN`)
Anteponiendo la palabra clave `RETURN` a un parámetro formal, cualquier modificación dentro del procedimiento o función se refleja en la variable original del llamador:
```bbcbasic
PROCsumar(total%, 10)
...
DEF PROCsumar(RETURN v%, inc%)
  v% = v% + inc%
ENDPROC
```
* Al entrar, el intérprete apila la dirección (puntero) de la variable original (`total%`) junto con el valor previo de `v%`.
* Al salir (`ENDPROC`), copia el valor final de `v%` en `total%` y restaura el valor anterior de `v%`.

### 4.3. Paso de arrays completos
Los arrays se pasan indicando su nombre seguido de paréntesis vacíos `()`:
```bbcbasic
PROCprocesar(mapa&())
...
DEF PROCprocesar(a&())
  a&(0, 0) = 1
ENDPROC
```
* Los arrays se pasan **siempre por referencia**: se transfiere el puntero al descriptor del array en el heap, sin duplicar sus datos en memoria.

### 4.4. Retorno de funciones (`FN`)
Una función finaliza con `=expresión` (numérica o de cadena según si el nombre termina en `$`). El intérprete evalúa la expresión, restaura todos los parámetros formales y variables `LOCAL` desde la pila, y devuelve el resultado al punto de llamada.

---

## 5. Visibilidad y ámbito de las variables

BBC BASIC utiliza **ámbito dinámico** (no léxico) y **todas las librerías comparten el mismo espacio de nombres de variables que el programa principal**.

| Tipo de variable | Visibilidad | Almacenamiento | Duración |
| :--- | :--- | :--- | :--- |
| **Variable normal** (`x%`, `a$`) | Global (programa + todas las librerías) | Heap (`LOMEM` → `FREE`) | Hasta `CLEAR` / `RUN` / `NEW` |
| **Estática residente** (`A%`–`Z%`) | Global (programa + todas las librerías) | RAM fija del intérprete | Persiste tras `CLEAR` / `CHAIN` |
| **`LOCAL var`** | Local al `PROC`/`FN` actual **y a cualquier `PROC`/`FN` llamado desde él** | Valor previo guardado en Pila (`SP`) | Se restaura al salir (`ENDPROC` o `=`) |

### Reglas y buenas prácticas al diseñar librerías
1. **Declarar siempre `LOCAL` las variables de trabajo:** Cualquier variable asignada dentro de una librería sin `LOCAL` pasa a ser global y puede colisionar silenciosamente con variables del programa principal.
2. **Proteger las estáticas `A%`–`Z%`:** Si una librería utiliza variables estáticas como `I%` o `X%` por velocidad, debe declararlas `LOCAL I%, X%` al inicio del procedimiento para no corromper los bucles del llamador.
3. **Arrays locales (`LOCAL` + `DIM`):** En BBC BASIC (Z80) no es válido dimensionar un array dentro de la propia línea `LOCAL` (ej. `LOCAL p%(7)` produce `Bad use of array`). Para usar un array local debe declararse en dos pasos:
   ```bbcbasic
   LOCAL p%()
   DIM p%(7)
   ```
   Como alternativa más rápida en rutinas frecuentes, se puede usar un array global dimensionado al inicio con un prefijo único de la librería.
4. **Convención de prefijos:** Para evitar colisiones en el espacio global compartido, conviene prefijar las rutinas y variables de estado persistente de cada librería (por ejemplo: `PROCgfx_...`, `FNnet_...`, `lib_state%`).