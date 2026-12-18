# Tutorial: Motor de Aventuras Conversacionales para MSX2 (BBC BASIC V5)

Una aventura conversacional (o aventura de texto) funciona como un libro interactivo en el que el ordenador hace de narrador y tú escribes qué quieres hacer (*«abre la caja»*, *«ve al norte»*). Con este motor en BBC BASIC para MSX2 no necesitas experiencia previa en el género: el sistema se encarga de entender el español, comprobar la física de los objetos y guardar partidas para que tú solo tengas que diseñar las habitaciones, los objetos y la historia.

## 1. Glosario básico: la jerga explicada sin rodeos

Antes de empezar, conviene tener claros los conceptos que aparecen en cualquier aventura y en este motor:

* **Sala o localidad (`G_SALA%`):** Cada lugar del mapa donde puede estar el jugador (un sótano, una galería, un faro). Se identifica con un número positivo (`1`, `2`, `3`...).

* **Inventario:** Los objetos que el jugador lleva encima. En este motor, el inventario es simplemente una «sala especial» con el número **`-1`**.

* **Parser (analizador):** El «oído» del juego. Lee la frase que escribe el jugador, quita tildes y mayúsculas, identifica el verbo, separa los objetos y comprueba si la orden tiene sentido.

* **Intención (verbo semántico):** En los juegos antiguos había que adivinar la palabra exacta del programador. Aquí el clasificador (`TRIGRAM.BBC`) agrupa decenas de sinónimos y erratas en **16 intenciones fijas** (por ejemplo, *romper*, *apalancar*, *reventar* y hasta la errata *deserajar* se traducen todas a la intención `4`: **forzar**).

* **Alias (sinónimos de objetos):** Otros nombres con los que el jugador podría llamar a un mismo objeto. Si creas *«la barra de hierro»* con alias `barra|palanca|hierro`, el jugador podrá referirse a ella con cualquiera de esas palabras.

* ***Affordances*** **(propiedades físicas):** Etiquetas que describen qué se puede hacer físicamente con un objeto (si se puede coger, si arde, si corta, si está cerrado con llave). Gracias a ellas, el motor deduce solo si una acción es posible y explica por qué falla sin que tengas que programar cada caso absurdo a mano.

* **Contenedor (opaco o transparente):** Un objeto que puede guardar otros objetos dentro (una caja, un armario, una vitrina). Si es **opaco** y está cerrado, lo de dentro es invisible; si es **transparente** y está cerrado, puedes mirarlo pero no cogerlo hasta abrirlo.

* **PNJ (Personaje No Jugador):** Cualquier personaje controlado por el ordenador (un robot, un mercader, un guardia). Puede llevar su propio inventario, moverse por el mapa, hablar y obedecer órdenes.

* **Enclítico:** El pronombre pegado al final de un verbo en español (*coge**la***, *abre**lo***, *corta**la***). El motor recuerda el último objeto que usaste para saber a qué te refieres con *-la* o *-lo*.

* **Huérfano (*orphan*):** Una orden incompleta, como escribir solo *«coger»* o *«ir»*. En lugar de dar error, el juego te pregunta (*«Sobre que quieres coger?»*) y recuerda tu verbo para que en el turno siguiente solo tengas que contestar *«la barra»*.

* **Flag (bandera o interruptor):** Una variable numérica (o un bit dentro de una variable) que guarda si algo ya ha ocurrido en la historia (por ejemplo: *¿ya se ha abierto el pasadizo secreto?*, *¿ya le diste la medicina al guardia?*).

* **Metacomando:** Una orden dirigida al programa y no al personaje de la historia, como `GUARDAR`, `CARGAR` o `SALIR`.

## 2. Cómo encajan las cinco piezas en tu MSX2

En BBC BASIC para MSX-DOS 2 cada librería instalada con `INSTALL` vive en su propio banco de 16 KB de memoria (Página 2), dejando casi toda la memoria principal libre para tu historia:

* **`TRIGRAM.BBC` (el traductor de verbos):** Toma el verbo escrito por el jugador y, usando una tabla pre-entrenada de 4 KB (`WEIGHTS.BIN`), decide cuál de las 16 intenciones es y con cuánta seguridad.

* **`WORLD.BBC` (el almacén y las leyes físicas):** Guarda hasta **48 objetos (`0..47`)**, dónde está cada uno, qué propiedades tiene, comprueba si una acción es físicamente posible y gestiona el guardado/carga en disco.

* **`PLIST.BBC` (listas y encadenamiento):** Normaliza el texto, interpreta direcciones, enclíticos, listas múltiples (`todo menos...`) y trocea frases con varias órdenes seguidas.

* **`PARSER.BBC` (el director de orquesta):** Coordina la sintaxis, los huérfanos, las confirmaciones `(S/N)` y las órdenes a PNJs; consulta a `TRIGRAM.BBC`, `PLIST.BBC` y `WORLD.BBC` y te entrega el resultado listo para ejecutar.

* **`DEMO.BBC` (tu aventura):** El programa principal que tú modificas. Aquí defines tus objetos, tus descripciones de salas, las conexiones del mapa y tus puzles.

### Preparación inicial en MSX-DOS 2 (una sola vez)

Los archivos `.TXT` son texto plano para que BBC BASIC los importe y los guarde en formato interno (`.BBC`). Desde BBC BASIC en tu MSX2, en una imagen `.dsk` limpia junto a `WEIGHTS.BIN` (4.096 bytes), ejecuta en orden:

1. `NEW` → `*EXEC TRIGRAM.TXT` → `SAVE "TRIGRAM.BBC"`

2. `NEW` → `*EXEC WORLD.TXT` → `SAVE "WORLD.BBC"`

3. `NEW` → `*EXEC PLIST.TXT` → `SAVE "PLIST.BBC"`

4. `NEW` → `*EXEC PARSER.TXT` → `SAVE "PARSER.BBC"`

5. `NEW` → `*EXEC DEMO.TXT` → `SAVE "DEMO.BBC"` → `RUN`

## 3. Todas las opciones del motor para crear tu aventura

Crear una aventura consiste en configurar cuatro cosas dentro de tu programa principal (`DEMO.BBC`): **los objetos**, **las habitaciones y el mapa**, **los puzles/respuestas** y **el bucle de juego**.

### A. Cómo crear objetos, contenedores y personajes (`PROCwld_addobj`)

Cada elemento con el que el jugador pueda interactuar (una llave, una puerta, una vitrina o un personaje) se registra al principio del programa con una sola línea:

```
PROCwld_addobj(id%, nombre$, alias$, loc%, aff%, fuerza%)

```

* **`id%` (`0..47`):** Número único de identificación del objeto.

* **`nombre$`:** Cómo lo nombrará el juego en los mensajes (con artículo si es objeto, p. ej. `"la caja"`, o nombre propio si es personaje, p. ej. `"Floyd"`).

* **`alias$`:** Lista de sinónimos en minúsculas separados por barras `|` (p. ej. `"caja|cajon|cofre|arcon"`). El parser también compara las 5 primeras letras, así que `destornillador` coincidirá con `desto`.

* **`loc%` (dónde empieza):**

  * Número positivo (`1`, `2`, `3`...): en esa sala.

  * `-1`: en el inventario del jugador desde el principio.

  * `FNwld_in(cid%)`: **dentro del contenedor `cid%`** o **en manos del PNJ `cid%`** (admite hasta 4 niveles de anidación).

  * `0`: fuera del juego (oculto hasta que un evento lo mueva a una sala con `PROCwld_setloc`).

* **`aff%` (propiedades físicas):** Suma de los valores de la siguiente tabla.

* **`fuerza%` (`0..10`):** Para una herramienta de palanca es su **resistencia**; para un objeto clavado es su **dureza**. Al intentar forzar, el motor exige que `fuerza(herramienta) >= fuerza(objeto)`.

### B. Tabla completa de propiedades físicas (`aff%`)

Para dar varias propiedades a un objeto, **solo tienes que sumarlas** (por ejemplo, una llave portátil es `1 + 512`, y una vitrina cerrada con llave, contenedor y transparente es `2 + 4 + 1024 + 4096`):

| Valor | Nombre | Qué le permite o impide hacer al motor | 
| ----- | ----- | ----- | 
| **`1`** | `PORTABLE` | El jugador (o un PNJ) puede cogerlo y meterlo en contenedores. Sin este bit, responde *«No se puede cargar con...»*. | 
| **`2`** | `ABRIBLE` | Se puede intentar abrir (`ABRIR`). | 
| **`4`** | `CERRADO` | Tiene cerradura: `ABRIR` falla salvo que se use un objeto con bit `512` (`LLAVE`) que el actor lleve encima. | 
| **`8`** | `CLAVADO` | Está sellado o atascado: `ABRIR` avisa de que está clavado y responde a `FORZAR` con una `PALANCA`. | 
| **`16`** | `PALANCA` | Sirve como herramienta para `FORZAR`. Si el jugador no dice con qué forzar, el motor la elige automáticamente del inventario. | 
| **`32`** | `AFILADO` | Sirve como herramienta para `CORTAR` (selección automática del inventario). | 
| **`64`** | `CORTABLE` | Acepta la intención `CORTAR`. | 
| **`128`** | `INFLAMABLE` | Acepta la intención `QUEMAR` / encender. | 
| **`256`** | `FUEGO` | Fuente de llama o calor para `QUEMAR` (selección automática del inventario). | 
| **`512`** | `LLAVE` | Desbloquea objetos con bit `4` mediante `abre X con llave` o `mete llave en X`. | 
| **`1024`** | `CONTENEDOR` | Puede alojar objetos dentro con `mete X en Y` (siempre que también tenga el bit `2048`). | 
| **`2048`** | `ABIERTO` | Indica que ya está abierto; hace visibles y accesibles todos los objetos colocados con `FNwld_in(id%)`. | 
| **`4096`** | `TRANSPARENTE` | Combinado con un contenedor cerrado (sin `2048`), permite `EXAMINAR` lo de dentro, pero bloquea cogerlo con *«Tendras que abrir ... antes.»*. | 
| **`8192`** | `PNJ` | Marca a un personaje vivo: acepta `HABLAR`, `DAR` y recibir órdenes. Los objetos en `FNwld_in(pnj%)` son visibles pero protegidos (*«Floyd no dejara que le quites...»*). | 

### C. Las 16 intenciones (`FNpar_intent`) y las 12 direcciones (`FNpar_dir`)

Cuando el parser aprueba una orden, te dice qué acción quiere hacer el jugador mediante un número del `0` al `15`:

| ID | Intención | Qué comprueba automáticamente el motor antes de pasártela | 
| ----- | ----- | ----- | 
| **`0`** | `coger` | Que sea `PORTABLE` (`1`), alcanzable y no esté ya en el inventario del actor. | 
| **`1`** | `soltar` | Que el actor lo lleve encima. | 
| **`2`** | `examinar` | Permite mirar la sala (`o1% = -1`) o cualquier objeto visible (incluso tras cristal transparente o en manos de un PNJ). | 
| **`3`** | `abrir` | Comprueba `ABRIBLE` (`2`), que no esté ya `ABIERTO` (`2048`), ni `CLAVADO` (`8`), ni `CERRADO` (`4`) sin `LLAVE` (`512`). | 
| **`4`** | `forzar` | Comprueba `CERRADO`/`CLAVADO` (`4` u `8`), busca `PALANCA` (`16`) en inventario y verifica `fuerza(palanca) >= fuerza(objeto)`. | 
| **`5`** | `cortar` | Comprueba `CORTABLE` (`64`) y busca un objeto `AFILADO` (`32`) en el inventario. | 
| **`6`** | `quemar` | Comprueba `INFLAMABLE` (`128`) y busca una fuente de `FUEGO` (`256`) en el inventario. | 
| **`7`** | `insertar` | Comprueba `PORTABLE` en inventario y `CONTENEDOR` + `ABIERTO` en el destino (o `LLAVE` + `CERRADO` para abrir). | 
| **`8`** | `usar` | Libre para puzles personalizados (palancas de pared, botones, máquinas). | 
| **`9`** | `hablar` | Comprueba que el destino sea un `PNJ` (`8192`). | 
| **`10`** | `ir` | Rellena `FNpar_dir` con la dirección `0..11` (o pregunta *«Hacia donde quieres ir?»* si falta). | 
| **`11`** | `empujar` | Libre para mover muebles, pulsar botones o activar trampas. | 
| **`12`** | `tirar` | Libre para jalar cuerdas, palancas o lanzar objetos. | 
| **`13`** | `combinar` | Libre para unir o atar `o1%` con `o2%`. | 
| **`14`** | `dar` | Comprueba que el actor lleve `o1%` y, si das tú, que `o2%` sea un `PNJ` (`8192`). | 
| **`15`** | `inventario` | Lista los objetos del jugador (`-1`) o del PNJ (`FNwld_in(npc%)`). | 

Las **12 direcciones** que entiende el parser (tanto sueltas como tras un verbo de movimiento) son:

| `FNpar_dir` | Nombre (`FNpar_dirname$`) | Palabras que reconoce el jugador | 
| ----- | ----- | ----- | 
| **`0` / `1` / `2` / `3`** | `norte` / `sur` / `este` / `oeste` | `n`, `norte`, `s`, `sur`, `e`, `este`, `o`, `oeste`, `w` | 
| **`4` / `5` / `6` / `7`** | `noreste` / `noroeste` / `sureste` / `suroeste` | `ne`, `no`, `nw`, `se`, `so`, `sw` y nombres completos | 
| **`8` / `9`** | `arriba` / `abajo` | `arriba`, `arr`, `u`, `sube`, `subir` / `abajo`, `aba`, `d`, `baja`, `bajar` | 
| **`10` / `11`** | `dentro` / `fuera` | `dentro`, `adentro`, `entra`, `entrar` / `fuera`, `afuera`, `sal`, `salir` | 

### D. Los 5 códigos de respuesta del parser (`st% = FNpar_parse(cmd$, G_SALA%)`)

Tu bucle principal solo mira el número `st%` que devuelve el parser y actúa según esta tabla:

| `st%` | Significado | Qué debe hacer tu programa | 
| ----- | ----- | ----- | 
| **`0`** | No entendido o frase vacía | Imprimir `FNpar_msg$` y cancelar la cola pendiente (`PROCpar_clearq`). | 
| **`1`** | **Acción válida** | Ejecutar tu rutina `PROC_ejecutar` usando `FNpar_intent`, `FNpar_o1`, `FNpar_o2`, `FNpar_dir` y `FNpar_npc`. | 
| **`2`** | **Confirmación inteligente** | El clasificador dudó entre dos verbos. Imprimir `FNpar_msg$` (*«Quieres intentar ...? (S/N)»*). Si el jugador pulsa `S`, llamar a `st% = FNpar_confirm(G_SALA%)`. | 
| **`3`** | **Fallo físico o de visibilidad** | Imprimir `FNpar_msg$` (la explicación exacta del porqué falló). Si era una orden simple (`FNpar_count <= 1`), abortar el resto de órdenes encadenadas con `PROCpar_clearq`. | 
| **`4`** | **Huérfano (*orphan*)** | Falta objeto o dirección. Imprimir `FNpar_msg$` y esperar la respuesta del jugador en el turno siguiente. | 

### E. Guardar y cargar partida en disco (MSX-DOS 2)

`WORLD.BBC` guarda en un fichero binario `.SAV` (con verificación de integridad por *checksum*) la sala actual (`G_SALA%`), un número de 16 bits propio de tu juego (donde puedes guardar `G_FLAGS%` con el estado de tus puzles), el último objeto para enclíticos y el estado completo (`loc%` y `aff%`) de todos los objetos:

* **Guardar:** `ok% = FNwld_save("PARTIDA.SAV", G_SALA%, G_FLAGS%)`

* **Cargar:** si `FNwld_load("PARTIDA.SAV")` devuelve `TRUE`, limpia el parser con `PROCpar_clear`, recupera `G_SALA% = FNwld_sala` y `G_FLAGS% = FNwld_flags`, y describe la sala.

## 4. Cómo crear habitaciones y moverte entre ellas (ejemplo paso a paso)

En una aventura, una habitación no es nada mágico: es simplemente **un número (`G_SALA%`)** asociado a:

1. Un texto descriptivo en `PROC_describir`.

2. Unas reglas de conexión en `PROC_mover`.

### Paso 1: Dibuja tu mapa en papel

Imagina un pequeño mapa de **3 habitaciones**:

```
   [ Sala 2: BIBLIOTECA ]  <--(Oeste / Este)-->  [ Sala 3: DESPACHO SECRETO ]
            ^                                       (oculto tras una estatua)
            | (Norte / Sur)
            v
   [ Sala 1: SOTANO HUMEDO ]

```

* Desde la **Sala 1** (*Sótano Húmedo*), ir al **Norte (`0`)** te lleva a la **Sala 2**.

* Desde la **Sala 2** (*Biblioteca*), ir al **Sur (`1`)** te devuelve a la **Sala 1**.

* Desde la **Sala 2**, ir al **Este (`2`)** te lleva a la **Sala 3** (*Despacho Secreto*), **pero solo si antes has abierto el pasadizo** (es decir, si el flag `G_PASS% = TRUE`).

* Desde la **Sala 3**, ir al **Oeste (`3`)** te devuelve a la **Sala 2**.

### Paso 2: Describe cada habitación en `PROC_describir`

En BBC BASIC usamos `CASE G_SALA% OF` para imprimir el título, la descripción y las salidas visibles. El bucle `FOR i% = 0 TO G_MAXO%` que viene debajo ya se encarga solo de listar todos los objetos que estén en esa habitación:

```
DEF PROC_describir
LOCAL i%, c$
CASE G_SALA% OF
  WHEN 1:
    PRINT "=== SOTANO HUMEDO ==="
    PRINT "Las paredes gotean agua fria. Una escalera sube hacia el norte."
    PRINT "[Salidas: NORTE]"
  WHEN 2:
    PRINT "=== BIBLIOTECA ANTIGUA ==="
    PRINT "Estanterias polvorientas rodean la sala."
    IF (G_FLAGS% AND 1) <> 0 THEN
      PRINT "Detras de la estatua desplazada se abre un pasadizo hacia el este."
      PRINT "[Salidas: SUR, ESTE]"
    ELSE
      PRINT "En la pared este destaca una pesada estatua de piedra."
      PRINT "[Salidas: SUR]"
    ENDIF
  WHEN 3:
    PRINT "=== DESPACHO SECRETO ==="
    PRINT "Un cuarto oculto iluminado por un tragaluz."
    PRINT "[Salidas: OESTE]"
ENDCASE
PRINT "Ves aqui:";
FOR i% = 0 TO G_MAXO%
  IF FNwld_getloc(i%) = G_SALA% THEN
    PRINT " [" + FNwld_name$(i%) + "]";
    IF (FNwld_getaff(i%) AND 2048) <> 0 THEN
      c$ = FNwld_contents$(i%)
      IF c$ <> "" THEN PRINT " (dentro:" + c$ + ")";
    ENDIF
  ENDIF
NEXT i%
PRINT
ENDPROC

```

> **Truco importante:** Fíjate en `(G_FLAGS% AND 1) <> 0`. Usar bits de una sola variable entera `G_FLAGS%` (bit `1` para el pasadizo, bit `2` para otro puzle, bit `4` para otro...) permite guardar hasta 16 interruptores de historia automáticamente dentro de `FNwld_save(f$, G_SALA%, G_FLAGS%)`.

### Paso 3: Conecta las salidas en `PROC_mover`

Cuando el jugador escribe `n`, `ve al norte`, `este`, `e` o `floyd, ve al sur`, el parser llama a `PROC_ejecutar` con `act% = 10` (`ir`) y le pasa `dir%` (`0=norte, 1=sur, 2=este, 3=oeste...`) y `npc%` (`-1` si eres tú, o el ID del personaje si se mueve un PNJ):

```
DEF PROC_mover(dir%, npc%)
LOCAL dst%, cur%
IF npc% < 0 THEN cur% = G_SALA% ELSE cur% = FNwld_getloc(npc%)
dst% = -1

REM --- Mapa de conexiones (cur% = sala actual, dir% = direccion) ---
IF cur% = 1 AND dir% = 0 THEN dst% = 2          : REM Sala 1 + Norte -> Sala 2
IF cur% = 2 AND dir% = 1 THEN dst% = 1          : REM Sala 2 + Sur   -> Sala 1
IF cur% = 2 AND dir% = 2 THEN                   : REM Sala 2 + Este  -> Sala 3 (si esta abierto)
  IF (G_FLAGS% AND 1) <> 0 THEN dst% = 3
ENDIF
IF cur% = 3 AND dir% = 3 THEN dst% = 2          : REM Sala 3 + Oeste -> Sala 2

REM --- Si no hay salida valida, avisamos ---
IF dst% < 0 THEN
  PRINT "No hay salida hacia " + FNpar_dirname$(dir%) + "."
ELSE
  IF npc% < 0 THEN
    G_SALA% = dst%
    PROC_describir
  ELSE
    PROCwld_setloc(npc%, dst%)
    PRINT FNwld_name$(npc%) + " se marcha hacia el " + FNpar_dirname$(dir%) + "."
  ENDIF
ENDIF
ENDPROC

```

Con esto ya puedes moverte por las 3 habitaciones escribiendo simplemente `n`, `norte`, `ve al sur`, `e`, `oeste`, o incluso mandando a Floyd con `floyd, ve al norte`.

## 5. Cómo crear un puzle completo paso a paso

Un buen puzle de aventura conversacional siempre tiene **tres ingredientes**:

1. **Una pista** (qué ve el jugador al examinar).

2. **Un obstáculo** (algo que no funciona hasta que se cumple una condición).

3. **Una recompensa** (un cambio en el mundo: se abre una salida, aparece un objeto o cambia un estado).

Vamos a montar un puzle clásico en la **Sala 2 (Biblioteca)** que aprovecha el mapa anterior:

> **El puzle:** En la Biblioteca hay una **estatua pesada** (`id 7`) con unas marcas de arrastre en el suelo. Si intentas **empujarla** tú solo, pesa demasiado. Si le pides a **Floyd** (`id 5`) que la empuje —o si antes has engrasado la base—, la estatua se desliza, activa el bit `1` de `G_FLAGS%` y revela el **Despacho Secreto (Sala 3)**, donde hay un **pergamino en blanco** (`id 8`). Si **quemas/calientas** el pergamino con un **mechero** (`id 9`), aparece un código secreto escrito con tinta invisible.

### Paso 1: Define los objetos del puzle al inicio del programa

```
G_MAXO% = 9
G_FLAGS% = 0
REM (Objetos 0..4 y 6 de la demo...)
PROCwld_addobj(5, "Floyd", "floyd|robot|androide", 1, 8192, 9)
PROCwld_addobj(7, "la estatua", "estatua|piedra|busto", 2, 0, 10)
PROCwld_addobj(8, "el pergamino", "pergamino|papel|nota", 3, 1+128, 1)
PROCwld_addobj(9, "el mechero", "mechero|encendedor|llama", 1, 1+256, 1)

```

Fíjate en cómo trabajan las propiedades físicas a tu favor sin escribir ni una línea extra:

* `la estatua` tiene `aff% = 0` (no es portable: si intentas `coge la estatua`, `WORLD.BBC` ya te frena solo).

* `el pergamino` tiene `1 + 128` (`PORTABLE + INFLAMABLE`) y empieza en la **Sala 3**.

* `el mechero` tiene `1 + 256` (`PORTABLE + FUEGO`) y empieza en la **Sala 1**. Si intentas `quema el pergamino` sin llevar el mechero, `WORLD.BBC` ya responde automáticamente *«No hay fuego para encender el pergamino.»*.

### Paso 2: Añade las pistas al examinar (`WHEN 2:` en `PROC_ejecutar`)

Dentro de `PROC_ejecutar`, en el caso `WHEN 2:` (`examinar`), añade descripciones personalizadas según el ID del objeto (`o1%`):

```
  WHEN 2:
    IF o1% < 0 THEN
      PROC_describir
    ELSE
      IF o1% = 7 THEN
        PRINT "Es una estatua de piedra maciza. En el suelo hay surcos de haber sido deslizada."
      ELSE
        IF o1% = 8 THEN
          IF (G_FLAGS% AND 2) <> 0 THEN
            PRINT "El calor ha revelado unas letras rojas: 'CLAVE: 4815'."
          ELSE
            PRINT "Parece un pergamino en blanco, pero huele ligeramente a zumo de limon."
          ENDIF
        ELSE
          PRINT "Examinas " + FNwld_name$(o1%) + "."
        ENDIF
      ENDIF
      IF (FNwld_getaff(o1%) AND (2048 + 4096)) <> 0 THEN
        IF FNwld_contents$(o1%) <> "" THEN PRINT "Dentro ves:" + FNwld_contents$(o1%)
      ENDIF
    ENDIF

```

### Paso 3: Programa la lógica de empujar (`WHEN 11:`) y calentar/quemar (`WHEN 6:`)

Añade estos dos bloques dentro del `CASE act% OF` de `PROC_ejecutar`:

```
  WHEN 11:
    REM --- Puzle 1: Empujar la estatua (id 7) ---
    IF o1% = 7 THEN
      IF (G_FLAGS% AND 1) <> 0 THEN
        PRINT "La estatua ya esta apartada y el pasadizo al este sigue abierto."
      ELSE
        IF npc% = 5 THEN
          G_FLAGS% = G_FLAGS% OR 1
          PRINT "Floyd apoya sus brazos hidraulicos y desplaza la estatua con un crujido!"
          PRINT "Detras queda al descubierto un pasadizo secreto hacia el ESTE."
        ELSE
          PRINT "Empujas con todas tus fuerzas, pero la estatua pesa demasiado para ti solo."
        ENDIF
      ENDIF
    ELSE
      PRINT "Empujar " + FNwld_name$(o1%) + " no produce ningun efecto."
    ENDIF

  WHEN 6:
    REM --- Puzle 2: Calentar el pergamino (id 8) con el mechero ---
    IF o1% = 8 THEN
      IF (G_FLAGS% AND 2) <> 0 THEN
        PRINT "El codigo secreto ya es visible en el pergamino."
      ELSE
        G_FLAGS% = G_FLAGS% OR 2
        PRINT "Acercas la llama de " + FNwld_name$(o2%) + " sin quemar el papel..."
        PRINT "Poco a poco aparece un texto oculto: 'CLAVE: 4815'!"
      ENDIF
    ELSE
      PRINT suj$ + ": enciende " + FNwld_name$(o1%) + " con " + FNwld_name$(o2%) + "."
    ENDIF

```

### Cómo se juega este puzle en tu MSX2

1. En la **Sala 1**: `coge el mechero` → `floyd, ve al norte` → `n`

2. En la **Sala 2**: `examina la estatua` (ves los surcos) → `empuja la estatua` (pesa demasiado) → `floyd, empuja la estatua` (¡se abre el pasadizo al este!).

3. Escribes `e` para entrar en la **Sala 3** (*Despacho Secreto*).

4. Escribes `examina el pergamino` (huele a limón) → `calienta el pergamino` (el motor coge el mechero de tu inventario automáticamente y revela la clave `4815`).

## 6. Ejemplo completo: partida guiada en `DEMO.BBC`

`DEMO.BBC` incluye de serie un escenario de **2 salas** (*Sótano Húmedo* y *Galería Norte*) con **8 elementos** para probar todas las capacidades del motor:

1. **Sinónimos y diagnóstico físico:** escribe `abre el cofre` → el motor reconoce `cofre` como alias de `la caja` y avisa: **`la caja esta clavado; habra que forzarlo.`**

2. **Contenedores opacos:** escribe `coge la llave` → aunque existe, está dentro de la caja cerrada y opaca, así que responde: **`No veo ningun 'llave' por aqui.`**

3. **Huérfanos (*orphans*):** escribe solo `coger` → pregunta **`Sobre que quieres coger?`** → contestas `la barra` y la recoge.

4. **Listas múltiples y `TODO EXCEPTO`:** escribe `coge todo menos la cuerda` → recoge solo los objetos portables disponibles excluyendo la cuerda.

5. **Órdenes a PNJs (3 estilos):**

   * `floyd coge la barra`

   * `dile a floyd que fuerce la caja` → Floyd usa su barra, abre la caja y aparece `la llave de laton`.

   * `floyd, coge la llave` → si luego intentas `coge la llave`, responde **`Floyd no dejara que le quites la llave de laton.`** → escribe `floyd, dame la llave`.

6. **Enclíticos (`-la`, `-lo`):** tras examinar o coger `la cuerda`, escribe `dejala` → el motor recuerda el último objeto y suelta la cuerda.

7. **Encadenamiento:** escribe `floyd, ve al norte. coge la cuerda y luego ve al norte` → el punto `.` corta la orden a Floyd y las siguientes las ejecutas tú.

8. **Contenedor transparente cerrado con llave:** en la Galería Norte puedes `examina el rubi`, pero `coge el rubi` avisa **`Tendras que abrir la vitrina antes.`** → escribe `abre la vitrina con la llave` y ya podrás cogerlo.

9. **Guardar y cargar:** escribe `guardar galeria` para grabar `GALERIA.SAV` y `cargar galeria` en cualquier momento para restaurar la partida exactamente donde la dejaste.