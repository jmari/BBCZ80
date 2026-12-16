# Tutorial: Motor de Aventuras Conversacionales para MSX2 (BBC BASIC V5)

Una aventura conversacional (o aventura de texto) funciona como un libro interactivo en el que el ordenador hace de narrador y tú escribes qué quieres hacer (*«abre la caja»*, *«ve al norte»*). Con este motor en BBC BASIC para MSX2 no necesitas experiencia previa en el género: el sistema se encarga de entender el español, comprobar la física de los objetos y guardar partidas para que tú solo tengas que diseñar las habitaciones, los objetos y la historia.

---

## 1. Glosario básico: la jerga explicada sin rodeos

Antes de empezar, conviene tener claros los conceptos que aparecen en cualquier aventura y en este motor:

* **Sala o localidad (`G_SALA%`):** Cada lugar del mapa donde puede estar el jugador (un sótano, una galería, un faro). Se identifica con un número positivo (`1`, `2`, `3`...).
* **Inventario:** Los objetos que el jugador lleva encima. En este motor, el inventario es simplemente una «sala especial» con el número **`-1`**.
* **Parser (analizador):** El «oído» del juego. Lee la frase que escribe el jugador, quita tildes y mayúsculas, identifica el verbo, separa los objetos y comprueba si la orden tiene sentido.
* **Intención (verbo semántico):** En los juegos antiguos había que adivinar la palabra exacta del programador. Aquí el clasificador (`TRIGRAM.BBC`) agrupa decenas de sinónimos y erratas en **16 intenciones fijas** (por ejemplo, *romper*, *apalancar*, *reventar* y hasta la errata *deserajar* se traducen todas a la intención `4`: **forzar**).
* **Alias (sinónimos de objetos):** Otros nombres con los que el jugador podría llamar a un mismo objeto. Si creas *«la barra de hierro»* con alias `barra|palanca|hierro`, el jugador podrá referirse a ella con cualquiera de esas palabras.
* ***Affordances* (propiedades físicas):** Etiquetas que describen qué se puede hacer físicamente con un objeto (si se puede coger, si arde, si corta, si está cerrado con llave). Gracias a ellas, el motor deduce solo si una acción es posible y explica por qué falla sin que tengas que programar cada caso absurdo a mano.
* **Contenedor (opaco o transparente):** Un objeto que puede guardar otros objetos dentro (una caja, un armario, una vitrina). Si es **opaco** y está cerrado, lo de dentro es invisible; si es **transparente** y está cerrado, puedes mirarlo pero no cogerlo hasta abrirlo.
* **PNJ (Personaje No Jugador):** Cualquier personaje controlado por el ordenador (un robot, un mercader, un guardia). Puede llevar su propio inventario, moverse por el mapa, hablar y obedecer órdenes.
* **Enclítico:** El pronombre pegado al final de un verbo en español (*coge**la***, *abre**lo***, *corta**la***). El motor recuerda el último objeto que usaste para saber a qué te refieres con *-la* o *-lo*.
* **Huérfano (*orphan*):** Una orden incompleta, como escribir solo *«coger»* o *«ir»*. En lugar de dar error, el juego te pregunta (*«Sobre que quieres coger?»*) y recuerda tu verbo para que en el turno siguiente solo tengas que contestar *«la barra»*.
* **Metacomando:** Una orden dirigida al programa y no al personaje de la historia, como `GUARDAR`, `CARGAR` o `SALIR`.

---

## 2. Cómo encajan las cuatro piezas en tu MSX2

En BBC BASIC para MSX-DOS 2 cada librería instalada con `INSTALL` vive en su propio banco de 16 KB de memoria (Página 2), dejando casi toda la memoria principal libre para tu historia:

* **`TRIGRAM.BBC` (el traductor de verbos):** Toma el verbo escrito por el jugador y, usando una tabla entrenada de 8 KB (`WEIGHTS.BIN`), decide cuál de las 16 intenciones es y con cuánta seguridad.
* **`WORLD.BBC` (el almacén y las leyes físicas):** Guarda hasta **64 objetos (`0..63`)**, dónde está cada uno, qué propiedades tiene, comprueba si una acción es físicamente posible y gestiona el guardado/carga en disco.
* **`PARSER.BBC` (el director de orquesta):** Trocea frases complejas, entiende direcciones, listas múltiples (`todo menos...`), frases encadenadas, enclíticos, huérfanos y órdenes a PNJs; consulta a `TRIGRAM.BBC` y a `WORLD.BBC` y te entrega el resultado listo para ejecutar.
* **`DEMO.BBC` (tu aventura):** El programa principal que tú modificas. Aquí defines tus objetos, tus descripciones de salas, las conexiones del mapa y lo que ocurre cuando una acción tiene éxito.

### Preparación inicial en MSX-DOS 2 (una sola vez)

Los archivos `.TXT` son texto plano para que BBC BASIC los importe y los guarde ya convertidos a formato interno (`.BBC`). Desde BBC BASIC en tu MSX2, ejecuta en orden:

1. `NEW` → `*EXEC TRIGRAM.TXT` → `SAVE "TRIGRAM.BBC"`
2. `NEW` → `*EXEC WORLD.TXT` → `SAVE "WORLD.BBC"`
3. `NEW` → `*EXEC PARSER.TXT` → `SAVE "PARSER.BBC"`
4. `NEW` → `*EXEC DEMO.TXT` → `SAVE "DEMO.BBC"` → `RUN`

*(Si además generaste `WEIGHTS.BIN` con el script de Python y lo copiaste en la misma carpeta, `DEMO.BBC` lo cargará automáticamente al arrancar; si no existe, entrenará un vocabulario de demostración en unos segundos).*

---

## 3. Todas las opciones del motor para crear tu aventura

Crear una aventura consiste en configurar cuatro cosas dentro de tu programa principal (`DEMO.BBC`): **los objetos**, **el mapa**, **las respuestas a las acciones** y **el bucle de juego**.

### A. Cómo crear objetos, contenedores y personajes (`PROCwld_addobj`)

Cada elemento con el que el jugador pueda interactuar (una llave, una puerta, una vitrina o un personaje) se registra al principio del programa con una sola línea:

```basic
PROCwld_addobj(id%, nombre$, alias$, loc%, aff%, fuerza%)
```

* **`id%` (`0..63`):** Número único de identificación del objeto.
* **`nombre$`:** Cómo lo nombrará el juego en los mensajes (con artículo si es objeto, p. ej. `"la caja"`, o nombre propio si es personaje, p. ej. `"Floyd"`).
* **`alias$`:** Lista de sinónimos en minúsculas separados por barras `|` (p. ej. `"caja|cajon|cofre|arcon"`). El parser también compara las 5 primeras letras, así que `destornillador` coincidirá con `desto`.
* **`loc%` (dónde empieza):**
  * Número positivo (`1`, `2`, `3`...): en esa sala.
  * `-1`: en el inventario del jugador desde el principio.
  * `FNwld_in(cid%)`: **dentro del contenedor `cid%`** o **en manos del PNJ `cid%`** (admite hasta 4 niveles de anidación, como una moneda dentro de una bolsa dentro de una caja).
  * `0`: fuera del juego (oculto hasta que un evento lo mueva a una sala con `PROCwld_setloc`).
* **`aff%` (propiedades físicas):** Suma de los valores de la siguiente tabla.
* **`fuerza%` (`0..10`):** Para una herramienta de palanca es su **resistencia**; para un objeto clavado es su **dureza**. Al intentar forzar, el motor exige que `fuerza(herramienta) >= fuerza(objeto)`.

### B. Tabla completa de propiedades físicas (`aff%`)

Para dar varias propiedades a un objeto, **solo tienes que sumarlas** (por ejemplo, una llave portátil es `1 + 512`, y una vitrina cerrada con llave, contenedor y transparente es `2 + 4 + 1024 + 4096`):

| Valor | Nombre | Qué le permite o impide hacer al motor |
| :---: | :--- | :--- |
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
| :---: | :--- | :--- |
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

Las **12 direcciones** que entiende `PARSER.BBC` (tanto sueltas como tras un verbo de movimiento) son:

| `FNpar_dir` | Nombre (`FNpar_dirname$`) | Palabras que reconoce el jugador |
| :---: | :--- | :--- |
| **`0` / `1` / `2` / `3`** | `norte` / `sur` / `este` / `oeste` | `n`, `norte`, `s`, `sur`, `e`, `este`, `o`, `oeste`, `w` |
| **`4` / `5` / `6` / `7`** | `noreste` / `noroeste` / `sureste` / `suroeste` | `ne`, `no`, `nw`, `se`, `so`, `sw` y nombres completos |
| **`8` / `9`** | `arriba` / `abajo` | `arriba`, `arr`, `u`, `sube`, `subir` / `abajo`, `aba`, `d`, `baja`, `bajar` |
| **`10` / `11`** | `dentro` / `fuera` | `dentro`, `adentro`, `entra`, `entrar` / `fuera`, `afuera`, `sal`, `salir` |

### D. Los 5 códigos de respuesta del parser (`st% = FNpar_parse(cmd$, G_SALA%)`)

Tu bucle principal solo mira el número `st%` que devuelve el parser y actúa según esta tabla:

| `st%` | Significado | Qué debe hacer tu programa |
| :---: | :--- | :--- |
| **`0`** | No entendido o frase vacía | Imprimir `FNpar_msg$` y cancelar la cola pendiente (`PROCpar_clearq`). |
| **`1`** | **Acción válida** | Ejecutar tu rutina `PROC_ejecutar` usando `FNpar_intent`, `FNpar_o1`, `FNpar_o2`, `FNpar_dir` y `FNpar_npc`. |
| **`2`** | **Confirmación inteligente** | El clasificador dudó entre dos verbos. Imprimir `FNpar_msg$` (*«Quieres intentar ...? (S/N)»*). Si el jugador pulsa `S`, llamar a `st% = FNpar_confirm(G_SALA%)`. |
| **`3`** | **Fallo físico o de visibilidad** | Imprimir `FNpar_msg$` (la explicación exacta del porqué falló). Si era una orden simple (`FNpar_count <= 1`), abortar el resto de órdenes encadenadas con `PROCpar_clearq`. |
| **`4`** | **Huérfano (*orphan*)** | Falta objeto o dirección. Imprimir `FNpar_msg$` y esperar la respuesta del jugador en el turno siguiente. |

Después de procesar el primer objeto, tu bucle llama a **`FNpar_next(G_SALA%)`** hasta recibir `-1` (para recorrer listas múltiples como *«coge todo menos la cuerda»*) y después a **`FNpar_nextcmd(G_SALA%)`** hasta recibir `-1` (para pasar a la siguiente orden si el jugador encadenó varias en la misma línea).

### E. Guardar y cargar partida en disco (MSX-DOS 2)

`WORLD.BBC` guarda en un fichero binario `.SAV` (con verificación de integridad por *checksum*) la sala actual, un contador o campo de 16 bits propio de tu juego (`G_TURNS%` o tus *flags*), el último objeto para enclíticos y el estado completo (`loc%` y `aff%`) de todos los objetos:

* **Guardar:** `ok% = FNwld_save("PARTIDA.SAV", G_SALA%, G_TURNS%)` → el mensaje de éxito o error está en `FNwld_msg$`.
* **Cargar:** si `FNwld_load("PARTIDA.SAV")` devuelve `TRUE`, limpia el estado temporal del parser con `PROCpar_clear`, recupera `G_SALA% = FNwld_sala` y `G_TURNS% = FNwld_flags` y vuelve a describir la sala.

---

## 4. Ejemplo completo: partida guiada paso a paso en `DEMO.BBC`

`DEMO.BBC` incluye un escenario de **2 salas** (*Sótano Húmedo* al sur y *Galería Norte* al norte) con **8 elementos**: una caja clavada con una llave escondida dentro, una barra de hierro fuerte, una cuerda inflamable y cortable, una estatua pesada, una vitrina cerrada con cristal transparente que guarda un rubí, y **Floyd**, un robot aliado.

Si quieres probar también cortar y quemar, añade estas dos líneas en la sección de objetos de `DEMO.BBC` (y cambia `G_MAXO% = 9`):

```basic
292 PROCwld_addobj(8, "la navaja", "navaja|cuchillo|hoja", 1, 1+16+32, 2)
294 PROCwld_addobj(9, "el mechero", "mechero|encendedor|llama", 1, 1+256, 1)
```

Fíjate en la navaja (`fuerza = 2`): tiene tanto `PALANCA` (`16`) como `AFILADO` (`32`), pero es más frágil que la caja (`fuerza = 5`), mientras que la barra de hierro tiene `fuerza = 8`.

### 1. Sinónimos, contenedores opacos y diagnóstico físico
* **Escribes:** `abre el cofre`
* **Qué hace el motor:** Reconoce `cofre` como alias de `la caja` (`id 0`), ve que tiene el bit `CLAVADO` (`8`) y responde: **`la caja esta clavado; habra que forzarlo.`**
* **Escribes:** `coge la llave`
* **Qué hace el motor:** Aunque la llave existe (`id 2`), está dentro de `la caja` cerrada y opaca (`FNwld_in(0)` sin bit `2048` ni `4096`), así que no revela secretos: **`No veo ningun 'llave' por aqui.`**

### 2. Erratas ortográficas y resistencia de herramientas
* **Escribes:** `coge el cuchillo` → recoge `la navaja` (alias `cuchillo`).
* **Escribes:** `deseraja el cajon con la hoja`
* **Qué hace el motor:** `TRIGRAM.BBC` tolera la errata *«deseraja»* y la clasifica como `forzar` (`4`); `WORLD.BBC` compara la fuerza de la navaja (`2`) con la dureza de la caja (`5`) y diagnostica: **`la navaja es demasiado fragil para forzar la caja.`**

### 3. Huérfanos (*orphans*) y atajos rápidos
* **Escribes:** `forzar` (sin decir qué objeto)
* **Qué hace el motor:** Devuelve estado `4` y pregunta: **`Sobre que quieres forzar?`**
* **Escribes:** `la caja`
* **Qué hace el motor:** Completa la orden del turno anterior, intenta usar automáticamente la única herramienta `PALANCA` que llevas (la navaja) y vuelve a avisarte de que es demasiado frágil.
* **Escribes:** `i` (atajo de inventario) o `m` (atajo de mirar la sala) → funciona sin tener que escribir la palabra entera.

### 4. Listas múltiples y `TODO EXCEPTO`
* **Escribes:** `coge todo menos la cuerda`
* **Qué hace el motor:** Filtra automáticamente lo que es `PORTABLE` (`1`) y no es `PNJ` (`8192`), excluye `la cuerda`, ignora `la caja` y `la estatua` (no portables) y a `Floyd`, y recoge en un solo turno `la barra de hierro` y `el mechero`.
* **Escribes:** `deja la barra, la navaja y el mechero`
* **Qué hace el motor:** Convierte la coma en lista múltiple (`FNpar_count = 3`) y suelta los tres objetos en el suelo uno tras otro.

### 5. Órdenes a PNJs (los 3 estilos naturales del español)
* **Sin coma:** `floyd coge la barra` → Floyd guarda la barra en su propio inventario (`OLOC = -105`).
* **Subordinada con «que» y subjuntivo:** `dile a floyd que fuerce la caja` → Floyd usa automáticamente la barra de **su** inventario (`8 >= 5`), arranca la tapa, activa el bit `ABIERTO` (`2048`) y aparece `la llave de laton`.
* **Vocativo con coma + protección de inventario ajeno:**
  * `floyd, coge la llave` → Floyd la saca de la caja abierta.
  * `coge la llave` (intentándolo tú) → el motor detecta que la lleva un PNJ y responde: **`Floyd no dejara que le quites la llave de laton.`**
  * `floyd, dame la llave` → Floyd te la entrega a tu inventario (`-1`).

### 6. Enclíticos (`-la`, `-lo`) y herramientas automáticas
* **Escribes:** `coge la navaja` y después `examina la soga` → `WORLD.BBC` guarda `la cuerda` como último objeto (`W_LAST% = 6`).
* **Escribes:** `cortala`
* **Qué hace el motor:** Separa `-la`, rellena `la cuerda`, busca un objeto `AFILADO` (`32`) en tu inventario (`la navaja`) y ejecuta: **`Tu: corta la cuerda con la navaja.`**
* **Escribes:** `quema la piedra` → la estatua no tiene bit `INFLAMABLE` (`128`), así que responde: **`la estatua no parece que vaya a arder.`**

### 7. Encadenamiento de varias órdenes en una sola línea
* **Escribes:** `floyd, ve al norte. coge la cuerda, metela en la caja y luego sube al norte`
* **Qué hace el motor:**
  1. El punto `.` corta de forma «dura»: Floyd obedece `ve al norte` y pasa a la Galería Norte (`SALA 2`), pero las órdenes siguientes ya son para **ti**.
  2. `coge la cuerda` se ejecuta primero y deja `la cuerda` en tu mano y en `W_LAST%`.
  3. `, metela en la caja` detecta que `mete` es un nuevo verbo, corta ahí, resuelve `-la` (`la cuerda`) y la guarda dentro de la caja abierta (`FNwld_in(0)`).
  4. `y luego` corta otra vez y te mueve a la Galería Norte (`G_SALA% = 2`).
  *(Si en cualquier paso intermedio una orden fallara, `DEMO.BBC` ejecuta `PROCpar_clearq` para cancelar las órdenes restantes y no moverte a ciegas).*

### 8. Contenedor transparente cerrado con llave
Ya en la **Galería Norte**, tienes delante `la vitrina` (`ABRIBLE + CERRADO + CONTENEDOR + TRANSPARENTE`) con `el rubi` dentro:
* **Escribes:** `examina el rubi` → permitido porque la vitrina es transparente.
* **Escribes:** `coge el rubi` → bloqueado con diagnóstico causal: **`Tendras que abrir la vitrina antes.`**
* **Escribes:** `abre la vitrina con la llave` (o `mete la llave en la vitrina`) → comprueba que llevas `la llave de laton` (`512`), desbloquea la vitrina (`2048`) y ahora `coge el rubi` funciona.

### 9. Confirmación inteligente y guardado de partida
* Si escribes un verbo dudoso o muy mal escrito (puntuación baja o empate entre dos intenciones), el parser devuelve `st% = 2` y pregunta **`Quieres intentar ...? (S/N)`**.
* **Escribes:** `guardar galeria` → guarda `GALERIA.SAV` en el disco con tu sala, tu turno y el estado de todos los objetos.
* **Escribes:** `cargar galeria` en cualquier momento (incluso tras reiniciar el MSX2) → verifica el *checksum*, limpia colas pendientes con `PROCpar_clear` y restaura el mundo exactamente donde lo dejaste.

---

## 5. Cómo adaptar `DEMO.BBC` para tu primera historia propia

Para pasar de la demo a tu propio juego solo tienes que modificar **tres bloques** de `DEMO.BBC`:

1. **Tus objetos (líneas `200–290`):** Cambia los `PROCwld_addobj` por los elementos de tu historia (hasta 64) y actualiza `G_MAXO%` con el ID más alto.
2. **Tus salas y salidas (`PROC_describir` y `PROC_mover`, líneas `700–1050`):** Añade los `IF G_SALA% = ...` con el texto de cada habitación y las reglas `IF cur% = sala_origen AND dir% = direccion THEN dst% = sala_destino`.
3. **Tus puzles (`PROC_ejecutar`, líneas `1100–1680`):** Dentro de cada `WHEN` añade las consecuencias especiales de tu trama (por ejemplo, quemar un pergamino para revelar un código, o hablar con un PNJ para recibir pistas distintas según qué objetos lleves).