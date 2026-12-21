# Motor de Aventuras Multilingue para MSX2 (BBC BASIC V5)

Arquitectura de 4 segmentos paginados (`INSTALL`) que permite cambiar el idioma completo del motor sustituyendo **una sola libreria** (`LANG_ES.BBC` <-> `LANG_EN.BBC`) y su tabla de pesos de 4 KB (`WG_ES.BIN` <-> `WG_EN.BIN`).

## Contenido del paquete (`i18n-adventure-msx2-v1_0.zip`)

| Archivo | Rol | Cambia por idioma |
| :--- | :--- | :---: |
| `TRIGRAM.TXT` | Clasificador de trigramas (v3.1, tabla de 4096 B) | No |
| `WORLD.TXT` | Mundo, hasta 48 objetos, fisicas y `SAVE`/`LOAD` (v3.0) | No |
| `PARSER.TXT` | Parser generico (listas, PNJs, pronombres, huerfanos, v5.0) | No |
| `LANG_ES.TXT` + `WG_ES.BIN` | Paquete Espanol (reemplaza a `PLIST.BBC`) + pesos 4 KB | **Si** |
| `LANG_EN.TXT` + `WG_EN.BIN` | Paquete Ingles (incluye *phrasal verbs*) + pesos 4 KB | **Si** |
| `DEMO_I18N.TXT` | Aventura unica que corre en ES o EN cambiando 1 linea | No |
| `TXT_ES.DAT` / `TXT_EN.DAT` | Textos de salas y objetos cargados desde disco segun idioma | **Si** |
| `train_trigrams.py` | Entrenador Python 3 para generar `WG_XX.BIN` (99%+ acierto) | — |

## Instalacion en MSX-DOS 2 (una sola vez por modulo)

En BBC BASIC (sobre una imagen `.dsk` limpia con `WG_ES.BIN`, `WG_EN.BIN`, `TXT_ES.DAT` y `TXT_EN.DAT`):

```basic
NEW : *EXEC TRIGRAM.TXT : SAVE "TRIGRAM.BBC"
NEW : *EXEC WORLD.TXT : SAVE "WORLD.BBC"
NEW : *EXEC LANG_ES.TXT : SAVE "LANG_ES.BBC"
NEW : *EXEC LANG_EN.TXT : SAVE "LANG_EN.BBC"
NEW : *EXEC PARSER.TXT : SAVE "PARSER.BBC"
NEW : *EXEC DEMO_I18N.TXT : SAVE "DEMO_I18N.BBC"
RUN
```

## Como cambiar de Espanol a Ingles

En `DEMO_I18N.BBC`, cambia **unicamente la linea 80** (`INSTALL "LANG_ES"` -> `INSTALL "LANG_EN"`).
*(Si ya ejecutaste el juego en espanol en la misma sesion de `BBCBASIC`, sal con `QUIT` y vuelve a entrar para liberar el segmento anterior de `LANG_ES` en el Memory Mapper).*

## Contrato estandar de `LANG_XX.BBC` (18 funciones publicas)

Cualquier idioma nuevo (`LANG_CA.BBC`, `LANG_FR.BBC`, `LANG_DE.BBC`...) solo tiene que implementar estas 18 funciones:

1. `FNlng_code$` — codigo de 2 letras (`"ES"`, `"EN"`, `"CA"`...).
2. `FNlng_weights$` — fichero de pesos 4 KB (`"WG_ES.BIN"`, `"WG_EN.BIN"`...).
3. `FNlng_iname$(i%)` — nombre de la intencion `0..15`.
4. `FNlng_dname$(d%)` — nombre de la direccion `0..11`.
5. `FNlng_dir(w$)` — busca palabra de direccion (`0..11`, o `-1`).
6. `FNlng_shortcut(w$)` — atajos de 1 palabra (`i`, `m`, `l`, `x` -> intencion o `-1`).
7. `FNlng_preproc$(s$)` — normaliza a minusculas, separa `,`/`.` y colapsa *phrasal verbs* (ej. `"pick up"` -> `"take"`).
8. `FNlng_enclitic$(w$)` / `FNlng_has_enc` — separa pronombres encliticos (`"cogela"` -> `"coge"`, o no-op en ingles).
9. `FNlng_is_art(w$)` — articulos/relleno (`el/la/un` vs `the/a/an`).
10. `FNlng_is_prep(w$)` — preposiciones separadoras O1/O2 (`con/en` vs `with/in/into`).
11. `FNlng_is_all(w$)` / `FNlng_is_exc(w$)` — listas (`todo/menos` vs `all/except`).
12. `FNlng_is_conj(w$)` — conjunciones (`y/luego` vs `and/then`).
13. `FNlng_is_pron(w$)` — pronombres independientes (`lo/la/eso` vs `it/them/him/her`).
14. `FNlng_npc_verb(w$)` / `FNlng_npc_sep(w$)` — ordenes indirectas a PNJ (`dile a X que...` vs `tell X to...`).
15. `FNlng_yes(r$)` — respuesta afirmativa en confirmaciones (`S` vs `Y`).
16. `FNlng_meta(w$)` — metacomandos (`1`=guardar, `2`=cargar, `3`=salir).
17. `FNlng_msg$(id%, a$, b$)` — catalogo de 33 mensajes del motor (`1..33`).
