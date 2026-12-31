# Kit `bbc2z80` + Night Driver MSX2

Contenido listo para copiar en una carpeta y trabajar con Python 3 + `z88dk-z80asm` (nativo o en Docker).

## Estructura de archivos

- `bbc2z80.py` — Cross-compilador MVP de BBC BASIC (`.BAS`) a ensamblador `z88dk-z80asm` (`.asm`).
- `runtime.asm` — Runtime Z80 (`ORG 0100h`) con comprobacion de drivers `EXTBIO` (`GRX`, `SOUND`, `PPI`, `AGX`), hook `H.TIMI` para `SOUND.LIB`, `INKEY(-n)`, `ADVAL`, consola/VDU y aritmetica entera de 16 bits con signo.
- `Makefile` — Compila cualquier programa `.BAS` a `.COM` (`make PROG=DEMO`).
- `DEMO.BAS` — Programa de prueba (`INSTALL`, `DIM`, `FOR/NEXT`, `LOCAL`, `PROC`/`FN`, `DATA`/`READ`/`RESTORE`, `?`/`!`, `DIV`/`MOD`, `<<`/`>>`, `ABS`/`SGN`, `IF/ELSE`, `INKEY(-99)`, `SYS` a `AGX.LIB` y `PRINT`).
- `LIBTEST.BAS` — Libreria de ejemplo incluida estaticamente por `DEMO.BAS` (con eliminacion de codigo muerto).
- `DEMO.asm` — Salida ya generada por `bbc2z80.py DEMO.BAS -o DEMO.asm`.
- `night_driver/NDRIVER.BAS` — Ultima version de *Night Driver* (MSX2, 50/60 FPS, hibrido BBC BASIC + Z80 *inline*, 3 circuitos fijos + Random, carretera ancha y lectura Vaus/Joy corregida en `&82`).

## Uso rapido del compilador

```bash
# Generar DEMO.asm y ensamblar DEMO.COM con z88dk-z80asm
make PROG=DEMO

# O paso a paso
python3 bbc2z80.py DEMO.BAS -o DEMO.asm
z88dk-z80asm -b -m -oDEMO.COM DEMO.asm
```

Opciones de `bbc2z80.py`:
- `-o archivo.asm` — Ruta del archivo `.asm` de salida.
- `--fast-div` — Convierte `DIV` por potencias de 2 en desplazamientos `SRA`/`RR`.
- `--keep-all` — Conserva `PROC`/`FN` no invocados.

*(Nota: `runtime.asm` fija `TICK_CHANNELS_P1 EQU 4054h` para `SOUND.LIB`; si modificas la cabecera de `soundbios.asm`, actualiza esa constante.)*

## Exportar un programa `.BBC` a ASCII desde BBC BASIC (sin `DOS.LIB`)

```basic
VDU 15 : WIDTH 0
*SPOOL MIFILE.BAS
LIST
*SPOOL
WIDTH 80
```

Elimina la primera linea (`LIST`) y la ultima (`>*SPOOL`) antes de compilar con `bbc2z80.py` o cargar con `*EXEC`.
