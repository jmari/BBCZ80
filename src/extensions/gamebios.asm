; ==============================================================================
; game-v3.asm (GAME.LIB) - Motor de Juegos de Alto Rendimiento para BBC BASIC V3
; Plataforma:   MSX1 / MSX2 / MSX2+ (MSX-DOS 2 / Nextor)
; Ensamblador:  z88dk-z80asm (ORG 4000h, Pagina 1, cargado con ld.com)
; Interfaz:     EXTBIO (DEVICE_ID = 153) via instruccion SYS de BBC BASIC:
;                 SYS 153, func [, arg1..arg8] [TO var1..var8]
;
; --- Bloque 1 (v1.0): VSYNC + Shadow SAT/SCT con rotacion de sprites ---
;   E = 0  : FUNC_PRESENCE  -> Estandar EXTBIO (A=153, BC=0120h, nombre en KFUNC)
;   E = 1  : GAME_INIT      -> Inicializa motor, Shadow SAT/SCT y limpia sprites
;                              Args: [max_sprites (0=defecto)], [rot_mode (0..2)]
;                              Ret:  TO ver%, scrmod%, spr_count%
;   E = 2  : GAME_VSYNC     -> Espera N frames (JIFFY) + volcado opcional Shadow SAT
;                              Args: [frames (0/1=1)], [auto_flush (0=no, 1=si)]
;                              Ret:  TO delta_frames%, jiffy%
;   E = 3  : SPR_SET        -> Actualiza sprite logico en Shadow SAT (RAM)
;                              Args: id, x, y, pat [, col]
;   E = 4  : SPR_HIDE       -> Oculta sprite logico (id=0..31, o -1 = todos)
;   E = 5  : SPR_COL_SOLID  -> Asigna color uniforme a sprite logico (SAT/SCT)
;                              Args: id, col (0..15 + flags EC/CC/IC en bits 5..7)
;   E = 6  : SPR_COL_LOAD   -> Carga 16 bytes de color desde RAM a Shadow SCT[id]
;                              Args: id, ram_addr (en Pagina 0, 2 o 3)
;   E = 7  : SPR_FLUSH      -> Vuelca Shadow SAT (+SCT si rot_mode=2) con rotacion
;                              Args: [rot_step_override (0=usar actual)]
;   E = 8  : SPR_CONFIG     -> Configura max_sprites, rot_mode y rot_step
;                              Args: [max_sprites (0=igual)], [rot_mode (-1=igual)],
;                                    [rot_step (0=igual)]
;
; --- Bloque 2 (v1.1): Blitter de Tilemaps (HMMM / Name Table) + Colisiones ---
;   E = 9  : MAP_CONFIG     -> Configura tilemap (map_addr=0 -> buffer interno 8KB!)
;                              Args: map_addr, map_w, map_h, tile_sz (0=8x8,1=16x16),
;                                    [atlas_pg (0->1)], [dest_pg], [solid_thr (0->128)]
;   E = 10 : MAP_DRAW       -> Pinta ventana/fila/columna del tilemap en pantalla
;                              Args: cam_tx, cam_ty, dst_tx, dst_ty, [cols], [rows]
;   E = 11 : MAP_GET_TILE   -> Consulta tile en (tx, ty) del mapa
;                              Args: tx, ty -> Ret: TO tile_id%, is_solid%
;   E = 12 : MAP_SET_TILE   -> Modifica tile en RAM y opcionalmente lo dibuja
;                              Args: tx, ty, tile_id [, draw_flag, dst_tx, dst_ty]
;   E = 13 : COL_AABB       -> Colision caja vs caja (16 bits con signo)
;                              Args: x1, y1, w1, h1, x2, y2, w2, h2 -> Ret: TO hit%
;   E = 14 : COL_SPR_MAP    -> Colision de caja (px, py, w, h) contra mapa solido
;                              Args: px, py, w, h -> Ret: TO hit_mask%, tile_id%
;   E = 15 : COL_SPR_RANGE  -> Colision de caja contra rango de sprites Shadow SAT
;                              Args: x, y, w, h, id0, id1, sw, sh -> Ret: TO hit_id%
;
; --- Bloque 3 (v1.2): Buffer Interno 8KB + Carga Disco->VRAM/Mapa + ZX0 ---
;   E = 16 : MAP_FILL       -> Rellena todo el mapa (map_w * map_h) con tile_id
;                              Args: tile_id
;   E = 17 : MAP_SEEK       -> Posiciona el cursor de escritura rapida en (tx, ty)
;                              Args: tx, ty
;   E = 18 : MAP_WRITE      -> Escribe 1..7 tiles desde el cursor (ideal para DATA)
;                              Args: count (1..7), t0 [, t1..t6]
;   E = 19 : DISK_LOAD_MAP  -> Carga archivo .MAP (raw o .ZX0) en el buffer de mapa
;                              (Nombre en $&80 = "FILE.MAP" si name_addr = 0)
;                              Args: [name_addr (0=&80)], [zx0_flag (0=raw,1=ZX0)],
;                                    [skip_hdr (0=no)]
;                              Ret:  TO err% (0=OK), bytes_loaded%
;   E = 20 : DISK_LOAD_VRAM -> Streaming directo Disco -> VRAM (17 bits, sin RAM)
;                              (Nombre en $&80 = "IMG.SC5" si name_addr = 0)
;                              Args: [name_addr (0=&80)], vram_lo, vram_hi (0..1),
;                                    [skip_hdr (ej. 7 BSAVE)], [max_len (0=todo)]
;                              Ret:  TO err% (0=OK), bytes_written%
;   E = 21 : ZX0_DECOMP     -> Descompresor ZX0 (Einar Saukas) RAM -> RAM
;                              Args: src_addr, [dst_addr (0=INTERNAL_MAP_BUF)]
;                              Ret:  TO out_bytes%
;   E = 22 : VRAM_UPLOAD    -> Copia rapida RAM -> VRAM (17 bits) con OUTI
;                              Args: [src_addr (0=INTERNAL_MAP_BUF)], vram_lo,
;                                    vram_hi (0..1), length
; ==============================================================================

; --- Constantes del sistema MSX / BIOS / BDOS / VDP ---
BDOS_ENTRY          EQU 0005H       ; Entrada BDOS MSX-DOS 2
DMA_BUF             EQU 0080H       ; Buffer 128B en Pagina 0 (nombre / streaming)
DOS_OPEN            EQU 43H         ; MSX-DOS 2: Abrir handle (DE=path, A=mode)
DOS_CLOSE           EQU 45H         ; MSX-DOS 2: Cerrar handle (B=handle)
DOS_READ            EQU 48H         ; MSX-DOS 2: Leer handle (B=h, DE=buf, HL=len)
DOS_SEEK            EQU 4AH         ; MSX-DOS 2: Mover puntero (B=h, A=m, DE:HL=off)

KFUNC               EQU 0F87FH      ; Area de trabajo para nombre EXTBIO
JIFFY               EQU 0FC9EH      ; Contador de VBlank (50/60 Hz, 2 bytes)
SCRMOD              EQU 0FCAFH      ; Modo de pantalla actual (0..8)
RG11SAV             EQU 0FFEAH      ; Copia en RAM de VDP R#11 (bits 1..0 = A16:A15 SAT)
ATRBAS              EQU 0F928H      ; Direccion base SAT en VRAM (16 bits bajos)

VDP_DATA_PORT       EQU 98H         ; Puerto de datos VRAM
VDP_CTRL_PORT       EQU 99H         ; Puerto de control / estado VDP
VDP_INDR_PORT       EQU 9BH         ; Puerto de registros indirectos VDP (MSX2)
VDP_CMD_HMMM        EQU 0D0H        ; Comando VDP High-Speed Move VRAM->VRAM

MAX_SPR_LIMIT       EQU 32          ; Maximo fisico de planos de sprites MSX
INT_MAP_SIZE        EQU 8192        ; 8 KB de buffer interno para mapas / assets

    ORG     4000H

; ==============================================================================
; CABECERA ESTANDAR EXTBIO (PAGINA 1)
; ==============================================================================
START_OF_DEVICE_HANDLER:
    JR      EXEC_GAME_FUNCTION      ; +0..+1: Salto al despachador EXTBIO
DEVICE_ID:
    DEFB    153                     ; +2: ID de dispositivo (150=GRX, 151=SND, 152=PPI, 153=GAME)
DEVICE_NAME:
    DEFM    "BBC Game Engine", 0    ; +3..+12h (16 bytes)
DEVICE_VERSION:
    DEFW    0120H                   ; Version 1.2 (Bloques 1 + 2 + 3)

; ==============================================================================
; DESPACHADOR PRINCIPAL EXTBIO
; Entrada: D = 153, E = numero de funcion (0..22), HL = SCRAP (Pagina 0)
; ==============================================================================
EXEC_GAME_FUNCTION:
    PUSH    AF
    LD      A, E
    OR      A
    JR      Z, FUNC_PRESENCE
    CP      NUM_GAME_FUNCS
    JR      NC, @NO_FN
    POP     AF
    PUSH    HL                      ; Guardar puntero SCRAP en pila
    LD      L, E
    LD      H, 0
    ADD     HL, HL                  ; E * 2
    LD      DE, GAME_JUMP_TABLE
    ADD     HL, DE
    LD      E, (HL)
    INC     HL
    LD      D, (HL)
    POP     HL                      ; HL = SCRAP (Pagina 0)
    EX      DE, HL                  ; HL = direccion handler, DE = SCRAP
    JP      (HL)

@NO_FN:
    POP     AF
    RET

; Tabla de saltos de funciones de GAME.LIB (DE = puntero a SCRAP al entrar)
GAME_JUMP_TABLE:
    DEFW    0000H                   ; E = 0  (atendido antes por FUNC_PRESENCE)
    DEFW    FUNC_GAME_INIT          ; E = 1  : Inicializar motor y Shadow SAT/SCT
    DEFW    FUNC_GAME_VSYNC         ; E = 2  : Espera VSYNC (JIFFY) + auto-flush
    DEFW    FUNC_SPR_SET            ; E = 3  : Actualizar sprite en Shadow SAT
    DEFW    FUNC_SPR_HIDE           ; E = 4  : Ocultar 1 sprite o todos (-1)
    DEFW    FUNC_SPR_COL_SOLID      ; E = 5  : Fijar color uniforme en SAT/SCT
    DEFW    FUNC_SPR_COL_LOAD       ; E = 6  : Cargar 16 bytes de color a Shadow SCT
    DEFW    FUNC_SPR_FLUSH          ; E = 7  : Volcar Shadow SAT (+SCT) con rotacion
    DEFW    FUNC_SPR_CONFIG         ; E = 8  : Configurar count / rot_mode / rot_step
    DEFW    FUNC_MAP_CONFIG         ; E = 9  : Configurar tilemap (0=buffer interno)
    DEFW    FUNC_MAP_DRAW           ; E = 10 : Blit de tilemap (HMMM / Name Table)
    DEFW    FUNC_MAP_GET_TILE       ; E = 11 : Leer tile (tx, ty) y flag solido
    DEFW    FUNC_MAP_SET_TILE       ; E = 12 : Escribir tile en RAM (+ redibujar)
    DEFW    FUNC_COL_AABB           ; E = 13 : Colision AABB caja vs caja
    DEFW    FUNC_COL_SPR_MAP        ; E = 14 : Colision caja (px,py,w,h) vs mapa
    DEFW    FUNC_COL_SPR_RANGE      ; E = 15 : Colision caja vs rango Shadow SAT
    DEFW    FUNC_MAP_FILL           ; E = 16 : Rellenar todo el mapa con 1 tile
    DEFW    FUNC_MAP_SEEK           ; E = 17 : Situar cursor de escritura (tx, ty)
    DEFW    FUNC_MAP_WRITE          ; E = 18 : Escribir 1..7 tiles desde cursor
    DEFW    FUNC_DISK_LOAD_MAP      ; E = 19 : Cargar .MAP (raw o ZX0) a mapa
    DEFW    FUNC_DISK_LOAD_VRAM     ; E = 20 : Streaming directo Disco -> VRAM
    DEFW    FUNC_ZX0_DECOMP         ; E = 21 : Descompresor ZX0 RAM -> RAM
    DEFW    FUNC_VRAM_UPLOAD        ; E = 22 : Copia rapida RAM -> VRAM (OUTI)
NUM_GAME_FUNCS      EQU ($ - GAME_JUMP_TABLE) / 2

; ==============================================================================
; E = 0 : FUNC_PRESENCE (Estandar EXTBIO)
; ==============================================================================
FUNC_PRESENCE:
    POP     AF
    LD      HL, DEVICE_NAME
    LD      DE, KFUNC
@COPY_STR:
    LD      A, (HL)
    LDI
    OR      A
    JR      NZ, @COPY_STR
    LD      A, (DEVICE_ID)
    LD      BC, (DEVICE_VERSION)
    RET

; ==============================================================================
; E = 1 : FUNC_GAME_INIT
; ==============================================================================
FUNC_GAME_INIT:
    PUSH    DE
    EX      DE, HL

    CALL    SYNC_VDP_MODE_INFO

    LD      A, (HL)
    INC     HL
    INC     HL
    OR      A
    JR      NZ, @GI_CHK_MAX
    LD      A, (SCRMOD)
    CP      4
    LD      A, 31
    JR      NC, @GI_CNT_OK
    LD      A, 32
    JR      @GI_CNT_OK
@GI_CHK_MAX:
    CP      MAX_SPR_LIMIT + 1
    JR      C, @GI_CNT_OK
    LD      A, MAX_SPR_LIMIT
@GI_CNT_OK:
    LD      (SPR_COUNT), A

    LD      A, (HL)
    CP      3
    JR      C, @GI_ROT_OK
    LD      A, 1
@GI_ROT_OK:
    LD      (ROT_MODE), A

    LD      A, 3
    LD      (ROT_STEP), A
    XOR     A
    LD      (ROT_OFFSET), A

    LD      HL, (JIFFY)
    LD      (LAST_JIFFY), HL

    ; Por defecto apuntar MAP_ADDR al buffer interno de 8 KB
    LD      HL, INTERNAL_MAP_BUF
    LD      (MAP_ADDR), HL
    LD      (MAP_CUR_PTR), HL

    CALL    CLEAR_ALL_SHADOW_SPR
    LD      HL, SHADOW_SCT
    LD      DE, SHADOW_SCT + 1
    LD      BC, 511
    LD      (HL), 0FH
    LDIR

    CALL    DO_SPR_FLUSH_RAW

    POP     HL
    LD      DE, (DEVICE_VERSION)
    LD      (HL), E
    INC     HL
    LD      (HL), D
    INC     HL
    LD      A, (SCRMOD)
    LD      (HL), A
    INC     HL
    LD      (HL), 0
    INC     HL
    LD      A, (SPR_COUNT)
    LD      (HL), A
    INC     HL
    LD      (HL), 0
    RET

; ==============================================================================
; E = 2 : FUNC_GAME_VSYNC
; ==============================================================================
FUNC_GAME_VSYNC:
    PUSH    DE
    EX      DE, HL

    LD      A, (HL)
    INC     HL
    INC     HL
    OR      A
    JR      NZ, @VS_CNT_OK
    INC     A
@VS_CNT_OK:
    LD      B, A
    LD      C, (HL)

    EI
    LD      HL, JIFFY
@VS_LOOP:
    LD      A, (HL)
@VS_WAIT:
    HALT
    CP      (HL)
    JR      Z, @VS_WAIT
    DJNZ    @VS_LOOP

    LD      A, C
    OR      A
    CALL    NZ, DO_SPR_FLUSH_ROT

    LD      HL, (JIFFY)
    LD      DE, (LAST_JIFFY)
    LD      (LAST_JIFFY), HL
    PUSH    HL
    OR      A
    SBC     HL, DE

    POP     DE
    POP     IX
    LD      (IX+0), L
    LD      (IX+1), H
    LD      (IX+2), E
    LD      (IX+3), D
    RET

; ==============================================================================
; E = 3 : FUNC_SPR_SET (id, x, y, pat [, col])
; ==============================================================================
FUNC_SPR_SET:
    EX      DE, HL
    LD      A, (HL)
    CP      MAX_SPR_LIMIT
    RET     NC
    LD      C, A

    ADD     A, A
    ADD     A, A
    LD      E, A
    LD      D, 0
    LD      IX, SHADOW_SAT
    ADD     IX, DE

    INC     HL
    INC     HL
    LD      E, (HL)
    INC     HL
    LD      D, (HL)
    INC     HL
    LD      A, D
    OR      A
    JR      NZ, @SS_HIDE

    LD      A, (HL)
    INC     HL
    LD      D, (HL)
    INC     HL
    LD      B, A
    LD      A, D
    OR      A
    JR      NZ, @SS_HIDE

    LD      A, (SPR_Y_HIDDEN)
    LD      D, A
    LD      A, B
    CP      D
    JR      NC, @SS_HIDE

    DEC     A
    LD      (IX+0), A
    LD      (IX+1), E
    LD      A, (HL)
    LD      (IX+2), A
    INC     HL
    INC     HL
    LD      A, (HL)
    OR      A
    RET     Z

    LD      (IX+3), A
    LD      B, A
    LD      A, C
    JP      FILL_SHADOW_SCT_SOLID

@SS_HIDE:
    LD      A, (SPR_Y_HIDDEN)
    LD      (IX+0), A
    RET

; ==============================================================================
; E = 4 : FUNC_SPR_HIDE (id: 0..31 o -1 = todos)
; ==============================================================================
FUNC_SPR_HIDE:
    EX      DE, HL
    LD      E, (HL)
    INC     HL
    LD      D, (HL)
    LD      A, D
    AND     E
    CP      0FFH
    JP      Z, CLEAR_ALL_SHADOW_SPR

    LD      A, D
    OR      A
    RET     NZ
    LD      A, E
    CP      MAX_SPR_LIMIT
    RET     NC
    ADD     A, A
    ADD     A, A
    LD      E, A
    LD      D, 0
    LD      HL, SHADOW_SAT
    ADD     HL, DE
    LD      A, (SPR_Y_HIDDEN)
    LD      (HL), A
    RET

; ==============================================================================
; E = 5 : FUNC_SPR_COL_SOLID (id, col)
; ==============================================================================
FUNC_SPR_COL_SOLID:
    EX      DE, HL
    LD      A, (HL)
    CP      MAX_SPR_LIMIT
    RET     NC
    LD      C, A
    INC     HL
    INC     HL
    LD      B, (HL)

    ADD     A, A
    ADD     A, A
    ADD     A, 3
    LD      E, A
    LD      D, 0
    LD      HL, SHADOW_SAT
    ADD     HL, DE
    LD      (HL), B

    LD      A, C
    JP      FILL_SHADOW_SCT_SOLID

; ==============================================================================
; E = 6 : FUNC_SPR_COL_LOAD (id, ram_addr)
; ==============================================================================
FUNC_SPR_COL_LOAD:
    EX      DE, HL
    LD      A, (HL)
    CP      MAX_SPR_LIMIT
    RET     NC
    INC     HL
    INC     HL
    LD      E, (HL)
    INC     HL
    LD      D, (HL)
    PUSH    DE

    LD      L, A
    LD      H, 0
    ADD     HL, HL
    ADD     HL, HL
    ADD     HL, HL
    ADD     HL, HL
    LD      BC, SHADOW_SCT
    ADD     HL, BC
    EX      DE, HL
    POP     HL
    LD      BC, 16
    LDIR
    RET

; ==============================================================================
; E = 7 : FUNC_SPR_FLUSH ([rot_step_override])
; ==============================================================================
FUNC_SPR_FLUSH:
    LD      A, (DE)
    OR      A
    JP      Z, DO_SPR_FLUSH_ROT
    LD      (ROT_STEP), A
    JP      DO_SPR_FLUSH_ROT

; ==============================================================================
; E = 8 : FUNC_SPR_CONFIG ([max_sprites], [rot_mode], [rot_step])
; ==============================================================================
FUNC_SPR_CONFIG:
    EX      DE, HL
    LD      A, (HL)
    INC     HL
    INC     HL
    OR      A
    JR      Z, @SC_ROT_M
    CP      MAX_SPR_LIMIT + 1
    JR      C, @SC_CNT_OK
    LD      A, MAX_SPR_LIMIT
@SC_CNT_OK:
    LD      (SPR_COUNT), A
    XOR     A
    LD      (ROT_OFFSET), A

@SC_ROT_M:
    LD      E, (HL)
    INC     HL
    LD      D, (HL)
    INC     HL
    BIT     7, D
    JR      NZ, @SC_STEP
    LD      A, E
    CP      3
    JR      NC, @SC_STEP
    LD      (ROT_MODE), A

@SC_STEP:
    LD      A, (HL)
    OR      A
    RET     Z
    LD      (ROT_STEP), A
    RET

; ==============================================================================
; BLOQUE 2: BLITTER DE TILEMAPS (E = 9..12)
; ==============================================================================

; ==============================================================================
; E = 9 : FUNC_MAP_CONFIG
; Entrada (DE = SCRAP):
;   +0..+1 : map_addr  (0 = usar INTERNAL_MAP_BUF de 8 KB en GAME.LIB!)
;   +2..+3 : map_w     (ancho del mapa en tiles)
;   +4..+5 : map_h     (alto del mapa en tiles)
;   +6..+7 : tile_sz   (0 = 8x8, 1 = 16x16)
;   +8..+9 : atlas_pg  (pagina VRAM del tileset en S5..8; 0 -> defecto 1)
;  +10..+11: dest_pg   (pagina VRAM destino en S5..8; 0..3, defecto 0)
;  +12..+13: solid_thr (tile_id >= solid_thr es solido; 0 -> defecto 128)
; ==============================================================================
FUNC_MAP_CONFIG:
    EX      DE, HL
    LD      E, (HL)
    INC     HL
    LD      D, (HL)
    INC     HL
    LD      A, D
    OR      E
    JR      NZ, @MC_ADDR_OK
    LD      DE, INTERNAL_MAP_BUF    ; map_addr == 0 -> buffer interno 8 KB
@MC_ADDR_OK:
    LD      (MAP_ADDR), DE
    LD      (MAP_CUR_PTR), DE       ; Cursor de escritura rapida al inicio

    LD      E, (HL)
    INC     HL
    LD      D, (HL)
    INC     HL
    LD      (MAP_W), DE

    LD      E, (HL)
    INC     HL
    LD      D, (HL)
    INC     HL
    LD      (MAP_H), DE

    LD      A, (HL)
    INC     HL
    INC     HL
    AND     01H
    LD      (MAP_TILE_SZ), A

    LD      A, (HL)
    INC     HL
    INC     HL
    OR      A
    JR      NZ, @MC_APG_OK
    INC     A
@MC_APG_OK:
    AND     03H
    LD      (MAP_ATLAS_PG), A

    LD      A, (HL)
    INC     HL
    INC     HL
    AND     03H
    LD      (MAP_DEST_PG), A

    LD      A, (HL)
    OR      A
    JR      NZ, @MC_THR_OK
    LD      A, 128
@MC_THR_OK:
    LD      (MAP_SOLID_THR), A
    RET

; ==============================================================================
; E = 10 : FUNC_MAP_DRAW
; ==============================================================================
FUNC_MAP_DRAW:
    LD      A, (SCRMOD)
    CP      2
    RET     C
    LD      HL, (MAP_W)
    LD      A, H
    OR      L
    RET     Z

    EX      DE, HL
    LD      E, (HL)
    INC     HL
    LD      D, (HL)
    INC     HL
    LD      (MD_CAM_X), DE

    LD      E, (HL)
    INC     HL
    LD      D, (HL)
    INC     HL
    LD      (MD_CAM_Y), DE

    LD      A, (HL)
    INC     HL
    INC     HL
    LD      (MD_DST_X), A

    LD      A, (HL)
    INC     HL
    INC     HL
    LD      (MD_DST_Y), A

    LD      B, (HL)
    INC     HL
    INC     HL
    LD      C, (HL)

    LD      A, B
    OR      A
    JR      NZ, @MD_COLS_OK
    CALL    IS_WIDE_MODE
    LD      A, 32
    JR      NZ, @MD_C_BASE
    LD      A, 64
@MD_C_BASE:
    LD      HL, SCRMOD
    LD      D, (HL)
    LD      E, A
    LD      A, D
    CP      5
    LD      A, E
    JR      C, @MD_COLS_OK
    LD      HL, MAP_TILE_SZ
    BIT     0, (HL)
    JR      Z, @MD_COLS_OK
    SRL     A
@MD_COLS_OK:
    LD      (MD_COLS), A

    LD      A, C
    OR      A
    JR      NZ, @MD_ROWS_OK
    LD      A, (SCRMOD)
    CP      5
    LD      A, 24
    JR      C, @MD_ROWS_OK
    LD      A, (MAP_TILE_SZ)
    OR      A
    LD      A, 26
    JR      Z, @MD_ROWS_OK
    LD      A, 13
@MD_ROWS_OK:
    LD      (MD_ROWS), A

    LD      DE, (MD_CAM_Y)
    LD      BC, (MAP_W)
    CALL    MUL_U16_LO16
    LD      DE, (MD_CAM_X)
    ADD     HL, DE
    LD      DE, (MAP_ADDR)
    ADD     HL, DE
    LD      (MD_ROW_PTR), HL

    LD      A, (SCRMOD)
    CP      5
    JP      NC, MD_DRAW_BITMAP

    ; MODO TILE NATIVO (SCREEN 2 / SCREEN 4)
    LD      A, (MD_ROWS)
    LD      B, A
    LD      A, (MD_DST_Y)
    LD      (MD_CUR_Y), A

@MDT_ROW_LP:
    PUSH    BC
    LD      A, (MD_CUR_Y)
    CP      24
    JR      NC, @MDT_NEXT_ROW

    LD      L, A
    LD      H, 0
    ADD     HL, HL
    ADD     HL, HL
    ADD     HL, HL
    ADD     HL, HL
    ADD     HL, HL
    LD      A, (MD_DST_X)
    AND     1FH
    LD      E, A
    LD      D, 0
    ADD     HL, DE
    LD      DE, 1800H
    ADD     HL, DE

    LD      A, 32
    SUB     E
    LD      D, A
    LD      A, (MD_COLS)
    CP      D
    JR      C, @MDT_CNT_OK
    LD      A, D
@MDT_CNT_OK:
    OR      A
    JR      Z, @MDT_NEXT_ROW
    LD      B, A

    DI
    CALL    VDP_SET_VRAM_WR
    LD      HL, (MD_ROW_PTR)
    LD      C, VDP_DATA_PORT
@MDT_OUT_LP:
    OUTI
    NOP
    JR      NZ, @MDT_OUT_LP
    EI

@MDT_NEXT_ROW:
    LD      HL, (MD_ROW_PTR)
    LD      DE, (MAP_W)
    ADD     HL, DE
    LD      (MD_ROW_PTR), HL
    LD      HL, MD_CUR_Y
    INC     (HL)
    POP     BC
    DJNZ    @MDT_ROW_LP
    RET

    ; MODO BITMAP MSX2 (SCREEN 5..8)
MD_DRAW_BITMAP:
    LD      HL, 8
    LD      A, (MAP_TILE_SZ)
    OR      A
    JR      Z, @MDB_DIM_OK
    ADD     HL, HL
@MDB_DIM_OK:
    LD      (BLIT_NX), HL
    LD      (BLIT_NY), HL

    LD      A, (MD_DST_Y)
    LD      (MD_CUR_Y), A
    LD      A, (MD_ROWS)
    LD      (MD_REM_R), A

@MDB_ROW_LP:
    LD      HL, (MD_ROW_PTR)
    LD      (MD_TILE_PTR), HL
    LD      A, (MD_DST_X)
    LD      (MD_CUR_X), A
    LD      A, (MD_COLS)
    LD      (MD_REM_C), A

@MDB_COL_LP:
    LD      HL, (MD_TILE_PTR)
    LD      A, (HL)
    INC     HL
    LD      (MD_TILE_PTR), HL

    LD      B, A
    LD      A, (MD_CUR_X)
    LD      D, A
    LD      A, (MD_CUR_Y)
    LD      E, A
    LD      A, B
    CALL    BLIT_SINGLE_TILE_HMMM

    LD      HL, MD_CUR_X
    INC     (HL)
    LD      HL, MD_REM_C
    DEC     (HL)
    JR      NZ, @MDB_COL_LP

    LD      HL, (MD_ROW_PTR)
    LD      DE, (MAP_W)
    ADD     HL, DE
    LD      (MD_ROW_PTR), HL
    LD      HL, MD_CUR_Y
    INC     (HL)
    LD      HL, MD_REM_R
    DEC     (HL)
    JR      NZ, @MDB_ROW_LP
    RET

; ==============================================================================
; E = 11 : FUNC_MAP_GET_TILE
; ==============================================================================
FUNC_MAP_GET_TILE:
    PUSH    DE
    EX      DE, HL
    LD      E, (HL)
    INC     HL
    LD      D, (HL)
    INC     HL
    LD      C, (HL)
    INC     HL
    LD      B, (HL)
    LD      H, B
    LD      L, C
    CALL    MAP_SAMPLE_TILE
    LD      B, A
    LD      A, 0
    RLA
    POP     HL
    LD      (HL), B
    INC     HL
    LD      (HL), 0
    INC     HL
    LD      (HL), A
    INC     HL
    LD      (HL), 0
    RET

; ==============================================================================
; E = 12 : FUNC_MAP_SET_TILE
; ==============================================================================
FUNC_MAP_SET_TILE:
    PUSH    DE
    EX      DE, HL
    LD      E, (HL)
    INC     HL
    LD      D, (HL)
    INC     HL
    LD      C, (HL)
    INC     HL
    LD      B, (HL)
    INC     HL
    LD      A, (HL)
    PUSH    AF
    LD      H, B
    LD      L, C
    CALL    MAP_CALC_CELL_PTR
    JR      C, @MST_OOB
    POP     AF
    LD      (HL), A
    POP     IX
    LD      B, A
    LD      A, (IX+6)
    OR      (IX+7)
    RET     Z

    LD      A, (SCRMOD)
    CP      2
    RET     C
    CP      5
    JR      NC, @MST_DRAW_BM

    LD      A, (IX+10)
    CP      24
    RET     NC
    LD      L, A
    LD      H, 0
    ADD     HL, HL
    ADD     HL, HL
    ADD     HL, HL
    ADD     HL, HL
    ADD     HL, HL
    LD      A, (IX+8)
    AND     1FH
    LD      E, A
    LD      D, 0
    ADD     HL, DE
    LD      DE, 1800H
    ADD     HL, DE
    DI
    CALL    VDP_SET_VRAM_WR
    LD      A, B
    OUT     (VDP_DATA_PORT), A
    EI
    RET

@MST_DRAW_BM:
    LD      HL, 8
    LD      A, (MAP_TILE_SZ)
    OR      A
    JR      Z, @MST_DIM
    ADD     HL, HL
@MST_DIM:
    LD      (BLIT_NX), HL
    LD      (BLIT_NY), HL
    LD      D, (IX+8)
    LD      E, (IX+10)
    LD      A, B
    JP      BLIT_SINGLE_TILE_HMMM

@MST_OOB:
    POP     AF
    POP     DE
    RET

; ==============================================================================
; BLOQUE 2: COLISIONES (E = 13..15)
; ==============================================================================

FUNC_COL_AABB:
    PUSH    DE
    LD      IX, 0
    ADD     IX, DE
    CALL    AABB_TEST_IX
    LD      A, 0
    RLA
    POP     HL
    LD      (HL), A
    INC     HL
    LD      (HL), 0
    RET

FUNC_COL_SPR_MAP:
    PUSH    DE
    EX      DE, HL

    LD      E, (HL)
    INC     HL
    LD      D, (HL)
    INC     HL
    LD      (CM_X0), DE

    LD      C, (HL)
    INC     HL
    LD      B, (HL)
    INC     HL
    LD      (CM_Y0), BC

    LD      E, (HL)
    INC     HL
    LD      D, (HL)
    INC     HL
    LD      A, D
    OR      E
    JP      Z, @CSM_ZERO
    LD      HL, (CM_X0)
    ADD     HL, DE
    DEC     HL
    LD      (CM_X1), HL

    POP     IX
    PUSH    IX
    LD      E, (IX+6)
    LD      D, (IX+7)
    LD      A, D
    OR      E
    JR      Z, @CSM_ZERO
    LD      HL, (CM_Y0)
    ADD     HL, DE
    DEC     HL
    LD      (CM_Y1), HL

    LD      HL, (CM_X0)
    CALL    PX_TO_TILE_HL
    LD      (CM_TX0), HL
    LD      HL, (CM_X1)
    CALL    PX_TO_TILE_HL
    LD      (CM_TX1), HL
    LD      HL, (CM_Y0)
    CALL    PX_TO_TILE_HL
    LD      (CM_TY0), HL
    LD      HL, (CM_Y1)
    CALL    PX_TO_TILE_HL
    LD      (CM_TY1), HL

    XOR     A
    LD      (CM_MASK), A
    LD      (CM_TILE), A

    LD      DE, (CM_TX0)
    LD      HL, (CM_TY0)
    LD      B, 01H
    CALL    @CSM_TEST_CORNER

    LD      DE, (CM_TX1)
    LD      HL, (CM_TY0)
    LD      B, 02H
    CALL    @CSM_TEST_CORNER

    LD      DE, (CM_TX0)
    LD      HL, (CM_TY1)
    LD      B, 04H
    CALL    @CSM_TEST_CORNER

    LD      DE, (CM_TX1)
    LD      HL, (CM_TY1)
    LD      B, 08H
    CALL    @CSM_TEST_CORNER

    POP     HL
    LD      A, (CM_MASK)
    LD      (HL), A
    INC     HL
    LD      (HL), 0
    INC     HL
    LD      A, (CM_TILE)
    LD      (HL), A
    INC     HL
    LD      (HL), 0
    RET

@CSM_ZERO:
    POP     HL
    XOR     A
    LD      (HL), A
    INC     HL
    LD      (HL), A
    INC     HL
    LD      (HL), A
    INC     HL
    LD      (HL), A
    RET

@CSM_TEST_CORNER:
    PUSH    BC
    CALL    MAP_SAMPLE_TILE
    POP     BC
    RET     NC
    LD      C, A
    LD      A, (CM_MASK)
    OR      B
    LD      (CM_MASK), A
    LD      A, (CM_TILE)
    OR      A
    RET     NZ
    LD      A, C
    LD      (CM_TILE), A
    RET

FUNC_COL_SPR_RANGE:
    PUSH    DE
    EX      DE, HL
    LD      DE, AABB_BOX
    LD      BC, 8
    LDIR

    LD      A, (HL)
    INC     HL
    INC     HL
    LD      B, (HL)
    INC     HL
    INC     HL
    LD      E, (HL)
    INC     HL
    LD      D, (HL)
    INC     HL
    LD      (AABB_BOX + 12), DE
    LD      E, (HL)
    INC     HL
    LD      D, (HL)
    LD      (AABB_BOX + 14), DE

    CP      MAX_SPR_LIMIT
    JR      NC, @CSR_NONE
    LD      C, A
    LD      A, B
    CP      MAX_SPR_LIMIT
    JR      C, @CSR_END_OK
    LD      A, MAX_SPR_LIMIT - 1
@CSR_END_OK:
    LD      B, A
    LD      A, B
    CP      C
    JR      C, @CSR_NONE

    LD      A, C
    ADD     A, A
    ADD     A, A
    LD      E, A
    LD      D, 0
    LD      HL, SHADOW_SAT
    ADD     HL, DE

@CSR_LOOP:
    LD      A, (HL)
    LD      E, A
    LD      A, (SPR_Y_HIDDEN)
    CP      E
    JR      Z, @CSR_NEXT

    INC     E
    LD      D, 0
    LD      (AABB_BOX + 10), DE

    INC     HL
    LD      E, (HL)
    DEC     HL
    LD      D, 0
    LD      (AABB_BOX + 8), DE

    PUSH    BC
    PUSH    HL
    LD      IX, AABB_BOX
    CALL    AABB_TEST_IX
    POP     HL
    POP     BC
    JR      C, @CSR_HIT

@CSR_NEXT:
    LD      A, C
    CP      B
    JR      Z, @CSR_NONE
    INC     C
    INC     HL
    INC     HL
    INC     HL
    INC     HL
    JR      @CSR_LOOP

@CSR_HIT:
    POP     HL
    LD      (HL), C
    INC     HL
    LD      (HL), 0
    RET

@CSR_NONE:
    POP     HL
    LD      (HL), 0FFH
    INC     HL
    LD      (HL), 0FFH
    RET

; ==============================================================================
; BLOQUE 3: BUFFER INTERNO 8 KB + CARGA DISCO->VRAM/MAPA + ZX0 (E = 16..22)
; ==============================================================================

; ==============================================================================
; E = 16 : FUNC_MAP_FILL
; Rellena todo el mapa configurado (MAP_W * MAP_H bytes) con tile_id.
; Entrada (DE = SCRAP): +0..+1 : tile_id (0..255)
; ==============================================================================
FUNC_MAP_FILL:
    LD      A, (DE)                 ; A = tile_id
    PUSH    AF
    LD      DE, (MAP_H)
    LD      BC, (MAP_W)
    CALL    MUL_U16_LO16            ; HL = total de bytes (MAP_W * MAP_H)
    LD      A, H
    OR      L
    JR      Z, @MF_DONE
    LD      B, H
    LD      C, L                    ; BC = longitud
    LD      HL, (MAP_ADDR)
    LD      (MAP_CUR_PTR), HL       ; Reiniciar cursor al inicio del mapa
    POP     AF
    LD      (HL), A
    DEC     BC
    LD      A, B
    OR      C
    RET     Z
    LD      D, H
    LD      E, L
    INC     DE
    LDIR
    RET
@MF_DONE:
    POP     AF
    RET

; ==============================================================================
; E = 17 : FUNC_MAP_SEEK
; Posiciona el cursor de escritura rapida (MAP_CUR_PTR) en la celda (tx, ty).
; Entrada (DE = SCRAP): +0..+1 = tx, +2..+3 = ty
; ==============================================================================
FUNC_MAP_SEEK:
    EX      DE, HL
    LD      E, (HL)
    INC     HL
    LD      D, (HL)                 ; DE = tx
    INC     HL
    LD      C, (HL)
    INC     HL
    LD      B, (HL)                 ; BC = ty
    LD      H, B
    LD      L, C
    CALL    MAP_CALC_CELL_PTR       ; HL = puntero a (tx, ty)
    RET     C                       ; Fuera de limites -> no modificar
    LD      (MAP_CUR_PTR), HL
    RET

; ==============================================================================
; E = 18 : FUNC_MAP_WRITE
; Escribe entre 1 y 7 tiles secuenciales en MAP_CUR_PTR y avanza el cursor.
; Ideal para cargar mapas desde sentencias DATA en BBC BASIC sin tocar HIMEM.
; Entrada (DE = SCRAP): +0 = count (1..7), +2 = t0, +4 = t1, ..., +14 = t6
; ==============================================================================
FUNC_MAP_WRITE:
    EX      DE, HL                  ; HL = SCRAP
    LD      A, (HL)                 ; A = count
    OR      A
    RET     Z
    CP      8
    JR      C, @MW_CNT_OK
    LD      A, 7                    ; Maximo 7 tiles por llamada SYS
@MW_CNT_OK:
    LD      B, A
    INC     HL
    INC     HL                      ; HL apunta a t0
    LD      DE, (MAP_CUR_PTR)
@MW_LP:
    LD      A, (HL)
    LD      (DE), A
    INC     DE
    INC     HL
    INC     HL                      ; Siguiente word de SCRAP
    DJNZ    @MW_LP
    LD      (MAP_CUR_PTR), DE
    RET

; ==============================================================================
; E = 19 : FUNC_DISK_LOAD_MAP
; Carga un archivo binario (.MAP raw o .ZX0 comprimido) desde disco al buffer
; de mapa (MAP_ADDR, por defecto INTERNAL_MAP_BUF de 8 KB).
;   - Antes de llamar: $&80 = "NIVEL1.MAP" (o pasar name_addr en P0/P2/P3).
;   - Si zx0_flag != 0: carga los datos comprimidos al final del buffer de 8 KB
;     y los descomprime in-place al inicio de MAP_ADDR (max 8 KB descomprimido).
; Entrada (DE = SCRAP):
;   +0..+1 : name_addr (0 = usar DMA_BUF en 0080h)
;   +2..+3 : zx0_flag  (0 = raw directo, != 0 = descomprimir ZX0)
;   +4..+5 : skip_hdr  (bytes de cabecera a saltar, ej. 0 o 7)
; Salida (en SCRAP):
;   +0..+1 : err (0 = OK, != 0 = codigo de error MSX-DOS 2)
;   +2..+3 : bytes finales cargados / descomprimidos
; ==============================================================================
FUNC_DISK_LOAD_MAP:
    PUSH    DE                      ; Guardar puntero SCRAP
    EX      DE, HL
    LD      E, (HL)
    INC     HL
    LD      D, (HL)                 ; DE = name_addr
    INC     HL
    LD      A, (HL)                 ; zx0_flag
    LD      (DK_ZX0_FLG), A
    INC     HL
    INC     HL
    LD      C, (HL)
    INC     HL
    LD      B, (HL)                 ; BC = skip_hdr
    LD      (DK_SKIP), BC

    ; 1. Abrir archivo (convirtiendo CR -> 0 en DMA_BUF)
    CALL    DISK_OPEN_PATH          ; Carry=1 si error (A=err); Carry=0 -> B=handle
    JR      C, @DLM_ERR

    ; 2. Saltar cabecera si skip_hdr > 0
    LD      HL, (DK_SKIP)
    LD      A, H
    OR      L
    JR      Z, @DLM_NO_SKIP
    CALL    DISK_SKIP_BYTES
    JR      C, @DLM_ERR_CL
@DLM_NO_SKIP:
    ; 3. Determinar direccion destino segun zx0_flag
    LD      A, (DK_ZX0_FLG)
    OR      A
    JR      NZ, @DLM_ZX0_MODE

    ; --- MODO RAW: leer directamente en MAP_ADDR (max 8192 bytes) ---
    LD      HL, (MAP_ADDR)
    LD      DE, INT_MAP_SIZE
    CALL    DISK_READ_TO_RAM        ; BC = bytes leidos
    PUSH    BC
    CALL    DISK_CLOSE_HANDLE
    POP     BC
    JR      @DLM_OK

    ; --- MODO ZX0: obtener tamano restante, cargar al final de 8 KB y descomprimir ---
@DLM_ZX0_MODE:
    CALL    DISK_GET_REM_SIZE       ; HL = bytes restantes del archivo
    ; Comprobar que cabe en INTERNAL_MAP_BUF (<= 8192 bytes)
    LD      DE, INT_MAP_SIZE + 1
    OR      A
    SBC     HL, DE
    ADD     HL, DE
    JR      NC, @DLM_TOO_BIG
    ; Destino temporal = MAP_ADDR + 8192 - file_size
    EX      DE, HL                  ; DE = file_size
    LD      HL, (MAP_ADDR)
    LD      BC, INT_MAP_SIZE
    ADD     HL, BC
    OR      A
    SBC     HL, DE                  ; HL = src_zx0 al final del buffer
    LD      (DK_ZX0_SRC), HL
    CALL    DISK_READ_TO_RAM        ; Leer archivo comprimido en (HL)
    CALL    DISK_CLOSE_HANDLE

    ; Descomprimir ZX0: HL = DK_ZX0_SRC -> DE = MAP_ADDR
    LD      HL, (DK_ZX0_SRC)
    LD      DE, (MAP_ADDR)
    PUSH    DE
    CALL    DZX0_STANDARD           ; Al salir, DE = fin de datos descomprimidos
    POP     HL                      ; HL = inicio (MAP_ADDR)
    EX      DE, HL
    OR      A
    SBC     HL, DE                  ; HL = bytes descomprimidos
    LD      B, H
    LD      C, L
    JR      @DLM_OK

@DLM_TOO_BIG:
    LD      A, 0FFH                 ; Error: archivo > 8 KB
@DLM_ERR_CL:
    PUSH    AF
    CALL    DISK_CLOSE_HANDLE
    POP     AF
@DLM_ERR:
    POP     HL                      ; HL = SCRAP
    LD      (HL), A
    INC     HL
    LD      (HL), 0
    INC     HL
    LD      (HL), 0
    INC     HL
    LD      (HL), 0
    RET

@DLM_OK:
    POP     HL                      ; HL = SCRAP
    LD      (HL), 0
    INC     HL
    LD      (HL), 0
    INC     HL
    LD      (HL), C
    INC     HL
    LD      (HL), B
    RET

; ==============================================================================
; E = 20 : FUNC_DISK_LOAD_VRAM
; Streaming directo Disco -> VRAM en bloques de 128 bytes via DMA_BUF (0080h).
; Soporta toda la VRAM de 128 KB (vram_hi = 0..1, vram_lo = 0000h..FFFFh).
; Ideal para cargar pantallas .SC5/.SC7/.SC8 (skip_hdr = 7) o tilesets a Page 1.
; Entrada (DE = SCRAP):
;   +0..+1 : name_addr (0 = usar DMA_BUF en 0080h)
;   +2..+3 : vram_lo   (16 bits bajos de direccion VRAM)
;   +4..+5 : vram_hi   (bit 16 de direccion VRAM: 0 = 0..64KB, 1 = 64..128KB)
;   +6..+7 : skip_hdr  (bytes a saltar al inicio; ej. 7 para archivos BSAVE)
;   +8..+9 : max_len   (bytes maximos a leer; 0 = hasta EOF)
; Salida (en SCRAP):
;   +0..+1 : err (0 = OK, != 0 = error MSX-DOS 2)
;   +2..+3 : total de bytes escritos en VRAM (mod 65536)
; ==============================================================================
FUNC_DISK_LOAD_VRAM:
    PUSH    DE                      ; Guardar SCRAP
    EX      DE, HL
    LD      E, (HL)
    INC     HL
    LD      D, (HL)                 ; DE = name_addr
    INC     HL
    LD      C, (HL)
    INC     HL
    LD      B, (HL)                 ; BC = vram_lo
    LD      (DK_VRAM_LO), BC
    INC     HL
    LD      A, (HL)                 ; vram_hi (0 o 1)
    AND     01H
    LD      (DK_VRAM_HI), A
    INC     HL
    INC     HL
    LD      C, (HL)
    INC     HL
    LD      B, (HL)                 ; BC = skip_hdr
    LD      (DK_SKIP), BC
    INC     HL
    LD      C, (HL)
    INC     HL
    LD      B, (HL)                 ; BC = max_len (0 = todo)
    LD      (DK_MAX_LEN), BC

    CALL    DISK_OPEN_PATH
    JP      C, @DLV_ERR

    LD      HL, (DK_SKIP)
    LD      A, H
    OR      L
    JR      Z, @DLV_SETUP_VDP
    CALL    DISK_SKIP_BYTES
    JP      C, @DLV_ERR_CL

@DLV_SETUP_VDP:
    ; Configurar puntero inicial de escritura VRAM (17 bits)
    CALL    WAIT_VDP_READY
    LD      HL, (DK_VRAM_LO)
    LD      A, (DK_VRAM_HI)
    DI
    CALL    VDP_SET_VRAM_WR_17
    EI

    LD      HL, 0
    LD      (DK_TOTAL), HL

@DLV_LOOP:
    ; Determinar tamano del bloque (min(128, restante si max_len > 0))
    LD      HL, (DK_MAX_LEN)
    LD      A, H
    OR      L
    JR      Z, @DLV_RD128           ; max_len == 0 -> leer hasta EOF
    LD      DE, 128
    OR      A
    SBC     HL, DE
    JR      C, @DLV_RD_REM          ; restante < 128
    LD      (DK_MAX_LEN), HL
    LD      A, H
    OR      L
    JR      NZ, @DLV_RD128          ; aun quedan bytes tras este bloque
    LD      HL, 128                 ; exactamente 128 restantes -> ultimo bloque
    JR      @DLV_MARK_LAST
@DLV_RD128:
    LD      HL, 128
    JR      @DLV_DO_RD
@DLV_RD_REM:
    ADD     HL, DE                  ; HL = restante (1..127)
    LD      DE, 0
    LD      (DK_MAX_LEN), DE
@DLV_MARK_LAST:
    LD      A, 1
    LD      (DK_LAST_BLK), A
    JR      @DLV_DO_RD2

@DLV_DO_RD:
    XOR     A
    LD      (DK_LAST_BLK), A

@DLV_DO_RD2:
    ; Leer bloque en DMA_BUF (0080h en Pagina 0)
    LD      A, (DK_HANDLE)
    LD      B, A
    LD      DE, DMA_BUF
    LD      C, DOS_READ
    CALL    BDOS_SAFE               ; HL = bytes realmente leidos, A = error
    LD      A, H
    OR      L
    JR      Z, @DLV_EOF             ; 0 bytes -> fin de archivo

    ; Sumar bytes leidos a DK_TOTAL
    PUSH    HL
    LD      DE, (DK_TOTAL)
    ADD     HL, DE
    LD      (DK_TOTAL), HL
    POP     BC                      ; C = bytes leidos (1..128)

    ; Volcar C bytes desde DMA_BUF (0080h) a VRAM con OUTI
    LD      B, C
    LD      HL, DMA_BUF
    LD      C, VDP_DATA_PORT
    DI
@DLV_OUT:
    OUTI
    NOP
    JR      NZ, @DLV_OUT
    EI

    LD      A, (DK_LAST_BLK)
    OR      A
    JR      Z, @DLV_LOOP

@DLV_EOF:
    CALL    DISK_CLOSE_HANDLE
    POP     HL                      ; HL = SCRAP
    LD      (HL), 0
    INC     HL
    LD      (HL), 0
    INC     HL
    LD      DE, (DK_TOTAL)
    LD      (HL), E
    INC     HL
    LD      (HL), D
    RET

@DLV_ERR_CL:
    PUSH    AF
    CALL    DISK_CLOSE_HANDLE
    POP     AF
@DLV_ERR:
    POP     HL
    LD      (HL), A
    INC     HL
    LD      (HL), 0
    INC     HL
    LD      (HL), 0
    INC     HL
    LD      (HL), 0
    RET

; ==============================================================================
; E = 21 : FUNC_ZX0_DECOMP
; Descomprime un bloque ZX0 en RAM (src_addr -> dst_addr).
; Entrada (DE = SCRAP):
;   +0..+1 : src_addr (en P0/P2/P3 o dentro de INTERNAL_MAP_BUF)
;   +2..+3 : dst_addr (0 = usar INTERNAL_MAP_BUF)
; Salida (en SCRAP):
;   +0..+1 : numero de bytes descomprimidos
; ==============================================================================
FUNC_ZX0_DECOMP:
    PUSH    DE                      ; Guardar SCRAP
    EX      DE, HL
    LD      E, (HL)
    INC     HL
    LD      D, (HL)                 ; DE = src_addr
    INC     HL
    LD      C, (HL)
    INC     HL
    LD      B, (HL)                 ; BC = dst_addr
    LD      A, B
    OR      C
    JR      NZ, @ZXD_DST_OK
    LD      BC, INTERNAL_MAP_BUF
@ZXD_DST_OK:
    EX      DE, HL                  ; HL = src_addr
    LD      D, B
    LD      E, C                    ; DE = dst_addr
    PUSH    DE                      ; Guardar inicio destino
    CALL    DZX0_STANDARD           ; DE = fin destino
    POP     HL                      ; HL = inicio destino
    EX      DE, HL
    OR      A
    SBC     HL, DE                  ; HL = bytes descomprimidos
    EX      DE, HL
    POP     HL                      ; HL = SCRAP
    LD      (HL), E
    INC     HL
    LD      (HL), D
    RET

; ==============================================================================
; E = 22 : FUNC_VRAM_UPLOAD
; Copia rapida RAM -> VRAM (17 bits) con OUTI.
; Entrada (DE = SCRAP):
;   +0..+1 : src_addr (0 = usar INTERNAL_MAP_BUF)
;   +2..+3 : vram_lo  (16 bits bajos)
;   +4..+5 : vram_hi  (bit 16: 0 o 1)
;   +6..+7 : length   (bytes a transferir, 1..65535)
; ==============================================================================
FUNC_VRAM_UPLOAD:
    EX      DE, HL
    LD      E, (HL)
    INC     HL
    LD      D, (HL)                 ; DE = src_addr
    LD      A, D
    OR      E
    JR      NZ, @VU_SRC_OK
    LD      DE, INTERNAL_MAP_BUF
@VU_SRC_OK:
    PUSH    DE                      ; [SP+2] = src_addr
    INC     HL
    LD      E, (HL)
    INC     HL
    LD      D, (HL)                 ; DE = vram_lo
    INC     HL
    LD      A, (HL)                 ; A = vram_hi
    AND     01H
    INC     HL
    INC     HL
    LD      C, (HL)
    INC     HL
    LD      B, (HL)                 ; BC = length
    LD      L, A
    LD      A, B
    OR      C
    JR      Z, @VU_ABORT

    PUSH    BC                      ; Guardar length
    LD      A, L                    ; A = vram_hi
    EX      DE, HL                  ; HL = vram_lo
    CALL    WAIT_VDP_READY
    DI
    CALL    VDP_SET_VRAM_WR_17
    POP     DE                      ; DE = length
    POP     HL                      ; HL = src_addr
    LD      C, VDP_DATA_PORT

@VU_LOOP:
    OUTI
    NOP
    DEC     DE
    LD      A, D
    OR      E
    JR      NZ, @VU_LOOP
    EI
    RET

@VU_ABORT:
    POP     DE
    RET

; ==============================================================================
; DESCOMPRESOR ESTANDAR ZX0 (Einar Saukas - 68 bytes Z80)
; Entrada: HL = origen comprimido, DE = destino descomprimido
; Salida:  DE = direccion siguiente al ultimo byte descomprimido
; ==============================================================================
DZX0_STANDARD:
    LD      BC, 0FFFFH              ; Preservar offset por defecto = 1
    PUSH    BC
    INC     BC
    LD      A, 80H
@DZX0_LITERALS:
    CALL    @DZX0_ELIAS             ; Longitud de literales
    LDIR                            ; Copiar literales
    ADD     A, A                    ; Copiar desde ultimo offset o nuevo?
    JR      C, @DZX0_NEW_OFF
    CALL    @DZX0_ELIAS             ; Longitud de copia
@DZX0_COPY:
    EX      (SP), HL                ; Preservar origen, recuperar offset
    PUSH    HL                      ; Preservar offset
    ADD     HL, DE                  ; Calcular direccion origen en ventana
    LDIR                            ; Copiar desde ventana
    POP     HL                      ; Recuperar offset
    EX      (SP), HL                ; Preservar offset, recuperar origen
    ADD     A, A                    ; Literales o nuevo offset?
    JR      NC, @DZX0_LITERALS
@DZX0_NEW_OFF:
    POP     BC                      ; Descartar ultimo offset
    LD      C, 0FEH                 ; Preparar offset negativo
    CALL    @DZX0_ELIAS_LP          ; MSB del offset
    INC     C
    RET     Z                       ; Fin de stream ZX0!
    LD      B, C
    LD      C, (HL)                 ; LSB del offset
    INC     HL
    RR      B
    RR      C
    PUSH    BC                      ; Guardar nuevo offset
    LD      BC, 1                   ; Longitud base
    CALL    NC, @DZX0_ELIAS_BT      ; Leer resto de longitud solo si Carry=0!
    INC     BC
    JR      @DZX0_COPY
@DZX0_ELIAS:
    INC     C                       ; Valor Elias Gamma interlaced
@DZX0_ELIAS_LP:
    ADD     A, A
    JR      NZ, @DZX0_ELIAS_SK
    LD      A, (HL)                 ; Cargar siguiente byte de bits
    INC     HL
    RLA
@DZX0_ELIAS_SK:
    RET     C
@DZX0_ELIAS_BT:
    ADD     A, A
    RL      C
    RL      B
    JR      @DZX0_ELIAS_LP

; ==============================================================================
; HELPERS DE DISCO MSX-DOS 2 (SEGUROS DESDE PAGINA 1 USANDO DMA_BUF EN 0080h)
; ==============================================================================

; BDOS_SAFE: Llama a BDOS (0005h) preservando IX e IY
BDOS_SAFE:
    PUSH    IX
    PUSH    IY
    CALL    BDOS_ENTRY
    POP     IY
    POP     IX
    RET

; DISK_OPEN_PATH: Copia nombre desde DE (0 -> DMA_BUF) a DMA_BUF como ASCIIZ
; (termina en 0 o CR 0Dh) y abre en solo lectura via DOS_OPEN (43h).
; Salida: Carry = 1 si error (A = err); Carry = 0 -> DK_HANDLE = B
DISK_OPEN_PATH:
    LD      A, D
    OR      E
    JR      NZ, @DOP_COPY
    ; Ya esta en DMA_BUF (0080h): solo reemplazar CR (0Dh) por 0
    LD      HL, DMA_BUF
    LD      B, 64
@DOP_ZLP:
    LD      A, (HL)
    OR      A
    JR      Z, @DOP_OPEN
    CP      0DH
    JR      Z, @DOP_SET0
    INC     HL
    DJNZ    @DOP_ZLP
@DOP_SET0:
    LD      (HL), 0
    JR      @DOP_OPEN

@DOP_COPY:
    EX      DE, HL                  ; HL = origen
    LD      DE, DMA_BUF
    LD      B, 63
@DOP_CLP:
    LD      A, (HL)
    OR      A
    JR      Z, @DOP_CEND
    CP      0DH
    JR      Z, @DOP_CEND
    LD      (DE), A
    INC     HL
    INC     DE
    DJNZ    @DOP_CLP
@DOP_CEND:
    XOR     A
    LD      (DE), A

@DOP_OPEN:
    LD      DE, DMA_BUF
    LD      A, 1                    ; Solo lectura
    LD      C, DOS_OPEN
    CALL    BDOS_SAFE
    OR      A
    JR      NZ, @DOP_FAIL
    LD      A, B
    LD      (DK_HANDLE), A
    OR      A                       ; Carry = 0 (OK)
    RET
@DOP_FAIL:
    SCF                             ; Carry = 1 (error en A)
    RET

; DISK_SKIP_BYTES: Salta HL bytes desde la posicion actual (DOS_SEEK A=1)
DISK_SKIP_BYTES:
    LD      A, (DK_HANDLE)
    LD      B, A
    LD      DE, 0
    LD      A, 1                    ; Metodo 1: relativo
    LD      C, DOS_SEEK
    CALL    BDOS_SAFE
    OR      A
    RET     Z
    SCF
    RET

; DISK_GET_REM_SIZE: Devuelve en HL los bytes restantes desde pos actual a EOF
DISK_GET_REM_SIZE:
    ; 1. Posicion actual
    LD      A, (DK_HANDLE)
    LD      B, A
    LD      DE, 0
    LD      HL, 0
    LD      A, 1
    LD      C, DOS_SEEK
    CALL    BDOS_SAFE
    PUSH    HL                      ; Guardar pos_lo
    ; 2. Tamano total (EOF)
    LD      A, (DK_HANDLE)
    LD      B, A
    LD      DE, 0
    LD      HL, 0
    LD      A, 2
    LD      C, DOS_SEEK
    CALL    BDOS_SAFE
    POP     DE                      ; DE = pos_lo
    PUSH    HL                      ; Guardar eof_lo
    ; 3. Restaurar posicion actual (DE)
    PUSH    DE
    EX      DE, HL                  ; HL = pos_lo
    LD      DE, 0
    LD      A, (DK_HANDLE)
    LD      B, A
    XOR     A                       ; Metodo 0: absoluto
    LD      C, DOS_SEEK
    CALL    BDOS_SAFE
    POP     DE                      ; DE = pos_lo
    POP     HL                      ; HL = eof_lo
    OR      A
    SBC     HL, DE                  ; HL = eof - pos
    RET

; DISK_READ_TO_RAM: Lee hasta DE bytes del handle abierto a HL (seguro para P1!)
; usando DMA_BUF (0080h) como puente de 128 bytes. Devuelve BC = total leido.
DISK_READ_TO_RAM:
    LD      (DK_DST_PTR), HL
    LD      (DK_REM_LEN), DE
    LD      HL, 0
    LD      (DK_TOTAL), HL

@DRR_LP:
    LD      HL, (DK_REM_LEN)
    LD      A, H
    OR      L
    JR      Z, @DRR_DONE
    LD      DE, 128
    OR      A
    SBC     HL, DE
    JR      C, @DRR_LAST
    LD      (DK_REM_LEN), HL
    LD      HL, 128
    JR      @DRR_RD
@DRR_LAST:
    ADD     HL, DE
    LD      DE, 0
    LD      (DK_REM_LEN), DE
@DRR_RD:
    LD      A, (DK_HANDLE)
    LD      B, A
    LD      DE, DMA_BUF
    LD      C, DOS_READ
    CALL    BDOS_SAFE               ; HL = bytes leidos
    LD      A, H
    OR      L
    JR      Z, @DRR_DONE
    LD      B, H
    LD      C, L
    ; Copiar BC bytes de DMA_BUF (P0) a DK_DST_PTR (P1/P2/P3)
    LD      HL, DMA_BUF
    LD      DE, (DK_DST_PTR)
    PUSH    BC
    LDIR
    LD      (DK_DST_PTR), DE
    POP     BC
    LD      HL, (DK_TOTAL)
    ADD     HL, BC
    LD      (DK_TOTAL), HL
    JR      @DRR_LP

@DRR_DONE:
    LD      BC, (DK_TOTAL)
    RET

; DISK_CLOSE_HANDLE: Cierra DK_HANDLE
DISK_CLOSE_HANDLE:
    LD      A, (DK_HANDLE)
    LD      B, A
    LD      C, DOS_CLOSE
    JP      BDOS_SAFE

; ==============================================================================
; NUCLEO DE VOLCADO RAPIDO A VRAM (SHADOW SAT + SHADOW SCT CON ROTACION)
; ==============================================================================

DO_SPR_FLUSH_ROT:
    CALL    SYNC_VDP_MODE_INFO
    LD      A, (ROT_MODE)
    OR      A
    JR      Z, DO_SPR_FLUSH_RAW

    LD      A, (SPR_COUNT)
    LD      B, A
    LD      A, (ROT_STEP)
    LD      C, A
    LD      A, (ROT_OFFSET)
    ADD     A, C
@ROT_MOD:
    CP      B
    JR      C, @ROT_MOD_OK
    SUB     B
    JR      @ROT_MOD
@ROT_MOD_OK:
    LD      (ROT_OFFSET), A

DO_SPR_FLUSH_RAW:
    LD      A, (SCRMOD)
    CP      2
    RET     C

    CALL    WAIT_VDP_READY

    LD      A, (ROT_MODE)
    OR      A
    JR      Z, @FL_START0
    LD      A, (ROT_OFFSET)
@FL_START0:
    LD      (FL_START_IDX), A

    LD      HL, (ATRBAS)
    DI
    CALL    VDP_SET_VRAM_WR

    LD      A, (SPR_COUNT)
    LD      (FL_REM), A
    LD      A, (FL_START_IDX)
    LD      E, A
    LD      C, VDP_DATA_PORT

@SAT_LOOP:
    LD      A, E
    ADD     A, A
    ADD     A, A
    LD      L, A
    LD      H, 0
    PUSH    DE
    LD      DE, SHADOW_SAT
    ADD     HL, DE
    POP     DE

    OUTI
    NOP
    NOP
    NOP
    NOP
    OUTI
    NOP
    NOP
    NOP
    NOP
    OUTI
    NOP
    NOP
    NOP
    NOP
    OUTI

    INC     E
    LD      A, (SPR_COUNT)
    CP      E
    JR      NZ, @SAT_IDX_OK
    LD      E, 0
@SAT_IDX_OK:
    LD      HL, FL_REM
    DEC     (HL)
    JR      NZ, @SAT_LOOP

    LD      A, (SCRMOD)
    CP      4
    JR      C, @FL_DONE
    LD      A, (ROT_MODE)
    CP      1
    JR      Z, @FL_DONE             ; Modo 1 = solo SAT; modos 0 y 2 vuelcan SAT+SCT

    LD      HL, (ATRBAS)
    LD      DE, 0200H
    OR      A
    SBC     HL, DE
    CALL    VDP_SET_VRAM_WR

    LD      A, (SPR_COUNT)
    LD      (FL_REM), A
    LD      A, (FL_START_IDX)
    LD      E, A
    LD      C, VDP_DATA_PORT

@SCT_LOOP:
    LD      L, E
    LD      H, 0
    ADD     HL, HL
    ADD     HL, HL
    ADD     HL, HL
    ADD     HL, HL
    PUSH    DE
    LD      DE, SHADOW_SCT
    ADD     HL, DE
    POP     DE

    LD      B, 16
@SCT_OUT:
    OUTI
    NOP
    JR      NZ, @SCT_OUT

    INC     E
    LD      A, (SPR_COUNT)
    CP      E
    JR      NZ, @SCT_IDX_OK
    LD      E, 0
@SCT_IDX_OK:
    LD      HL, FL_REM
    DEC     (HL)
    JR      NZ, @SCT_LOOP

@FL_DONE:
    EI
    RET

; ==============================================================================
; HELPERS DE BLITTER TILEMAP, MATEMATICAS, COLISIONES Y VDP
; ==============================================================================

BLIT_SINGLE_TILE_HMMM:
    PUSH    DE
    LD      D, A

    CALL    IS_WIDE_MODE
    LD      E, 5
    JR      NZ, @BST_BOK
    INC     E
@BST_BOK:
    LD      A, (MAP_TILE_SZ)
    OR      A
    JR      Z, @BST_SOK
    DEC     E
@BST_SOK:
    LD      B, E
    LD      A, 1
@BST_MKM:
    ADD     A, A
    DJNZ    @BST_MKM
    DEC     A
    AND     D
    LD      L, A
    LD      H, 0
    CALL    MUL_HL_TILESZ
    LD      (BLIT_SX), HL

    LD      B, E
    LD      A, D
@BST_DIV:
    SRL     A
    DJNZ    @BST_DIV
    LD      L, A
    LD      H, 0
    CALL    MUL_HL_TILESZ
    LD      A, (MAP_ATLAS_PG)
    ADD     A, H
    LD      H, A
    LD      (BLIT_SY), HL

    POP     DE
    PUSH    DE
    CALL    IS_WIDE_MODE
    LD      A, 3FH
    JR      Z, @BST_MX
    LD      A, 1FH
@BST_MX:
    LD      C, A
    LD      A, (MAP_TILE_SZ)
    OR      A
    JR      Z, @BST_M8
    SRL     C
    LD      A, 0FH
    JR      @BST_XY
@BST_M8:
    LD      A, 1FH
@BST_XY:
    AND     E
    LD      L, A
    LD      H, 0
    CALL    MUL_HL_TILESZ
    LD      A, (MAP_DEST_PG)
    ADD     A, H
    LD      H, A
    LD      (BLIT_DY), HL

    POP     DE
    LD      A, D
    AND     C
    LD      L, A
    LD      H, 0
    CALL    MUL_HL_TILESZ
    LD      (BLIT_DX), HL

    CALL    WAIT_VDP_READY
    DI
    LD      A, 32
    OUT     (VDP_CTRL_PORT), A
    LD      A, 128 + 17
    OUT     (VDP_CTRL_PORT), A
    LD      HL, BLIT_SX
    LD      BC, 12 * 256 + VDP_INDR_PORT
    OTIR
    XOR     A
    OUT     (C), A
    OUT     (C), A
    LD      A, VDP_CMD_HMMM
    OUT     (C), A
    EI
    RET

MUL_HL_TILESZ:
    ADD     HL, HL
    ADD     HL, HL
    ADD     HL, HL
    LD      A, (MAP_TILE_SZ)
    OR      A
    RET     Z
    ADD     HL, HL
    RET

PX_TO_TILE_HL:
    SRA     H
    RR      L
    SRA     H
    RR      L
    SRA     H
    RR      L
    LD      A, (MAP_TILE_SZ)
    OR      A
    RET     Z
    SRA     H
    RR      L
    RET

IS_WIDE_MODE:
    LD      A, (SCRMOD)
    CP      6
    RET     Z
    CP      7
    RET

MAP_CALC_CELL_PTR:
    BIT     7, D
    JR      NZ, @MCP_OOB
    BIT     7, H
    JR      NZ, @MCP_OOB
    PUSH    HL
    LD      HL, (MAP_W)
    OR      A
    SBC     HL, DE
    JR      C, @MCP_OOB_POP
    JR      Z, @MCP_OOB_POP
    POP     HL
    PUSH    DE
    EX      DE, HL
    LD      HL, (MAP_H)
    OR      A
    SBC     HL, DE
    JR      C, @MCP_OOB_POP
    JR      Z, @MCP_OOB_POP
    LD      BC, (MAP_W)
    CALL    MUL_U16_LO16
    POP     DE
    ADD     HL, DE
    LD      DE, (MAP_ADDR)
    ADD     HL, DE
    OR      A
    RET
@MCP_OOB_POP:
    POP     HL
@MCP_OOB:
    SCF
    RET

MAP_SAMPLE_TILE:
    CALL    MAP_CALC_CELL_PTR
    JR      C, @MST_FREE
    LD      A, (HL)
    LD      HL, MAP_SOLID_THR
    CP      (HL)
    CCF
    RET
@MST_FREE:
    XOR     A
    RET

AABB_TEST_IX:
    LD      L, (IX+8)
    LD      H, (IX+9)
    LD      E, (IX+12)
    LD      D, (IX+13)
    ADD     HL, DE
    EX      DE, HL
    LD      L, (IX+0)
    LD      H, (IX+1)
    CALL    CMP_S16_HL_DE
    RET     NC

    LD      L, (IX+0)
    LD      H, (IX+1)
    LD      E, (IX+4)
    LD      D, (IX+5)
    ADD     HL, DE
    EX      DE, HL
    LD      L, (IX+8)
    LD      H, (IX+9)
    CALL    CMP_S16_HL_DE
    RET     NC

    LD      L, (IX+10)
    LD      H, (IX+11)
    LD      E, (IX+14)
    LD      D, (IX+15)
    ADD     HL, DE
    EX      DE, HL
    LD      L, (IX+2)
    LD      H, (IX+3)
    CALL    CMP_S16_HL_DE
    RET     NC

    LD      L, (IX+2)
    LD      H, (IX+3)
    LD      E, (IX+6)
    LD      D, (IX+7)
    ADD     HL, DE
    EX      DE, HL
    LD      L, (IX+10)
    LD      H, (IX+11)
    JP      CMP_S16_HL_DE

CMP_S16_HL_DE:
    PUSH    HL
    PUSH    DE
    LD      A, H
    XOR     80H
    LD      H, A
    LD      A, D
    XOR     80H
    LD      D, A
    OR      A
    SBC     HL, DE
    POP     DE
    POP     HL
    RET

MUL_U16_LO16:
    LD      HL, 0
    LD      A, 16
@MUL_LP:
    ADD     HL, HL
    SLA     E
    RL      D
    JR      NC, @MUL_NA
    ADD     HL, BC
@MUL_NA:
    DEC     A
    JR      NZ, @MUL_LP
    RET

SYNC_VDP_MODE_INFO:
    LD      A, (SCRMOD)
    CP      4
    JR      C, @SV_MSX1
    LD      A, 212
    LD      (SPR_Y_HIDDEN), A
    LD      A, (RG11SAV)
    AND     02H
    RLCA
    LD      (SPR_VRAM_A16), A
    RET
@SV_MSX1:
    LD      A, 192
    LD      (SPR_Y_HIDDEN), A
    XOR     A
    LD      (SPR_VRAM_A16), A
    RET

CLEAR_ALL_SHADOW_SPR:
    LD      HL, SHADOW_SAT
    LD      B, MAX_SPR_LIMIT
    LD      A, (SPR_Y_HIDDEN)
    LD      C, A
@CAS_LP:
    LD      (HL), C
    INC     HL
    LD      (HL), 0
    INC     HL
    LD      (HL), 0
    INC     HL
    LD      (HL), 0FH
    INC     HL
    DJNZ    @CAS_LP
    RET

FILL_SHADOW_SCT_SOLID:
    LD      L, A
    LD      H, 0
    ADD     HL, HL
    ADD     HL, HL
    ADD     HL, HL
    ADD     HL, HL
    LD      DE, SHADOW_SCT
    ADD     HL, DE
    LD      A, B
    LD      B, 16
@FSC_LP:
    LD      (HL), A
    INC     HL
    DJNZ    @FSC_LP
    RET

WAIT_VDP_READY:
    LD      A, (SCRMOD)
    CP      4
    RET     C
@WVR_LP:
    LD      A, 2
    DI
    OUT     (VDP_CTRL_PORT), A
    LD      A, 128 + 15
    OUT     (VDP_CTRL_PORT), A
    IN      A, (VDP_CTRL_PORT)
    RRA                             ; Bit 0 (CE) -> Carry
    LD      A, 0                    ; Preservar Carry!
    OUT     (VDP_CTRL_PORT), A
    LD      A, 128 + 15
    EI
    OUT     (VDP_CTRL_PORT), A
    JR      C, @WVR_LP
    RET

; VDP_SET_VRAM_WR: Puntero VRAM usando SPR_VRAM_A16 (para SAT/SCT/NameTable)
VDP_SET_VRAM_WR:
    LD      A, (SCRMOD)
    CP      4
    JR      C, @VSW_ADDR14
    LD      A, H
    RLCA
    RLCA
    AND     03H
    PUSH    HL
    LD      HL, SPR_VRAM_A16
    OR      (HL)
    POP     HL
    OUT     (VDP_CTRL_PORT), A
    LD      A, 128 + 14
    OUT     (VDP_CTRL_PORT), A
@VSW_ADDR14:
    LD      A, L
    OUT     (VDP_CTRL_PORT), A
    LD      A, H
    AND     3FH
    OR      40H
    OUT     (VDP_CTRL_PORT), A
    RET

; VDP_SET_VRAM_WR_17: Puntero VRAM explicito de 17 bits (A = bit 16: 0/1, HL = 0..FFFFh)
; Llamar siempre con DI activo.
VDP_SET_VRAM_WR_17:
    LD      B, A                    ; Guardar bit 16 (0 o 1)
    LD      A, (SCRMOD)
    CP      4
    JR      C, @VSW17_14
    LD      A, B
    RLCA
    RLCA                            ; bit 0 -> bit 2 (A16)
    AND     04H
    LD      B, A
    LD      A, H
    RLCA
    RLCA
    AND     03H                     ; bits 15..14
    OR      B
    OUT     (VDP_CTRL_PORT), A
    LD      A, 128 + 14
    OUT     (VDP_CTRL_PORT), A
@VSW17_14:
    LD      A, L
    OUT     (VDP_CTRL_PORT), A
    LD      A, H
    AND     3FH
    OR      40H
    OUT     (VDP_CTRL_PORT), A
    RET

; ==============================================================================
; VARIABLES Y BUFFERS EN RAM DEL DRIVER (PAGINA 1)
; ==============================================================================

; --- Bloque 1: Sprites y VSYNC ---
SPR_COUNT:          DEFB 31
ROT_MODE:           DEFB 1
ROT_STEP:           DEFB 3
ROT_OFFSET:         DEFB 0
SPR_Y_HIDDEN:       DEFB 212
SPR_VRAM_A16:       DEFB 0
FL_START_IDX:       DEFB 0
FL_REM:             DEFB 0
LAST_JIFFY:         DEFW 0

; --- Bloque 2: Tilemap y Blitter HMMM ---
MAP_ADDR:           DEFW INTERNAL_MAP_BUF
MAP_CUR_PTR:        DEFW INTERNAL_MAP_BUF
MAP_W:              DEFW 0
MAP_H:              DEFW 0
MAP_TILE_SZ:        DEFB 0
MAP_ATLAS_PG:       DEFB 1
MAP_DEST_PG:        DEFB 0
MAP_SOLID_THR:      DEFB 128

MD_CAM_X:           DEFW 0
MD_CAM_Y:           DEFW 0
MD_ROW_PTR:         DEFW 0
MD_TILE_PTR:        DEFW 0
MD_DST_X:           DEFB 0
MD_DST_Y:           DEFB 0
MD_CUR_X:           DEFB 0
MD_CUR_Y:           DEFB 0
MD_COLS:            DEFB 0
MD_ROWS:            DEFB 0
MD_REM_C:           DEFB 0
MD_REM_R:           DEFB 0

BLIT_SX:            DEFW 0
BLIT_SY:            DEFW 0
BLIT_DX:            DEFW 0
BLIT_DY:            DEFW 0
BLIT_NX:            DEFW 8
BLIT_NY:            DEFW 8

; --- Bloque 2: Colisiones ---
CM_X0:              DEFW 0
CM_Y0:              DEFW 0
CM_X1:              DEFW 0
CM_Y1:              DEFW 0
CM_TX0:             DEFW 0
CM_TY0:             DEFW 0
CM_TX1:             DEFW 0
CM_TY1:             DEFW 0
CM_MASK:            DEFB 0
CM_TILE:            DEFB 0
AABB_BOX:           DEFS 16

; --- Bloque 3: Disco y ZX0 ---
DK_HANDLE:          DEFB 0
DK_ZX0_FLG:         DEFB 0
DK_VRAM_HI:         DEFB 0
DK_LAST_BLK:        DEFB 0
DK_SKIP:            DEFW 0
DK_MAX_LEN:         DEFW 0
DK_VRAM_LO:         DEFW 0
DK_TOTAL:           DEFW 0
DK_DST_PTR:         DEFW 0
DK_REM_LEN:         DEFW 0
DK_ZX0_SRC:         DEFW 0

; --- Tablas sombra de sprites (Pagina 1) ---
SHADOW_SAT:         DEFS 128        ; 32 sprites x 4 bytes
SHADOW_SCT:         DEFS 512        ; 32 sprites x 16 bytes

; --- Buffer interno de 8 KB para mapas y descompresion ZX0 (Pagina 1) ---
INTERNAL_MAP_BUF:   DEFS INT_MAP_SIZE

END_OF_DEVICE_HANDLER:
