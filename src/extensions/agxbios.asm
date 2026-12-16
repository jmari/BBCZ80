; ==============================================================================
; agxbios.asm (AGX.LIB) - Advanced Gaming Extension para BBC BASIC MSX-DOS 2
; Plataforma:   MSX1 / MSX2 / MSX2+ (MSX-DOS 2 / Nextor)
; Ensamblador:  z88dk-z80asm (ORG 4000h, Pagina 1, cargado con ld.com)
; Interfaz:     EXTBIO (DEVICE_ID = 153) via instruccion SYS de BBC BASIC:
;                 SYS 153, func [, arg1..arg8] [TO var1..var8]
;
; --- Bloque 1 (v1.0): VSYNC + Shadow SAT/SCT con rotacion de sprites ---
;   E = 0  : FUNC_PRESENCE  -> Estandar EXTBIO (A=153, BC=0162h, nombre en KFUNC)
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
;
; --- Bloque 4 (v1.3): Paleta V9938 (Fade/Rotacion) + Split-Screen R#19 ---
;   E = 23 : PAL_SET        -> Fija color (0..15) en PAL_BASE (R,G,B 0..7)
;                              Args: col, r, g, b, [apply (0/1)]
;   E = 24 : PAL_LOAD       -> Carga 32B a PAL_BASE (0=BUF+off, 1=VRAM, 2=DEF, 3=RAM)
;                              Args: mode, arg2, arg3, [apply (0/1)]
;   E = 25 : PAL_FADE       -> Fade en rango [first..first+count-1] (0=negro,7=norm,14=blc)
;                              Args: target_lvl, first, count (0=16), speed (0=inmed)
;   E = 26 : PAL_ROTATE     -> Rota ciclicamente colores en PAL_BASE (+ VDP opcional)
;                              Args: first, count (2..16), dir (0=der,1=izq), [apply]
;   E = 27 : SPLIT_ON       -> Activa split-screen R#19 (SCREEN 5..8, respeta sprites P1)
;                              Args: split_y, top_pg, top_sy, bot_pg, bot_vy, flags, hud_bg
;                              flags: b0=SPD HUD, b1=hud_bg, b2=no P1, b3=R#18 ambos, b4=HUD_TOP
;                              Ret:  TO st% (0=OK, 1=clamped por sprites P1, 2=modo<5)
;   E = 28 : SPLIT_UPDATE   -> Actualiza parametros split (-1 = mantener actual)
;                              Args: top_sy, game_pg, split_y, bot_vy -> Ret: TO st%
;   E = 29 : SPLIT_OFF      -> Desactiva IE1, restaura VDP y desengancha H.KEYI/H.TIMI
;   E = 30 : SET_ADJUST     -> Ajuste fino VDP R#18 (dx, [dy]: -8..+7 o 0..15)
;                              Compatible con Split-Screen (HUD fijo arriba o abajo)
;
; --- Bloque 5 (v1.4): Input + Blitter VDP + HUD Numerico + Trig/RNG + Save ---
;   E = 31 : INPUT_READ     -> Lee Teclado (NEWKEY) + Joystick (PSG) con flanco
;                              Args: [mode (0=KB+J1, 1=KB+J2, 2=J1, 3=J2)]
;                              Ret:  TO cur%, trig% (b0=U,1=D,2=L,3=R,4=A,5=B,6=P,7=ESC)
;   E = 32 : VDP_BLIT       -> Blitter VDP directo (SC5..8, Y=0..1023, 4 paginas)
;                              Args: sx/col, sy, dx, dy, w, h, op (0=HMMM,1=LMMM+T,2=HMMV,3=LMMV)
;   E = 33 : HUD_NUM        -> Estampa entero 0..65535 en HUD (HMMM / Name Table)
;                              Args: val, tx, ty, digits (1..5), base_tile, [dst_pg]
;   E = 34 : TRIG_LUT       -> Seno/Coseno enteros (-127..+127) para angulo 0..255
;                              Args: angle -> Ret: TO sin%, cos%
;   E = 35 : RND16          -> Generador Xorshift 16 bits (periodo 65535)
;                              Args: [seed (0=continuar)] -> Ret: TO val%
;   E = 36 : DISK_SAVE_MEM  -> Guarda RAM (o buffer interno 8KB) a disco MSX-DOS 2
;                              Args: [name_addr (0=&80)], [src_addr (0=BUF)], length
;                              Ret:  TO err% (0=OK), bytes_written%
;
; --- Bloque 5B (v1.6): Motor Unificado 3 Scrolls (Y R#23 + X MSX2 / MSX2+) ---
;   E = 37 : SCROLL_INIT    -> Inicializa camara 2D (X,Y en px)
;                              Args: page_a, page_b, view_rows, cam_x, cam_y [, h_mode]
;                                    h_mode: 0=MSX2 (R#18+Pre-Blit HMMM),
;                                            1=MSX2+ auto (V9958 R#25..27, fallback MSX2),
;                                            2=MSX2+ forzado (V9958 R#25..27)
;                              Ret:  TO cam_x%, cam_y%, active_h_mode%
;   E = 38 : SCROLL_SET     -> Mueve camara 2D (cam_x, cam_y en px) en los 3 modos
;                              Args: cam_x, cam_y -> Ret: TO cam_x%, cam_y%
; ==============================================================================

; --- Constantes del sistema MSX / BIOS / BDOS / VDP ---
BDOS_ENTRY          EQU 0005H       ; Entrada BDOS MSX-DOS 2
DMA_BUF             EQU 0080H       ; Buffer 128B en Pagina 0 (nombre / streaming)
DOS_OPEN            EQU 43H         ; MSX-DOS 2: Abrir handle (DE=path, A=mode)
DOS_CREATE          EQU 44H         ; MSX-DOS 2: Crear handle (DE=path, A=mode, B=attr)
DOS_CLOSE           EQU 45H         ; MSX-DOS 2: Cerrar handle (B=handle)
DOS_READ            EQU 48H         ; MSX-DOS 2: Leer handle (B=h, DE=buf, HL=len)
DOS_WRITE           EQU 49H         ; MSX-DOS 2: Escribir handle (B=h, DE=buf, HL=len)
DOS_SEEK            EQU 4AH         ; MSX-DOS 2: Mover puntero (B=h, A=m, DE:HL=off)

KFUNC               EQU 0F87FH      ; Area de trabajo para nombre EXTBIO
JIFFY               EQU 0FC9EH      ; Contador de VBlank (50/60 Hz, 2 bytes)
SCRMOD              EQU 0FCAFH      ; Modo de pantalla actual (0..8)
RG11SAV             EQU 0FFEAH      ; Copia en RAM de VDP R#11 (bits 1..0 = A16:A15 SAT)
ATRBAS              EQU 0F928H      ; Direccion base SAT en VRAM (16 bits bajos)

VDP_DATA_PORT       EQU 98H         ; Puerto de datos VRAM
VDP_CTRL_PORT       EQU 99H         ; Puerto de control / estado VDP
VDP_PAL_PORT        EQU 9AH         ; Puerto de paleta VDP V9938/V9958 (MSX2)
VDP_INDR_PORT       EQU 9BH         ; Puerto de registros indirectos VDP (MSX2)
VDP_CMD_HMMM        EQU 0D0H        ; Comando VDP High-Speed Move VRAM->VRAM
VDP_CMD_LMMM_TIMP   EQU 98H         ; Comando VDP Logical Move VRAM->VRAM (color 0 transp.)
VDP_CMD_HMMV        EQU 0C0H        ; Comando VDP High-Speed Fill VDP->VRAM
VDP_CMD_LMMV        EQU 80H         ; Comando VDP Logical Fill VDP->VRAM (1 px exacto)

; --- Constantes PSG y Matriz de Teclado (Bloque 5: INPUT_READ) ---
PSG_ADDR_PORT       EQU 0A0H        ; Puerto direccion AY-3-8910
PSG_WRITE_PORT      EQU 0A1H        ; Puerto escritura AY-3-8910
PSG_READ_PORT       EQU 0A2H        ; Puerto lectura AY-3-8910
NEWKEY_ROW4         EQU 0FBE9H      ; Fila 4: R Q P O N M L K (bit5=P)
NEWKEY_ROW5         EQU 0FBEAH      ; Fila 5: Z Y X W V U T S (bit7=Z, bit5=X)
NEWKEY_ROW6         EQU 0FBEBH      ; Fila 6: F3 F2 F1 CODE CAPS GRAPH CTRL SHIFT
NEWKEY_ROW7         EQU 0FBECH      ; Fila 7: RET SEL BS STOP TAB ESC F5 F4 (bit2=ESC)
NEWKEY_ROW8         EQU 0FBEDH      ; Fila 8: RIGHT DOWN UP LEFT DEL INS HOME SPACE

MAX_SPR_LIMIT       EQU 32          ; Maximo fisico de planos de sprites MSX
INT_MAP_SIZE        EQU 8192        ; 8 KB de buffer interno para mapas / assets

; --- Constantes BIOS / Hooks / Stub Residente Pagina 3 (Bloque 4) ---
RG0SAV              EQU 0F3DFH      ; Copia BIOS VDP R#0 (bit 4 = IE1)
RG2SAV              EQU 0F3E1H      ; Copia BIOS VDP R#2 (Display Page)
RG7SAV              EQU 0F3E6H      ; Copia BIOS VDP R#7 (Backdrop)
RG8SAV              EQU 0FFE7H      ; Copia BIOS VDP R#8 (bit 1 = SPD)
RG18SAV             EQU 0FFF1H      ; Copia BIOS VDP R#18 (Ajuste H/V)
RG23SAV             EQU 0FFF6H      ; Copia BIOS VDP R#23 (Scroll Y)
H_KEYI              EQU 0FD9AH      ; Hook IRQ general (5 bytes)
H_TIMI              EQU 0FD9FH      ; Hook VBlank (5 bytes)

; Area residente en Pagina 3 (BUF de ROM BASIC 0F55Eh..0F65Fh, libre en DOS2;
; no pisa KBUF 0F41Fh..0F55Ch usado por ld.com para trampolines EXTBIO)
SPL_P3_BASE         EQU 0F560H      ; Base del bloque de control + stub (256 B disp.)
P3_ACTIVE           EQU SPL_P3_BASE + 0
P3_SPLIT_Y          EQU SPL_P3_BASE + 1   ; Almacena (split_y - 2)
P3_P1_DESC          EQU SPL_P3_BASE + 2   ; Word: L=low(P3_BOT_R18/R27), H=len(2/4)
P3_P2_DESC          EQU SPL_P3_BASE + 4   ; Word: L=low(P3_BOT_R2/R25),  H=len(8/10)
P3_T_DESC           EQU SPL_P3_BASE + 6   ; Word: L=low(P3_TOP_R2/REGS), H=len(10/16)
P3_T_LEN            EQU SPL_P3_BASE + 7   ; 10 (V9938) o 16 (V9958: bit 4 = 1)
; Orden optimo 2 fases (todo en pagina 0F5h): R#27,R#26,R#25,R#2,R#23,R#8,R#7,R#18
P3_TOP_REGS         EQU SPL_P3_BASE + 8   ; 0F568h..0F577h
P3_TOP_R27          EQU P3_TOP_REGS + 0
P3_TOP_R26          EQU P3_TOP_REGS + 2
P3_TOP_R25          EQU P3_TOP_REGS + 4
P3_TOP_R2           EQU P3_TOP_REGS + 6
P3_TOP_R23          EQU P3_TOP_REGS + 8
P3_TOP_R8           EQU P3_TOP_REGS + 10
P3_TOP_R7           EQU P3_TOP_REGS + 12
P3_TOP_R18          EQU P3_TOP_REGS + 14
P3_BOT_REGS         EQU SPL_P3_BASE + 24  ; 0F578h..0F587h
P3_BOT_R27          EQU P3_BOT_REGS + 0
P3_BOT_R26          EQU P3_BOT_REGS + 2
P3_BOT_R25          EQU P3_BOT_REGS + 4
P3_BOT_R2           EQU P3_BOT_REGS + 6
P3_BOT_R23          EQU P3_BOT_REGS + 8
P3_BOT_R8           EQU P3_BOT_REGS + 10
P3_BOT_R7           EQU P3_BOT_REGS + 12
P3_BOT_R18          EQU P3_BOT_REGS + 14
P3_OLD_KEYI         EQU SPL_P3_BASE + 40  ; Copia 5 bytes H.KEYI original (0F588h)
P3_OLD_TIMI         EQU SPL_P3_BASE + 45  ; Copia 5 bytes H.TIMI original (0F58Dh)
P3_CODE_ORG         EQU SPL_P3_BASE + 50  ; Entrada P3_HKEYI (0F592h)
    ORG     4000H

; ==============================================================================
; CABECERA ESTANDAR EXTBIO (PAGINA 1)
; ==============================================================================
START_OF_DEVICE_HANDLER:
    JR      EXEC_GAME_FUNCTION      ; +0..+1: Salto al despachador EXTBIO
DEVICE_ID:
    DEFB    153                     ; +2: ID de dispositivo (150=GRX, 151=SND, 152=PPI, 153=AGX)
DEVICE_NAME:
    DEFM    "MSX AGX Engine", 0     ; +3..+11h (15 bytes, Advanced Gaming Extension)
DEVICE_VERSION:
    DEFW    0162H                   ; Version 1.62 (Split 2-Fase H-Scroll + M2+ -8)

; ==============================================================================
; DESPACHADOR PRINCIPAL EXTBIO
; Entrada: D = 153, E = numero de funcion (0..38), HL = SCRAP (Pagina 0)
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
    DEFW    FUNC_PAL_SET            ; E = 23 : Fijar color RGB (0..7) en PAL_BASE
    DEFW    FUNC_PAL_LOAD           ; E = 24 : Cargar paleta (BUF/VRAM/DEF/RAM)
    DEFW    FUNC_PAL_FADE           ; E = 25 : Fade de paleta (0=negro,7=norm,14=blc)
    DEFW    FUNC_PAL_ROTATE         ; E = 26 : Rotacion ciclica de rango de paleta
    DEFW    FUNC_SPLIT_ON           ; E = 27 : Activar split-screen R#19 (P1 safe)
    DEFW    FUNC_SPLIT_UPDATE       ; E = 28 : Actualizar parametros split (-1=igual)
    DEFW    FUNC_SPLIT_OFF          ; E = 29 : Desactivar split y restaurar VDP/hooks
    DEFW    FUNC_SET_ADJUST         ; E = 30 : Ajuste fino VDP R#18 (scroll H/V)
    DEFW    FUNC_INPUT_READ         ; E = 31 : Teclado + Joystick con flanco
    DEFW    FUNC_VDP_BLIT           ; E = 32 : Blitter VDP (HMMM/LMMM+T/HMMV/LMMV)
    DEFW    FUNC_HUD_NUM            ; E = 33 : Impresion rapida de numero en HUD
    DEFW    FUNC_TRIG_LUT           ; E = 34 : Seno/Coseno enteros (-127..+127)
    DEFW    FUNC_RND16              ; E = 35 : Generador Xorshift 16 bits
    DEFW    FUNC_DISK_SAVE_MEM      ; E = 36 : Guardar RAM/Buffer a disco DOS2
    DEFW    FUNC_SCROLL_INIT        ; E = 37 : Inicializar scroll 2D (X,Y px)
    DEFW    FUNC_SCROLL_SET         ; E = 38 : Actualizar scroll 2D (cam_x, cam_y)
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

    ; Detectar VDP V9958 (MSX2+) leyendo S#1 bits 5..1 (ID = 2)
    CALL    DETECT_VDP_V9958

    ; Sincronizar ajuste R#18 y limpiar estado previo de mandos / scroll
    LD      A, (RG18SAV)
    LD      (SPL_CUR_R18), A
    LD      HL, 0
    LD      (INP_PREV), HL
    XOR     A
    LD      (SCR_ACTIVE), A
    LD      (SCR_H_MODE), A
    LD      (SCR_PREP_DIR), A
    LD      (SCR_PREP_ROW), A
    LD      (SCR_V25), A
    LD      (SCR_V26), A
    LD      (SCR_V27), A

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

    CALL    WAIT_B_VBLANKS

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
MD_DRAW_NAMETABLE:
    LD      A, (MD_ROWS)
    LD      B, A
    LD      A, (MD_DST_Y)
    LD      (MD_CUR_Y), A

@MDT_ROW_LP:
    PUSH    BC
    LD      A, (MD_CUR_Y)
    CP      24
    JR      NC, @MDT_NEXT_ROW

    LD      E, A
    LD      A, (MD_DST_X)
    CALL    CALC_NT_ADDR            ; HL = 1800h + ty*32 + (tx&1Fh), E = tx&1Fh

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
    LD      E, A
    LD      A, (IX+8)
    CALL    CALC_NT_ADDR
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
    LD      DE, 0
    POP     HL
    JP      DK_RET_4B

@DLM_OK:
    LD      D, B
    LD      E, C
    XOR     A
    POP     HL
    JP      DK_RET_4B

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
    XOR     A
    LD      DE, (DK_TOTAL)
    POP     HL
    JP      DK_RET_4B

@DLV_ERR_CL:
    PUSH    AF
    CALL    DISK_CLOSE_HANDLE
    POP     AF
@DLV_ERR:
    LD      DE, 0
    POP     HL
    JP      DK_RET_4B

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
    EX      DE, HL                  ; HL = vram_lo, E = vram_hi
    CALL    WAIT_VDP_READY          ; Preserva HL y DE (solo modifica AF)
    LD      A, E                    ; A = vram_hi intacto (0 o 1)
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
DISK_PREP_PATH:
    LD      A, D
    OR      E
    JR      NZ, @DOP_COPY
    ; Ya esta en DMA_BUF (0080h): solo reemplazar CR (0Dh) por 0
    LD      HL, DMA_BUF
    LD      B, 64
@DOP_ZLP:
    LD      A, (HL)
    OR      A
    RET     Z
    CP      0DH
    JR      Z, @DOP_SET0
    INC     HL
    DJNZ    @DOP_ZLP
@DOP_SET0:
    LD      (HL), 0
    RET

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
    RET

DISK_OPEN_PATH:
    CALL    DISK_PREP_PATH
    LD      DE, DMA_BUF
    LD      A, 1                    ; Solo lectura
    LD      C, DOS_OPEN
DISK_OPEN_FINISH:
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

; DISK_CREATE_PATH: Crea/sobrescribe archivo en escritura via DOS_CREATE (44h)
DISK_CREATE_PATH:
    CALL    DISK_PREP_PATH
    LD      DE, DMA_BUF
    XOR     A                       ; Modo 0: lectura/escritura
    LD      B, 0                    ; Atributos normales (sobrescribe si existe)
    LD      C, DOS_CREATE
    JR      DISK_OPEN_FINISH

; DISK_SKIP_BYTES: Salta HL bytes desde la posicion actual (DOS_SEEK A=1)
; DISK_SEEK_A: A = metodo (0=abs, 1=rel, 2=eof), HL = offset_lo (DE=0)
DISK_SEEK_A:
    LD      C, A
    LD      A, (DK_HANDLE)
    LD      B, A
    LD      A, C
    LD      DE, 0
    LD      C, DOS_SEEK
    JP      BDOS_SAFE

DISK_SKIP_BYTES:
    LD      A, 1
    CALL    DISK_SEEK_A
    OR      A
    RET     Z
    SCF
    RET

; DISK_GET_REM_SIZE: Devuelve en HL los bytes restantes desde pos actual a EOF
DISK_GET_REM_SIZE:
    LD      HL, 0
    LD      A, 1
    CALL    DISK_SEEK_A
    PUSH    HL                      ; pos_lo
    LD      HL, 0
    LD      A, 2
    CALL    DISK_SEEK_A
    POP     DE                      ; DE = pos_lo
    PUSH    HL                      ; eof_lo
    PUSH    DE
    EX      DE, HL                  ; HL = pos_lo
    XOR     A
    CALL    DISK_SEEK_A
    POP     DE
    POP     HL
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

; DK_RET_4B: Escribe A (err_lo), 0, E, D en (HL = SCRAP) y retorna
DK_RET_4B:
    LD      (HL), A
    INC     HL
    LD      (HL), 0
    INC     HL
    LD      (HL), E
    INC     HL
    LD      (HL), D
    RET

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

    ; Calcular Y oculto seguro frente a scroll R#23 (MSX2: 212 + R#23, evitar 216=D8h)
    LD      A, (SCRMOD)
    CP      4
    JR      C, @FL_HY_MSX1
    LD      A, (SPL_HOOKED)
    OR      A
    JR      Z, @FL_HY_BIOS
    LD      A, (P3_ACTIVE)
    OR      A
    JR      Z, @FL_HY_BIOS
    LD      A, (SPL_CUR_FLAGS)
    BIT     4, A                    ; HUD_TOP? (zona de juego abajo)
    LD      A, (P3_TOP_R23)
    JR      Z, @FL_HY_ADD
    LD      A, (P3_BOT_R23)
    JR      @FL_HY_ADD
@FL_HY_BIOS:
    LD      A, (RG23SAV)
@FL_HY_ADD:
    ADD     A, 212
    CP      0D8H                    ; 216 = terminador SAT Sprite Mode 2
    JR      NZ, @FL_HY_STORE
    INC     A                       ; 217 = fuera de pantalla, sin cortar SAT
    JR      @FL_HY_STORE
@FL_HY_MSX1:
    LD      A, (SPR_Y_HIDDEN)
@FL_HY_STORE:
    LD      (FL_HIDE_Y), A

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

    ; Byte 0 (Y): si es SPR_Y_HIDDEN, escribir FL_HIDE_Y (inmune a R#23)
    LD      A, (SPR_Y_HIDDEN)
    CP      (HL)
    LD      A, (HL)
    JR      NZ, @SAT_Y_OUT
    LD      A, (FL_HIDE_Y)
@SAT_Y_OUT:
    OUT     (C), A                  ; 12 T
    INC     HL                      ;  6 T
    NOP                             ;  4 T
    NOP                             ;  4 T
    NOP                             ;  4 T
    NOP                             ;  4 T (>= 34 T antes del siguiente OUTI)
    OUTI                            ; Byte 1 (X)
    NOP
    NOP
    NOP
    NOP
    OUTI                            ; Byte 2 (PAT)
    NOP
    NOP
    NOP
    NOP
    OUTI                            ; Byte 3 (COL)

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

    LD      DE, VDP_CMD_HMMM        ; D = 0 (CLR), E = HMMM
VDP_EXEC_CMD_12:
    PUSH    DE                      ; Guardar D=CLR, E=CMD
    CALL    WAIT_VDP_READY
    POP     DE
    DI
    LD      A, 32
    OUT     (VDP_CTRL_PORT), A
    LD      A, 128 + 17             ; R#17 = 32 (auto-incremento R#32..R#46)
    OUT     (VDP_CTRL_PORT), A
    LD      HL, BLIT_SX
    LD      BC, 12 * 256 + VDP_INDR_PORT
    OTIR                            ; R#32..R#43
    OUT     (C), D                  ; R#44 = CLR
    XOR     A
    OUT     (C), A                  ; R#45 = ARG (0)
    OUT     (C), E                  ; R#46 = CMR (comando)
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

; CALC_NT_ADDR: E = ty (0..23), A = tx -> HL = 1800h + ty*32 + (tx&1Fh), E = tx&1Fh
CALC_NT_ADDR:
    AND     1FH
    LD      L, E
    LD      H, 0
    ADD     HL, HL
    ADD     HL, HL
    ADD     HL, HL
    ADD     HL, HL
    ADD     HL, HL
    LD      E, A
    LD      D, 0
    ADD     HL, DE
    LD      DE, 1800H
    ADD     HL, DE
    LD      E, A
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
; BLOQUE 4A: MOTOR DE PALETA V9938 (E = 23..26)
; Convencion de entrada de handlers: DE = SCRAP (Pagina 0)
; ==============================================================================

; ==============================================================================
; E = 23 : FUNC_PAL_SET
; Modifica un color en PAL_BASE (R,G,B 0..7) y opcionalmente lo envia al VDP.
; Entrada (DE = SCRAP):
;   +0..+1 : col   (0..15)
;   +2..+3 : R     (0..7)
;   +4..+5 : G     (0..7)
;   +6..+7 : B     (0..7)
;   +8..+9 : apply (0 = solo PAL_BASE, != 0 = volcar al VDP)
; ==============================================================================
FUNC_PAL_SET:
    PUSH    IX
    PUSH    DE
    POP     IX

    LD      A, (IX+0)
    AND     0FH
    LD      C, A                    ; C = col (0..15)
    ADD     A, A                    ; col * 2
    LD      E, A
    LD      D, 0
    LD      HL, PAL_BASE
    ADD     HL, DE

    LD      A, (IX+2)               ; R (0..7)
    AND     07H
    RLCA
    RLCA
    RLCA
    RLCA
    LD      B, A                    ; R << 4
    LD      A, (IX+6)               ; B (0..7)
    AND     07H
    OR      B                       ; (R << 4) | B
    LD      (HL), A
    INC     HL
    LD      A, (IX+4)               ; G (0..7)
    AND     07H
    LD      (HL), A

    LD      A, (IX+8)               ; apply?
    OR      (IX+9)
    JR      Z, @PS_DONE

    DEC     HL                      ; HL = PAL_BASE + col*2
    LD      B, 1                    ; 1 entrada
    LD      A, C                    ; indice inicial = col
    CALL    PAL_FLUSH_RANGE

@PS_DONE:
    POP     IX
    RET

; ==============================================================================
; E = 24 : FUNC_PAL_LOAD
; Carga 32 bytes (16 colores V9938) en PAL_BASE y opcionalmente al VDP.
; Entrada (DE = SCRAP):
;   +0..+1 : mode  (0=INTERNAL_MAP_BUF+arg2, 1=VRAM 17-bit, 2=MSX2 def, 3=RAM)
;   +2..+3 : arg2  (offset en buffer / vram_lo / ram_addr en P0/P2/P3)
;   +4..+5 : arg3  (vram_hi bit 16: 0 o 1 si mode=1)
;   +6..+7 : apply (0 = solo PAL_BASE, != 0 = volcar al VDP)
; ==============================================================================
FUNC_PAL_LOAD:
    PUSH    IX
    PUSH    DE
    POP     IX

    LD      A, (IX+0)
    OR      A
    JR      Z, @PL_FROM_BUF
    DEC     A
    JR      Z, @PL_FROM_VRAM
    DEC     A
    JR      Z, @PL_DEFAULT

    ; mode = 3: 32 bytes desde direccion RAM directa (P0/P2/P3)
    LD      L, (IX+2)
    LD      H, (IX+3)
    LD      DE, PAL_BASE
    LD      BC, 32
    LDIR
    JR      @PL_MAYBE_APPLY

@PL_DEFAULT:
    ; mode = 2: paleta MSX2 estandar
    LD      HL, PAL_MSX2_DEF
    LD      DE, PAL_BASE
    LD      BC, 32
    LDIR
    JR      @PL_MAYBE_APPLY

@PL_FROM_BUF:
    ; mode = 0: 32 bytes desde INTERNAL_MAP_BUF + offset (clamp <= 8160)
    LD      L, (IX+2)
    LD      H, (IX+3)
    LD      DE, INT_MAP_SIZE - 32 + 1
    OR      A
    SBC     HL, DE
    ADD     HL, DE
    JR      C, @PL_OFF_OK
    LD      HL, INT_MAP_SIZE - 32
@PL_OFF_OK:
    LD      DE, INTERNAL_MAP_BUF
    ADD     HL, DE
    LD      DE, PAL_BASE
    LD      BC, 32
    LDIR
    JR      @PL_MAYBE_APPLY

@PL_FROM_VRAM:
    ; mode = 1: leer 32 bytes desde VRAM 17 bits (ej. &7680 en SC5)
    LD      E, (IX+2)               ; A0..A7
    LD      D, (IX+3)               ; A8..A15
    LD      A, (IX+4)               ; A16 (bit 0)
    AND     01H
    LD      HL, PAL_BASE
    CALL    PAL_READ_VRAM32

@PL_MAYBE_APPLY:
    LD      A, 7
    LD      (PAL_CUR_LVL), A        ; Nivel de referencia = brillo normal (7)

    LD      A, (IX+6)
    OR      (IX+7)
    JR      Z, @PL_DONE

    LD      HL, PAL_BASE
    XOR     A                       ; col inicial = 0
    LD      B, 16                   ; 16 colores
    CALL    PAL_FLUSH_RANGE

@PL_DONE:
    POP     IX
    RET

; ==============================================================================
; E = 25 : FUNC_PAL_FADE
; Aplica fade aditivo/sustractivo al rango [first_col..first_col+count-1].
; Entrada (DE = SCRAP):
;   +0..+1 : target_lvl (0=negro, 1..6=oscurecer, 7=normal, 8..14=blanco)
;   +2..+3 : first_col  (0..15)
;   +4..+5 : count      (1..16; 0 => 16)
;   +6..+7 : speed      (0=inmediato; 1..255=VBlanks entre pasos)
; ==============================================================================
FUNC_PAL_FADE:
    PUSH    IX
    PUSH    DE
    POP     IX

    ; Clamp target_lvl a [0..14] (valores negativos -> 0)
    BIT     7, (IX+1)
    JR      Z, @PF_POS_LVL
    XOR     A
    JR      @PF_LVL_OK
@PF_POS_LVL:
    LD      A, (IX+1)
    OR      A
    JR      NZ, @PF_LVL_MAX
    LD      A, (IX+0)
    CP      15
    JR      C, @PF_LVL_OK
@PF_LVL_MAX:
    LD      A, 14
@PF_LVL_OK:
    LD      (PF_TGT_LVL), A

    ; Normalizar rango [first_col, count]
    LD      A, (IX+2)
    AND     0FH
    LD      (PF_FIRST), A
    LD      B, A
    LD      A, (IX+4)
    OR      A
    JR      NZ, @PF_CNT_NZ
    LD      A, 16
@PF_CNT_NZ:
    LD      C, A
    LD      A, 16
    SUB     B                       ; max_count = 16 - first_col
    CP      C
    JR      NC, @PF_CNT_OK          ; max_count >= count
    LD      C, A                    ; clamp count
@PF_CNT_OK:
    LD      A, C
    LD      (PF_COUNT), A

    ; Modo inmediato (speed == 0)?
    LD      A, (IX+6)
    OR      A
    JR      NZ, @PF_SMOOTH

    LD      A, (PF_TGT_LVL)
    LD      (PAL_CUR_LVL), A
    CALL    PAL_APPLY_FADE_LVL
    POP     IX
    RET

@PF_SMOOTH:
    LD      (PF_SPEED), A
    ; Si ya estamos en el nivel destino, aplicar una vez y salir
    LD      A, (PAL_CUR_LVL)
    LD      HL, PF_TGT_LVL
    CP      (HL)
    JR      NZ, @PF_STEP_LOOP
    CALL    PAL_APPLY_FADE_LVL
    POP     IX
    RET

@PF_STEP_LOOP:
    LD      A, (PAL_CUR_LVL)
    LD      HL, PF_TGT_LVL
    CP      (HL)
    JR      Z, @PF_DONE
    JR      C, @PF_INC_LVL
    DEC     A
    JR      @PF_STORE_LVL
@PF_INC_LVL:
    INC     A
@PF_STORE_LVL:
    LD      (PAL_CUR_LVL), A

    ; Esperar PF_SPEED VBlanks (EI activo: SOUND.LIB y Split siguen vivos)
    LD      A, (PF_SPEED)
    LD      B, A
    CALL    WAIT_B_VBLANKS

    LD      A, (PAL_CUR_LVL)
    CALL    PAL_APPLY_FADE_LVL
    JR      @PF_STEP_LOOP

@PF_DONE:
    POP     IX
    RET

; ==============================================================================
; E = 26 : FUNC_PAL_ROTATE
; Rota ciclicamente un subrango de PAL_BASE (agua, lava, neon) y opcionalmente
; lo vuelca al VDP.
; Entrada (DE = SCRAP):
;   +0..+1 : first_col (0..15)
;   +2..+3 : count     (2..16)
;   +4..+5 : dir       (0 = derecha, != 0 = izquierda)
;   +6..+7 : apply     (0 = solo PAL_BASE, != 0 = volcar rango al VDP)
; ==============================================================================
FUNC_PAL_ROTATE:
    PUSH    IX
    PUSH    DE
    POP     IX

    LD      A, (IX+0)
    AND     0FH
    LD      (PF_FIRST), A
    LD      B, A

    LD      A, (IX+2)
    LD      C, A
    LD      A, 16
    SUB     B
    CP      C
    JR      NC, @PR_CNT_OK
    LD      C, A
@PR_CNT_OK:
    LD      A, C
    CP      2
    JR      C, @PR_DONE             ; Necesita al menos 2 colores
    LD      (PF_COUNT), A

    ; first_ptr = PAL_BASE + first_col * 2
    LD      A, (PF_FIRST)
    ADD     A, A
    LD      E, A
    LD      D, 0
    LD      HL, PAL_BASE
    ADD     HL, DE
    PUSH    HL                      ; Guardar first_ptr

    ; bytes_to_move = (count - 1) * 2
    LD      A, (PF_COUNT)
    DEC     A
    ADD     A, A
    LD      C, A
    LD      B, 0                    ; BC = (count - 1) * 2

    LD      A, (IX+4)               ; dir
    OR      (IX+5)
    JR      NZ, @PR_LEFT

    ; --- Rotacion a la derecha (dir = 0) ---
    POP     HL                      ; HL = first_ptr
    PUSH    HL
    ADD     HL, BC                  ; HL = last_ptr
    LD      E, (HL)
    INC     HL
    LD      D, (HL)                 ; DE = ultima entrada
    PUSH    DE                      ; Guardar ultima entrada

    ; LDDR desde (last_ptr - 1) hacia (last_ptr + 1), BC bytes
    LD      D, H
    LD      E, L                    ; DE = last_ptr + 1
    DEC     HL
    DEC     HL                      ; HL = last_ptr - 1
    LDDR

    POP     DE                      ; DE = ultima entrada guardada
    POP     HL                      ; HL = first_ptr
    LD      (HL), E
    INC     HL
    LD      (HL), D
    DEC     HL                      ; HL = first_ptr
    JR      @PR_MAYBE_APPLY

@PR_LEFT:
    ; --- Rotacion a la izquierda (dir = 1) ---
    POP     HL                      ; HL = first_ptr
    LD      E, (HL)
    INC     HL
    LD      D, (HL)                 ; DE = primera entrada
    DEC     HL
    PUSH    HL                      ; Guardar first_ptr
    PUSH    DE                      ; Guardar primera entrada

    ; LDIR desde (first_ptr + 2) hacia first_ptr, BC bytes
    LD      D, H
    LD      E, L                    ; DE = first_ptr
    INC     HL
    INC     HL                      ; HL = first_ptr + 2
    LDIR                            ; Al terminar, DE = last_ptr

    POP     HL                      ; HL = primera entrada guardada
    EX      DE, HL                  ; HL = last_ptr, DE = entrada
    LD      (HL), E
    INC     HL
    LD      (HL), D
    POP     HL                      ; HL = first_ptr

@PR_MAYBE_APPLY:
    LD      A, (IX+6)
    OR      (IX+7)
    JR      Z, @PR_DONE

    ; HL ya apunta a PAL_BASE + first_col * 2
    LD      A, (PF_COUNT)
    LD      B, A
    LD      A, (PF_FIRST)
    CALL    PAL_FLUSH_RANGE

@PR_DONE:
    POP     IX
    RET

; ------------------------------------------------------------------------------
; Helper: PAL_APPLY_FADE_LVL
; Entrada: A = nivel (0..14), usa PF_FIRST y PF_COUNT.
; Genera PAL_WORK para el rango y lo vuelca al VDP (puerto 9Ah).
; ------------------------------------------------------------------------------
PAL_APPLY_FADE_LVL:
    CP      7
    JR      Z, @PAF_DIRECT
    JR      C, @PAF_DARKEN

    ; Aclarar hacia blanco: delta = lvl - 7 (1..7)
    SUB     7
    LD      (PF_DELTA), A
    LD      A, 1
    LD      (PF_MODE), A
    JR      @PAF_COMPUTE

@PAF_DARKEN:
    ; Oscurecer hacia negro: delta = 7 - lvl (1..7)
    LD      B, A
    LD      A, 7
    SUB     B
    LD      (PF_DELTA), A
    XOR     A
    LD      (PF_MODE), A

@PAF_COMPUTE:
    LD      A, (PF_FIRST)
    ADD     A, A
    LD      C, A
    LD      B, 0
    LD      HL, PAL_BASE
    ADD     HL, BC                  ; HL = PAL_BASE + first*2
    LD      DE, PAL_WORK
    EX      DE, HL
    ADD     HL, BC                  ; HL = PAL_WORK + first*2
    EX      DE, HL                  ; HL = PAL_BASE + f*2, DE = PAL_WORK + f*2
    PUSH    DE                      ; Guardar inicio en PAL_WORK para flush

    LD      A, (PF_COUNT)
    LD      B, A

@PAF_LOOP:
    PUSH    BC
    ; Byte 0: (R << 4) | B
    LD      A, (HL)
    LD      C, A
    ; Canal R (nibble alto)
    RRCA
    RRCA
    RRCA
    RRCA
    AND     07H
    CALL    @PAF_COMP
    RLCA
    RLCA
    RLCA
    RLCA
    LD      B, A                    ; R' << 4
    ; Canal B (nibble bajo)
    LD      A, C
    AND     07H
    CALL    @PAF_COMP
    OR      B
    LD      (DE), A
    INC     HL
    INC     DE

    ; Byte 1: G (0..7)
    LD      A, (HL)
    AND     07H
    CALL    @PAF_COMP
    LD      (DE), A
    INC     HL
    INC     DE

    POP     BC
    DJNZ    @PAF_LOOP

    POP     HL                      ; HL = PAL_WORK + first*2
    LD      A, (PF_COUNT)
    LD      B, A
    LD      A, (PF_FIRST)
    JP      PAL_FLUSH_RANGE

@PAF_DIRECT:
    ; Nivel 7: enviar directamente desde PAL_BASE sin calculo
    LD      A, (PF_FIRST)
    ADD     A, A
    LD      E, A
    LD      D, 0
    LD      HL, PAL_BASE
    ADD     HL, DE
    LD      A, (PF_COUNT)
    LD      B, A
    LD      A, (PF_FIRST)
    JP      PAL_FLUSH_RANGE

; Sub-helper @PAF_COMP: A = componente (0..7). Preserva BC, DE, HL.
@PAF_COMP:
    PUSH    BC
    LD      C, A                    ; C = componente (0..7)
    LD      A, (PF_DELTA)
    LD      B, A                    ; B = delta (1..7)
    LD      A, (PF_MODE)
    OR      A                       ; Z=1 -> darken, Z=0 -> brighten
    LD      A, C                    ; No altera flags
    JR      NZ, @PAFC_ADD
    ; Darken: max(0, A - B)
    SUB     B
    JR      NC, @PAFC_RET
    XOR     A
    JR      @PAFC_RET
@PAFC_ADD:
    ; Brighten: min(7, A + B)
    ADD     A, B
    CP      8
    JR      C, @PAFC_RET
    LD      A, 7
@PAFC_RET:
    POP     BC
    RET

; ------------------------------------------------------------------------------
; Helper: PAL_FLUSH_RANGE
; Entrada: A = indice inicial (0..15), B = nro colores (1..16), HL = ptr datos
; ------------------------------------------------------------------------------
PAL_FLUSH_RANGE:
    DI
    OUT     (VDP_CTRL_PORT), A
    LD      A, 90H                  ; R#16 = indice inicial de paleta
    OUT     (VDP_CTRL_PORT), A

    LD      C, VDP_PAL_PORT
@PFR_LOOP:
    OUTI                            ; Byte 0: (R<<4)|B (decrementa B)
    INC     B                       ; Restaurar contador de colores
    NOP
    NOP
    OUTI                            ; Byte 1: G (decrementa B; Z=1 si B==0)
    JR      NZ, @PFR_LOOP
    EI
    RET

; ------------------------------------------------------------------------------
; Helper: PAL_READ_VRAM32
; Entrada: DE = VRAM A0..A15, A = A16 (0/1), HL = destino RAM
; Lee 32 bytes de VRAM con espaciado >= 41 T-states (seguro fuera de VBlank)
; ------------------------------------------------------------------------------
PAL_READ_VRAM32:
    PUSH    AF
    PUSH    DE
    PUSH    HL
    CALL    WAIT_VDP_READY
    POP     HL
    POP     DE
    POP     AF

    LD      C, A                    ; C = A16
    DI

    ; R#14 = (A16 << 2) | (D >> 6)
    LD      A, C
    RLCA
    RLCA
    AND     04H
    LD      B, A
    LD      A, D
    RLCA
    RLCA
    AND     03H
    OR      B
    OUT     (VDP_CTRL_PORT), A
    LD      A, 8EH                  ; R#14
    OUT     (VDP_CTRL_PORT), A

    LD      A, E
    OUT     (VDP_CTRL_PORT), A      ; A0..A7
    LD      A, D
    AND     3FH                     ; bit 6 = 0 (lectura VRAM)
    OUT     (VDP_CTRL_PORT), A

    LD      B, 32
    NOP                             ; Margen prefetch V9938
    NOP
@PRV_LOOP:
    IN      A, (VDP_DATA_PORT)      ; 11 T
    LD      (HL), A                 ;  7 T
    INC     HL                      ;  6 T
    NOP                             ;  4 T
    DJNZ    @PRV_LOOP               ; 13 T -> 41 T-states entre lecturas

    ; Restaurar R#14 = 0 por limpieza
    XOR     A
    OUT     (VDP_CTRL_PORT), A
    LD      A, 8EH
    OUT     (VDP_CTRL_PORT), A
    EI
    RET

; ------------------------------------------------------------------------------
; Helper: WAIT_B_VBLANKS (B = 1..255)
; ------------------------------------------------------------------------------
WAIT_B_VBLANKS:
    EI
    LD      HL, JIFFY
@WBV_OUTER:
    LD      A, (HL)
@WBV_SPIN:
    HALT
    CP      (HL)
    JR      Z, @WBV_SPIN
    DJNZ    @WBV_OUTER
    RET

; ==============================================================================
; BLOQUE 4B: SPLIT-SCREEN POR INTERRUPCION DE LINEA R#19 (E = 27..29)
; Respeta integramente las tablas de sprites en Pagina 1 de GRX.LIB v2.6:
;   - Nunca modifica R#5, R#6 ni R#11.
;   - Guarda automatica SPL_CLAMP_P1: SC5/6 <= linea 231, SC7/8 <= linea 239.
;   - Stub autocontenido en Pagina 3 (0F560h..0F65Fh), sin tocar KBUF de ld.com.
;   - Siempre restaura R#15 = 0 y nunca lee S#0 en H.KEYI.
; ==============================================================================

; ==============================================================================
; E = 27 : FUNC_SPLIT_ON
; Entrada (DE = SCRAP):
;   +0..+1 : split_y      (8..203)
;   +2..+3 : top_page     (0..3 en SC5/6, 0..1 en SC7/8)
;   +4..+5 : top_scroll_y (0..255)
;   +6..+7 : bot_page     (0..3 en SC5/6, 0..1 en SC7/8)
;   +8..+9 : bot_vram_y   (0..255)
;  +10..+11: flags        (b0=ocultar spr HUD, b1=hud_bg, b2=no guarda P1,
;                          b3=R#18 ambas zonas, b4=HUD_TOP: marcador arriba)
;  +12..+13: hud_bg_color (valor R#7 del HUD si flags bit 1 = 1)
; Salida (SCRAP+0, TO st%):
;   0 = OK, 1 = bot_vram_y recortado por sprites P1, 2 = modo < SCREEN 5
; ==============================================================================
FUNC_SPLIT_ON:
    PUSH    IX
    PUSH    DE
    POP     IX

    ; Solo valido en modos bitmap MSX2 (SCREEN 5..8)
    LD      A, (SCRMOD)
    CP      5
    JR      NC, @SO_MODE_OK
    LD      (IX+0), 2
    LD      (IX+1), 0
    POP     IX
    RET

@SO_MODE_OK:
    ; 1. Clamp split_y a [8..203]
    LD      A, (IX+0)
    CP      8
    JR      NC, @SO_Y_LO_OK
    LD      A, 8
@SO_Y_LO_OK:
    CP      204
    JR      C, @SO_Y_HI_OK
    LD      A, 203
@SO_Y_HI_OK:
    LD      (SPL_CUR_Y), A

    ; 2. Validar paginas segun SCRMOD (SC5/6 -> 0..3; SC7/8 -> 0..1)
    LD      A, (SCRMOD)
    CP      7
    LD      C, 03H
    JR      C, @SO_PGMASK
    LD      C, 01H
@SO_PGMASK:
    LD      A, (IX+2)               ; top_page
    AND     C
    LD      (SPL_CUR_TOP_PG), A
    LD      A, (IX+6)               ; bot_page
    AND     C
    LD      (SPL_CUR_BOT_PG), A

    LD      A, (IX+4)               ; top_scroll_y
    LD      (SPL_CUR_TOP_SY), A
    LD      A, (IX+10)              ; flags
    LD      (SPL_CUR_FLAGS), A
    LD      A, (IX+12)              ; bot_bg_color
    LD      (SPL_CUR_BOT_BG), A

    ; 3. Aplicar guarda de tablas de sprites en Pagina 1 de GRX.LIB
    LD      A, (IX+8)               ; bot_vram_y solicitado
    LD      (SPL_CUR_BOT_VY), A
    CALL    SPL_CLAMP_P1            ; Valida bot_vy y top_sy (si HUD_TOP); D = status (0/1)
    LD      (IX+0), D               ; Devolver status en SCRAP+0
    LD      (IX+1), 0

    ; 4. Instalar stub en Pagina 3 (idempotente: solo si SPL_HOOKED == 0)
    DI
    LD      A, (SPL_HOOKED)
    OR      A
    JR      NZ, @SO_WRITE_PARAMS

    ; Copiar codigo ISR a Pagina 3 (P3_CODE_ORG) e inicializar codigos VDP
    LD      HL, SPL_HKEYI_SRC
    LD      DE, P3_CODE_ORG
    LD      BC, SPL_STUB_END - SPL_HKEYI_SRC
    LDIR

    LD      HL, SPL_REG_CODES
    LD      DE, P3_TOP_REGS + 1
    LD      BC, P3_BOT_REGS + 1
    LD      A, 8
@SO_INIT_RC:
    PUSH    AF
    LD      A, (HL)
    LD      (DE), A
    LD      (BC), A
    INC     HL
    INC     DE
    INC     DE
    INC     BC
    INC     BC
    POP     AF
    DEC     A
    JR      NZ, @SO_INIT_RC

    ; Guardar hooks originales (5 bytes cada uno)
    LD      HL, H_KEYI
    LD      DE, P3_OLD_KEYI
    LD      BC, 5
    LDIR
    LD      HL, H_TIMI
    LD      DE, P3_OLD_TIMI
    LD      BC, 5
    LDIR

    ; Inicializar P3_ACTIVE = 0 antes de parchear los hooks
    XOR     A
    LD      (P3_ACTIVE), A

    ; Instalar JP P3_CODE_ORG en H.KEYI (FD9Ah)
    LD      A, 0C3H
    LD      (H_KEYI), A
    LD      HL, P3_CODE_ORG
    LD      (H_KEYI + 1), HL

    ; Instalar JP P3_HTIMI_AD en H.TIMI (FD9Fh)
    LD      (H_TIMI), A
    LD      HL, P3_HTIMI_AD
    LD      (H_TIMI + 1), HL

    LD      A, 1
    LD      (SPL_HOOKED), A

@SO_WRITE_PARAMS:
    CALL    SPL_SYNC_P3_BLOCK

    ; Limpiar posible FH pendiente leyendo S#1 y restaurar R#15 = 0
    CALL    VDP_READ_S1_RST

    ; Programar R#19 inicial y activar IE1 (bit 4) en RG0SAV y VDP R#0
    LD      C, VDP_CTRL_PORT
    LD      A, (P3_SPLIT_Y)
    LD      HL, P3_TOP_R23
    ADD     A, (HL)
    LD      B, 93H
    CALL    VDP_WR_REG_AB
    LD      A, (RG0SAV)
    OR      10H
    LD      (RG0SAV), A
    LD      B, 80H
    CALL    VDP_WR_REG_AB

    LD      A, 1
    LD      (P3_ACTIVE), A
    EI

    POP     IX
    RET

; ==============================================================================
; E = 28 : FUNC_SPLIT_UPDATE
; Actualizacion atomica por fotograma (-1 / &FFFF mantiene el valor actual).
; Entrada (DE = SCRAP):
;   +0..+1 : top_scroll_y (-1 mantener)
;   +2..+3 : game_page    (top_pg si bit4=0; bot_pg si bit4=1 HUD_TOP; -1 igual)
;   +4..+5 : split_y      (-1 mantener)
;   +6..+7 : bot_vram_y   (-1 mantener)
; Salida (SCRAP+0, TO st%): 0 = OK, 1 = recortado por sprites en Pagina 1
; ==============================================================================
FUNC_SPLIT_UPDATE:
    PUSH    IX
    PUSH    DE
    POP     IX

    ; arg1: top_scroll_y
    LD      A, (IX+1)
    INC     A                       ; FFh -> 0 (valor -1)
    JR      Z, @SU_CHK_PG
    LD      A, (IX+0)
    LD      (SPL_CUR_TOP_SY), A

@SU_CHK_PG:
    ; arg2: game_page (top_pg si HUD abajo; bot_pg si HUD_TOP bit 4 = 1)
    LD      A, (IX+3)
    INC     A
    JR      Z, @SU_CHK_Y
    LD      A, (SCRMOD)
    CP      7
    LD      C, 03H
    JR      C, @SU_PGM
    LD      C, 01H
@SU_PGM:
    LD      A, (IX+2)
    AND     C
    LD      B, A
    LD      A, (SPL_CUR_FLAGS)
    BIT     4, A                    ; HUD_TOP? -> conmutar bot_pg (juego abajo)
    LD      A, B
    JR      NZ, @SU_SET_BPG
    LD      (SPL_CUR_TOP_PG), A
    JR      @SU_CHK_Y
@SU_SET_BPG:
    LD      (SPL_CUR_BOT_PG), A

@SU_CHK_Y:
    ; arg3: split_y
    LD      A, (IX+5)
    INC     A
    JR      Z, @SU_CHK_BVY
    LD      A, (IX+4)
    CP      8
    JR      NC, @SU_Y_LO
    LD      A, 8
@SU_Y_LO:
    CP      204
    JR      C, @SU_Y_HI
    LD      A, 203
@SU_Y_HI:
    LD      (SPL_CUR_Y), A

@SU_CHK_BVY:
    ; arg4: bot_vram_y
    LD      A, (IX+7)
    INC     A
    JR      Z, @SU_RECLAMP
    LD      A, (IX+6)
    LD      (SPL_CUR_BOT_VY), A

@SU_RECLAMP:
    ; Revalidar siempre contra sprites de Pagina 1 (por si cambio split_y)
    CALL    SPL_CLAMP_P1
    LD      (IX+0), D
    LD      (IX+1), 0

    ; Volcado atomico al bloque de control de Pagina 3
    DI
    CALL    SPL_SYNC_P3_BLOCK
    EI

    POP     IX
    RET

; ==============================================================================
; E = 29 : FUNC_SPLIT_OFF
; Desactiva IE1, limpia FH, restaura R#15=0/R#2/R#23/R#8/R#7 y desengancha hooks
; ==============================================================================
FUNC_SPLIT_OFF:
    DI
    ; 1. Detener ejecucion en los stubs de Pagina 3
    LD      A, (SPL_HOOKED)
    OR      A
    JR      Z, @SOFF_VDP
    XOR     A
    LD      (P3_ACTIVE), A

@SOFF_VDP:
    ; 2. Desactivar IE1 (bit 4) en RG0SAV y R#0
    LD      A, (RG0SAV)
    AND     0EFH
    LD      (RG0SAV), A
    OUT     (VDP_CTRL_PORT), A
    LD      A, 80H                  ; R#0
    OUT     (VDP_CTRL_PORT), A

    ; 3. Limpiar posible FH pendiente y garantizar R#15 = 0
    CALL    VDP_READ_S1_RST

    ; 4. Restaurar R#2, R#23=0, R#8, R#7, R#18 desde copias BIOS (R#5/6/11 intactos)
    LD      C, VDP_CTRL_PORT
    LD      A, (RG2SAV)
    LD      B, 82H
    CALL    VDP_WR_REG_AB
    XOR     A
    LD      (RG23SAV), A
    LD      B, 97H
    CALL    VDP_WR_REG_AB
    LD      A, (RG8SAV)
    LD      B, 88H
    CALL    VDP_WR_REG_AB
    LD      A, (RG7SAV)
    LD      B, 87H
    CALL    VDP_WR_REG_AB
    LD      A, (RG18SAV)
    LD      (SPL_CUR_R18), A
    LD      B, 92H
    CALL    VDP_WR_REG_AB

    XOR     A
    LD      (SCR_V25), A
    LD      (SCR_V26), A
    LD      (SCR_V27), A
    CALL    SCR_FLUSH_V9958

    ; 5. Desenganchar solo si H.KEYI y H.TIMI siguen apuntando a nuestro stub
    LD      A, (SPL_HOOKED)
    OR      A
    JR      Z, @SOFF_DONE

    LD      HL, H_KEYI
    LD      DE, P3_CODE_ORG
    CALL    @SOFF_CHK_JP
    JR      NZ, @SOFF_DONE
    LD      HL, H_TIMI
    LD      DE, P3_HTIMI_AD
    CALL    @SOFF_CHK_JP
    JR      NZ, @SOFF_DONE

    ; Restaurar hooks originales
    LD      HL, P3_OLD_KEYI
    LD      DE, H_KEYI
    LD      BC, 5
    LDIR
    LD      HL, P3_OLD_TIMI
    LD      DE, H_TIMI
    LD      BC, 5
    LDIR
    XOR     A
    LD      (SPL_HOOKED), A

@SOFF_DONE:
    EI
    RET

@SOFF_CHK_JP:
    LD      A, (HL)
    CP      0C3H
    RET     NZ
    INC     HL
    LD      A, (HL)
    CP      E
    RET     NZ
    INC     HL
    LD      A, (HL)
    CP      D
    RET


; ==============================================================================
; E = 30 : FUNC_SET_ADJUST
; Configura el registro de ajuste VDP R#18 (scroll horizontal/vertical fino).
; Entrada (DE = SCRAP):
;   +0..+1 : dx (-8..+7 con signo, o 0..15; -3..+4 ideal para scroll 8 px)
;   +2..+3 : dy (opcional, defecto 0; -8..+7 o 0..15, bits 7..4 de R#18)
; Comportamiento:
;   - Si Split-Screen esta activo (P3_ACTIVE != 0): actualiza P3_TOP_R18 de
;     forma atomica (se aplica en el siguiente VBlank junto a R#2 y R#23),
;     manteniendo el HUD inferior quieto en P3_BOT_R18 (RG18SAV).
;   - Si Split-Screen NO esta activo: escribe VDP R#18 inmediatamente.
; ==============================================================================
FUNC_SET_ADJUST:
    EX      DE, HL
    LD      A, (HL)                 ; dx (bits 3..0)
    AND     0FH
    LD      B, A
    INC     HL
    INC     HL
    LD      A, (HL)                 ; dy (bits 3..0 -> 7..4)
    AND     0FH
    RLCA
    RLCA
    RLCA
    RLCA
    OR      B                       ; A = (dy << 4) | (dx & 0Fh)

; Helper SET_ADJUST_RAW: Entrada A = valor R#18 ((dy<<4)|(dx&0Fh)).
; Reutilizado por FUNC_SET_ADJUST, FUNC_SCROLL_INIT y FUNC_SCROLL_SET.
SET_ADJUST_RAW:
    LD      (SPL_CUR_R18), A

    DI
    LD      B, A
    LD      A, (SPL_HOOKED)
    OR      A
    JR      Z, @SA_DIRECT
    LD      A, (P3_ACTIVE)
    OR      A
    JR      Z, @SA_DIRECT

    ; Split activo: aplicar R#18 a zona de juego (arriba si b4=0, abajo si b4=1)
    LD      A, (SPL_CUR_FLAGS)
    BIT     3, A                    ; Bit 3: aplicar R#18 a ambas zonas?
    JR      NZ, @SA_BOTH
    BIT     4, A                    ; Bit 4: HUD_TOP (zona de juego abajo)?
    LD      A, B
    JR      NZ, @SA_BOT_ONLY
    LD      (P3_TOP_R18), A
    JR      @SA_DONE
@SA_BOT_ONLY:
    LD      (P3_BOT_R18), A
    JR      @SA_DONE
@SA_BOTH:
    LD      A, B
    LD      (P3_TOP_R18), A
    LD      (P3_BOT_R18), A
    JR      @SA_DONE

@SA_DIRECT:
    ; Sin split activo: escribir directamente a VDP R#18
    LD      A, B
    OUT     (VDP_CTRL_PORT), A
    LD      A, 92H                  ; R#18
    OUT     (VDP_CTRL_PORT), A

@SA_DONE:
    EI
    RET

; ------------------------------------------------------------------------------
; Helper: SPL_CLAMP_P1
; Protege las tablas de sprites de GRX.LIB v2.6 al final de Pagina 1:
;   SCREEN 5/6: SCT=F400h (linea 232), SAT=F600h, SPT=F800h..FFFFh
;   SCREEN 7/8: SPT=1F000h (linea 240), SCT=1F800h, SAT=1FA00h
; Valida SPL_CUR_BOT_VY (si bot_pg==1) y SPL_CUR_TOP_SY (si HUD_TOP y top_pg==1).
; Salida: D = 0 (OK) o 1 (alguna coordenada recortada por seguridad)
; ------------------------------------------------------------------------------
SPL_CLAMP_P1:
    LD      D, 0                    ; status = 0 (OK)

    LD      A, (SPL_CUR_FLAGS)
    BIT     2, A                    ; ALLOW_P1_UNSAFE?
    RET     NZ

    ; max_safe_y = 232 (SC5/6) o 240 (SC7/8)
    LD      A, (SCRMOD)
    CP      7
    LD      E, 232
    JR      C, @SCLP_GOT_MAX
    LD      E, 240
@SCLP_GOT_MAX:
    ; 1. Comprobar zona inferior si bot_pg == 1
    LD      A, (SPL_CUR_BOT_PG)
    CP      1
    JR      NZ, @SCLP_CHK_TOP

    ; bot_height = 212 - split_y (9..204)
    LD      A, (SPL_CUR_Y)
    LD      B, A
    LD      A, 212
    SUB     B
    LD      L, A

    ; max_start = max_safe_y - bot_height (28..231, sin underflow)
    LD      A, E
    SUB     L                       ; A = max_start
    LD      HL, SPL_CUR_BOT_VY
    CP      (HL)                    ; max_start - bot_vram_y
    JR      NC, @SCLP_CHK_TOP       ; bot_vram_y <= max_start -> seguro
    LD      (HL), A                 ; Recortar SPL_CUR_BOT_VY a max_start
    LD      D, 1

@SCLP_CHK_TOP:
    ; 2. Si HUD_TOP (bit 4 = 1) y top_pg == 1, comprobar zona superior
    LD      A, (SPL_CUR_FLAGS)
    BIT     4, A
    RET     Z
    LD      A, (SPL_CUR_TOP_PG)
    CP      1
    RET     NZ

    ; max_start = max_safe_y - split_y (29..232, sin underflow)
    LD      A, (SPL_CUR_Y)
    LD      B, A
    LD      A, E
    SUB     B                       ; A = max_start
    LD      HL, SPL_CUR_TOP_SY
    CP      (HL)                    ; max_start - top_sy
    RET     NC                      ; top_sy <= max_start -> seguro
    LD      (HL), A                 ; Recortar SPL_CUR_TOP_SY a max_start
    LD      D, 1
    RET

; ------------------------------------------------------------------------------
; Helper: SPL_SYNC_P3_BLOCK (llamar siempre bajo DI)
; Traduce parametros de GAME.LIB al bloque de control residente en Pagina 3
; ------------------------------------------------------------------------------
SPL_SYNC_P3_BLOCK:
    ; Descriptores precalculados (L=low byte en pagina 0F5h, H=longitud OTIR)
    ; H.TIMI: V9958 -> 16B desde P3_TOP_REGS; V9938 -> 10B desde P3_TOP_R2
    LD      HL, 0A00H + (P3_TOP_R2 - 0F500H)
    LD      A, (VDP_IS_V9958)
    OR      A
    JR      Z, @SSP_TD_OK
    LD      HL, 1000H + (P3_TOP_REGS - 0F500H)
@SSP_TD_OK:
    LD      (P3_T_DESC), HL

    ; H.KEYI: MSX2 -> P1=R#18(2B), P2=R#2..R#7(8B); MSX2+ -> P1=R#27+R#26(4B), P2=R#25..R#7(10B)
    LD      HL, 0200H + (P3_BOT_R18 - 0F500H)
    LD      DE, 0800H + (P3_BOT_R2 - 0F500H)
    LD      A, (SCR_ACTIVE)
    OR      A
    JR      Z, @SSP_KD_OK
    LD      A, (SCR_H_MODE)
    OR      A
    JR      Z, @SSP_KD_OK
    LD      HL, 0400H + (P3_BOT_R27 - 0F500H)
    LD      DE, 0A00H + (P3_BOT_R25 - 0F500H)
@SSP_KD_OK:
    LD      (P3_P1_DESC), HL
    LD      (P3_P2_DESC), DE

    ; Disparar R#19 2 lineas antes (compensa prologo BIOS 0038h + S#1)
    LD      A, (SPL_CUR_Y)
    SUB     2
    LD      (P3_SPLIT_Y), A

    LD      A, (SPL_CUR_TOP_PG)
    CALL    SSP_MAKE_R2
    LD      (P3_TOP_R2), A

    LD      A, (SPL_CUR_TOP_SY)
    LD      (P3_TOP_R23), A

    LD      A, (SPL_CUR_BOT_PG)
    CALL    SSP_MAKE_R2
    LD      (P3_BOT_R2), A

    LD      A, (SPL_CUR_Y)
    LD      B, A
    LD      A, (SPL_CUR_BOT_VY)
    SUB     B
    LD      (P3_BOT_R23), A

    LD      A, (RG8SAV)
    LD      (P3_TOP_R8), A
    LD      (P3_BOT_R8), A
    LD      B, A
    LD      A, (SPL_CUR_FLAGS)
    BIT     0, A
    JR      Z, @SSP_R18
    LD      C, A
    LD      A, B
    OR      02H
    BIT     4, C
    JR      NZ, @SSP_R8_TOP
    LD      (P3_BOT_R8), A
    JR      @SSP_R18
@SSP_R8_TOP:
    LD      (P3_TOP_R8), A

@SSP_R18:
    LD      A, (RG18SAV)
    LD      (P3_TOP_R18), A
    LD      (P3_BOT_R18), A
    LD      A, (SPL_CUR_R18)
    LD      B, A
    LD      A, (SPL_CUR_FLAGS)
    BIT     3, A
    JR      NZ, @SSP_R18_BOTH
    BIT     4, A
    LD      A, B
    JR      NZ, @SSP_R18_BOT
    LD      (P3_TOP_R18), A
    JR      @SSP_R7
@SSP_R18_BOT:
    LD      (P3_BOT_R18), A
    JR      @SSP_R7
@SSP_R18_BOTH:
    LD      A, B
    LD      (P3_TOP_R18), A
    LD      (P3_BOT_R18), A

@SSP_R7:
    LD      A, (RG7SAV)
    LD      (P3_TOP_R7), A
    LD      (P3_BOT_R7), A
    LD      A, (SPL_CUR_FLAGS)
    BIT     1, A
    JR      Z, @SSP_V9958
    BIT     4, A
    LD      A, (SPL_CUR_BOT_BG)
    JR      NZ, @SSP_R7_TOP
    LD      (P3_BOT_R7), A
    JR      @SSP_V9958
@SSP_R7_TOP:
    LD      (P3_TOP_R7), A

@SSP_V9958:
    ; R#27, R#26, R#25: 0 en HUD (y en juego si h_mode=0); SCR_V27..25 si h_mode=1
    LD      HL, P3_TOP_R27
    LD      DE, P3_BOT_R27
    LD      B, 3
    XOR     A
@SSP_Z_LP:
    LD      (HL), A
    LD      (DE), A
    INC     HL
    INC     HL
    INC     DE
    INC     DE
    DJNZ    @SSP_Z_LP
    LD      A, (SCR_ACTIVE)
    OR      A
    RET     Z
    LD      A, (SCR_H_MODE)
    OR      A
    RET     Z
    LD      A, (SPL_CUR_FLAGS)
    BIT     4, A
    LD      DE, P3_TOP_R27
    JR      Z, @SSP_V58_CP
    LD      DE, P3_BOT_R27
@SSP_V58_CP:
    LD      HL, SCR_V27             ; Copia inversa: V27->R27, V26->R26, V25->R25
    LD      B, 3
@SSP_V58_LP:
    LD      A, (HL)
    LD      (DE), A
    DEC     HL
    INC     DE
    INC     DE
    DJNZ    @SSP_V58_LP
    RET

SPL_REG_CODES:
    DEFB    9BH, 9AH, 99H, 82H, 97H, 88H, 87H, 92H

SSP_MAKE_R2:
    RRCA
    RRCA
    RRCA
    AND     60H
    OR      1FH
    RET

; ==============================================================================
; STUB ISR RESIDENTE EN PAGINA 3 (COPIADO A P3_CODE_ORG = 0F592h)
; Split en 2 fases sin saltos (0 lineas fijas en MSX2 y MSX2+):
;   Fase 1 (HR==0 linea split_y-1): R#18 (MSX2) o R#27+R#26 (MSX2+)
;   Fase 2 (flanco HR 0->1):        [R#25 si M2+,] R#2, R#23, R#8, R#7
; ==============================================================================
SPL_HKEYI_SRC:
    LD      A, (P3_ACTIVE)
    OR      A
    JP      Z, P3_OLD_KEYI

    LD      BC, 8F00H + VDP_CTRL_PORT
    LD      A, 1
    OUT     (C), A
    OUT     (C), B                  ; R#15 = 1 (S#1)
    IN      A, (C)                  ; Lee S#1 (limpia FH)
    RRA                             ; Bit 0 (FH) -> Carry
    JR      C, @P3_IS_FH
    XOR     A
    OUT     (C), A
    OUT     (C), B                  ; R#15 = 0 antes de encadenar
    JP      P3_OLD_KEYI

@P3_IS_FH:
    LD      A, (SCRMOD)
    CP      5
    JR      C, SPL_P3_KILL

    LD      A, 2
    OUT     (C), A
    OUT     (C), B                  ; R#15 = 2 (S#2)

    ; 1. Esperar HR == 0 (display activo de linea split_y - 1)
@P3_W_HR0:
    IN      A, (VDP_CTRL_PORT)
    AND     20H
    JR      NZ, @P3_W_HR0

    ; 2. Fase 1 (antes de H-Blank): R#18 (MSX2) o R#27+R#26 (MSX2+)
    LD      HL, (P3_P1_DESC)
    LD      B, H
    LD      H, 0F5H
    OTIR

    ; Precargar Fase 2: HL = P3_BOT_R2 (MSX2) o P3_BOT_R25 (MSX2+), B = 8 o 10
    LD      HL, (P3_P2_DESC)
    LD      B, H
    LD      H, 0F5H

    ; 3. Esperar flanco HR 0 -> 1 (inicio exacto de H-Blank)
@P3_W_HR1:
    IN      A, (VDP_CTRL_PORT)
    AND     20H
    JR      Z, @P3_W_HR1

    ; 4. Fase 2 inmediata en H-Blank (0 saltos): 4 OUTI + OTIR resto
    OUTI                            ; [R#25 / R#2 ] val
    OUTI                            ; [R#25 / R#2 ] reg
    OUTI                            ; [R#2  / R#23] val
    OUTI                            ; [R#2  / R#23] reg
    OTIR                            ; Resto ([R#23,] R#8, R#7); deja B = 0

    LD      A, (RG0SAV)
    AND     0EFH
    OUT     (C), A
    LD      A, 80H                  ; R#0: IE1 = 0 hasta proximo VBlank
    OUT     (C), A

    OUT     (C), B                  ; B = 0 -> R#15 = 0
    LD      A, 8FH
    OUT     (C), A
    RET

SPL_P3_KILL:
    XOR     A
    LD      (P3_ACTIVE), A
    OUT     (C), A
    LD      A, 8FH                  ; R#15 = 0
    OUT     (C), A
    LD      HL, RG0SAV
    RES     4, (HL)                 ; IE1 = 0 en RG0SAV
    OUTI
    LD      A, 80H
    OUT     (C), A
    LD      A, (P3_T_LEN)
    BIT     4, A                    ; V9958 (16 = 10h)?
    RET     Z
    XOR     A
    OUT     (C), A
    LD      A, 99H                  ; R#25 = 0
    OUT     (C), A
    RET

SPL_HTIMI_SRC:
    LD      A, (P3_ACTIVE)
    OR      A
    JP      Z, P3_OLD_TIMI

    LD      C, VDP_CTRL_PORT
    LD      A, (SCRMOD)
    CP      5
    JR      C, @P3_KILL_TIMI

    LD      HL, (P3_T_DESC)
    LD      B, H
    LD      H, 0F5H
    OTIR

    LD      A, (P3_TOP_R23)
    LD      HL, P3_SPLIT_Y
    ADD     A, (HL)
    OUT     (C), A
    LD      A, 93H                  ; R#19
    OUT     (C), A

    LD      B, 8FH
    LD      A, 1
    OUT     (C), A
    OUT     (C), B
    IN      A, (C)                  ; Limpia FH residual
    XOR     A
    OUT     (C), A
    OUT     (C), B                  ; R#15 = 0

    LD      A, (RG0SAV)
    OR      10H
    OUT     (C), A
    LD      A, 80H                  ; R#0: re-armar IE1 = 1
    OUT     (C), A

    JP      P3_OLD_TIMI

@P3_KILL_TIMI:
    CALL    P3_KILL_AD
    JP      P3_OLD_TIMI
SPL_STUB_END:

P3_KILL_AD          EQU P3_CODE_ORG + (SPL_P3_KILL - SPL_HKEYI_SRC)
P3_HTIMI_AD         EQU P3_CODE_ORG + (SPL_HTIMI_SRC - SPL_HKEYI_SRC)


; ==============================================================================
; BLOQUE 5: INPUT + BLITTER VDP + HUD NUMERICO + TRIG/RNG + SAVE (E = 31..36)
; Convencion de entrada de handlers: DE = SCRAP (Pagina 0)
; ==============================================================================

; ==============================================================================
; E = 31 : FUNC_INPUT_READ
; Lee Joystick MSX (PSG R#14/R#15, respetando R#7) y Teclado (NEWKEY),
; devolviendo estado actual (cur%) y flanco de subida (trig% = cur & ~prev).
; Entrada (DE = SCRAP):
;   +0..+1 : mode (0=KB+Joy1 [defecto], 1=KB+Joy2, 2=solo Joy1, 3=solo Joy2)
; Salida (SCRAP):
;   +0..+1 : cur%  (b0=Arr, b1=Aba, b2=Izq, b3=Der, b4=FuegoA, b5=FuegoB,
;                   b6=Pausa[P/F1], b7=ESC)
;   +2..+3 : trig% (pulsaciones nuevas respecto a la llamada anterior)
; ==============================================================================
FUNC_INPUT_READ:
    PUSH    DE                      ; Guardar puntero SCRAP
    LD      A, (DE)
    AND     03H
    LD      B, A                    ; B = mode (b0=puerto joy, b1=sin teclado)

    ; 1. Leer Joystick desde PSG bajo DI (enforzando MSX I/O seguro en R#7)
    DI
    LD      A, 7
    OUT     (PSG_ADDR_PORT), A
    IN      A, (PSG_READ_PORT)
    AND     0BFH                    ; bit 6 = 0 (Port A entrada)
    OR      80H                     ; bit 7 = 1 (Port B salida)
    OUT     (PSG_WRITE_PORT), A

    LD      A, 15
    OUT     (PSG_ADDR_PORT), A
    IN      A, (PSG_READ_PORT)
    LD      C, A                    ; C = R#15 original (preserva LED Kana)
    AND     80H
    BIT     0, B
    JR      Z, @IR_SEL_J1
    OR      4FH                     ; Joy 2: bit6=1, pins 6/7=1, strobes=0
    JR      @IR_WR_R15
@IR_SEL_J1:
    OR      0FH                     ; Joy 1: bit6=0, pins 6/7=1, strobes=0
@IR_WR_R15:
    OUT     (PSG_WRITE_PORT), A

    LD      A, 14
    OUT     (PSG_ADDR_PORT), A
    IN      A, (PSG_READ_PORT)
    CPL
    AND     3FH                     ; Bits 0..5: Up, Down, Left, Right, A, B
    LD      E, A                    ; E = mascara acumulada

    ; Restaurar R#15 original y reactivar interrupciones
    LD      A, 15
    OUT     (PSG_ADDR_PORT), A
    LD      A, C
    OUT     (PSG_WRITE_PORT), A
    EI

    ; 2. Fusionar teclado (NEWKEY) si mode bit 1 == 0
    BIT     1, B
    JR      NZ, @IR_EDGE

    ; Escanear 11 teclas via tabla compacta (low byte FBE9h..FBEDh, mask_in, mask_out)
    PUSH    BC
    LD      HL, IR_KEY_TAB
    LD      B, 11
@IR_KLP:
    LD      A, (HL)                 ; Byte bajo de NEWKEY_ROW4..8 (E9h..EDh)
    INC     HL
    PUSH    HL
    LD      L, A
    LD      H, 0FBH                 ; HL = FBE9h..FBEDh (preserva E!)
    LD      C, (HL)                 ; C = byte NEWKEY de la fila
    POP     HL
    LD      A, (HL)                 ; Mascara de bit de tecla
    INC     HL
    AND     C                       ; 0 = tecla pulsada
    JR      NZ, @IR_KNEXT
    LD      A, (HL)                 ; Mascara de bit en salida E
    OR      E
    LD      E, A
@IR_KNEXT:
    INC     HL
    DJNZ    @IR_KLP
    POP     BC

@IR_EDGE:
    ; 3. Calcular flanco de subida independiente por puerto (INP_PREV[mode & 1])
    LD      HL, INP_PREV
    BIT     0, B
    JR      Z, @IR_P_OK
    INC     HL
@IR_P_OK:
    LD      A, (HL)                 ; A = prev
    LD      (HL), E                 ; Guardar cur como nuevo prev
    CPL                             ; A = ~prev
    AND     E                       ; A = trig = cur & ~prev

    POP     HL                      ; HL = SCRAP
    LD      (HL), E                 ; SCRAP+0..1 = cur%
    INC     HL
    LD      (HL), 0
    INC     HL
    LD      (HL), A                 ; SCRAP+2..3 = trig%
    INC     HL
    LD      (HL), 0
    RET

; ==============================================================================
; E = 32 : FUNC_VDP_BLIT
; Acceso directo al blitter V9938/V9958 en coordenadas fisicas (Y = 0..1023,
; cubriendo las 4 paginas VRAM de 128 KB). Solo activo en SCREEN 5..8.
; Entrada (DE = SCRAP):
;   +0..+1 : sx  (0..511; en op=2/3 es el color de relleno)
;   +2..+3 : sy  (0..1023)
;   +4..+5 : dx  (0..511)
;   +6..+7 : dy  (0..1023)
;   +8..+9 : w   (1..512; 0 = no ejecutar)
;  +10..+11: h   (1..1024; 0 = no ejecutar)
;  +12..+13: op  (0=HMMM opaco, 1=LMMM+TIMP col 0 transp., 2=HMMV, 3=LMMV)
; ==============================================================================
FUNC_VDP_BLIT:
    LD      A, (SCRMOD)
    CP      5
    RET     C                       ; Solo modos bitmap MSX2 (SCREEN 5..8)

    PUSH    IX
    PUSH    DE
    POP     IX

    ; Proteger contra w == 0 o h == 0 (el VDP interpretaria 512/1024)
    LD      A, (IX+8)
    OR      (IX+9)
    JP      Z, @VB_DONE
    LD      A, (IX+10)
    OR      (IX+11)
    JP      Z, @VB_DONE

    ; Validar op (0..3)
    LD      A, (IX+12)
    CP      4
    JP      NC, @VB_DONE
    LD      B, A                    ; B = op

    ; Copiar 12 bytes (sx, sy, dx, dy, w, h) de SCRAP a BLIT_SX..BLIT_NY
    EX      DE, HL                  ; HL = SCRAP
    LD      DE, BLIT_SX
    PUSH    BC
    LD      BC, 12
    LDIR
    POP     BC

    ; Resolver comando VDP (E) y color CLR R#44 (D) segun op
    LD      A, B
    OR      A
    JR      Z, @VB_OP_HMMM
    DEC     A
    JR      Z, @VB_OP_LMMM
    DEC     A
    JR      Z, @VB_OP_HMMV

    ; op = 3: LMMV (relleno 1 px exacto, color logico directo)
    LD      D, (IX+0)
    LD      E, VDP_CMD_LMMV
    JR      @VB_EXEC

@VB_OP_HMMM:
    LD      D, 0
    LD      E, VDP_CMD_HMMM
    JR      @VB_EXEC

@VB_OP_LMMM:
    LD      D, 0
    LD      E, VDP_CMD_LMMM_TIMP
    JR      @VB_EXEC

@VB_OP_HMMV:
    ; op = 2: HMMV (relleno rapido alineado; auto-empaqueta color 0..15 en SC5/7)
    LD      A, (IX+0)
    LD      C, A
    LD      A, (SCRMOD)
    CP      8
    JR      Z, @VB_HMMV_OK          ; SC8: 8bpp directo
    CP      6
    JR      Z, @VB_HMMV_SC6         ; SC6: 2bpp
    ; SC5 / SC7 (4bpp): si color < 16, empaquetar (c << 4) | c
    LD      A, C
    CP      16
    JR      NC, @VB_HMMV_OK
    RLCA
    RLCA
    RLCA
    RLCA
    OR      C
    LD      C, A
    JR      @VB_HMMV_OK
@VB_HMMV_SC6:
    ; SC6 (2bpp): si color < 4, replicar 4 pixeles (c * 55h)
    LD      A, C
    CP      4
    JR      NC, @VB_HMMV_OK
    LD      B, A
    ADD     A, A
    ADD     A, A
    OR      B                       ; 2 pixeles (bits 3..0)
    LD      B, A
    RLCA
    RLCA
    RLCA
    RLCA
    OR      B                       ; 4 pixeles (bits 7..0)
    LD      C, A
@VB_HMMV_OK:
    LD      D, C
    LD      E, VDP_CMD_HMMV

@VB_EXEC:
    CALL    VDP_EXEC_CMD_12

@VB_DONE:
    POP     IX
    RET

; ==============================================================================
; E = 33 : FUNC_HUD_NUM
; Convierte un entero sin signo (0..65535) a decimal y lo estampa en el HUD
; usando tiles 8x8 (base_tile..base_tile+9) via HMMM (SC5..8) o Name Table (SC2/4).
; Preserva MAP_DEST_PG y MAP_TILE_SZ.
; Entrada (DE = SCRAP):
;   +0..+1 : val       (0..65535)
;   +2..+3 : tx        (columna destino en tiles 8x8)
;   +4..+5 : ty        (fila destino en tiles 8x8: 0..31 en SC5..8, 0..23 en SC2/4)
;   +6..+7 : digits    (1..5; 0 => 5)
;   +8..+9 : base_tile (tile ID del digito '0', ej. 48 en SC2/4)
;  +10..+11: dst_pg    (pagina VRAM destino en SC5..8: 0..3)
; ==============================================================================
FUNC_HUD_NUM:
    LD      A, (SCRMOD)
    CP      2
    RET     C

    PUSH    IX
    PUSH    DE
    POP     IX

    ; Extraer parametros a variables locales para liberar registros
    LD      L, (IX+0)
    LD      H, (IX+1)               ; HL = val (0..65535)
    LD      A, (IX+2)
    LD      (HUD_TX), A
    LD      A, (IX+4)
    LD      (HUD_TY), A
    LD      A, (IX+6)
    OR      A
    JR      NZ, @HN_D_NZ
    LD      A, 5
@HN_D_NZ:
    CP      6
    JR      C, @HN_D_OK
    LD      A, 5
@HN_D_OK:
    LD      (HUD_DIG), A
    LD      A, (IX+8)
    LD      (HUD_BASE), A
    LD      A, (IX+10)
    AND     03H
    LD      (HUD_PG), A

    ; Convertir HL (0..65535) a 5 digitos decimales en HUD_DIGITS[0..4]
    LD      IX, HUD_POW10
    LD      DE, HUD_DIGITS
    LD      B, 5
@HN_POW_LP:
    PUSH    BC
    LD      C, (IX+0)
    LD      B, (IX+1)               ; BC = potencia de 10
    INC     IX
    INC     IX
    XOR     A
@HN_SUB_LP:
    OR      A
    SBC     HL, BC
    JR      C, @HN_SUB_DONE
    INC     A
    JR      @HN_SUB_LP
@HN_SUB_DONE:
    ADD     HL, BC                  ; Restaurar resto
    LD      (DE), A
    INC     DE
    POP     BC
    DJNZ    @HN_POW_LP

    ; HL = HUD_DIGITS + (5 - HUD_DIG)
    LD      A, (HUD_DIG)
    LD      B, A                    ; B = numero de digitos a pintar (1..5)
    LD      A, 5
    SUB     B
    LD      E, A
    LD      D, 0
    LD      HL, HUD_DIGITS
    ADD     HL, DE

    LD      A, (SCRMOD)
    CP      5
    JR      NC, @HN_BITMAP

    ; --- Modo Tile Nativo (SCREEN 2 / SCREEN 4): Name Table 1800h ---
    LD      A, (HUD_TY)
    CP      24
    JP      NC, @HN_DONE
    PUSH    HL                      ; Guardar puntero a primer digito
    PUSH    BC                      ; Guardar B = digits
    LD      E, A
    LD      A, (HUD_TX)
    CALL    CALC_NT_ADDR            ; HL = 1800h + ty*32 + (tx&1Fh), E = tx&1Fh

    ; Limitar para no cruzar fin de fila (32 - tx)
    LD      A, 32
    SUB     E
    POP     BC                      ; B = digits
    CP      B
    JR      NC, @HN_NT_OK
    LD      B, A
@HN_NT_OK:
    LD      A, B
    OR      A
    JR      Z, @HN_NT_SKIP

    DI
    CALL    VDP_SET_VRAM_WR
    POP     HL                      ; HL = puntero digitos
    LD      A, (HUD_BASE)
    LD      D, A
@HN_NT_LP:
    LD      A, (HL)                 ;  7 T
    ADD     A, D                    ;  4 T
    OUT     (VDP_DATA_PORT), A      ; 11 T
    INC     HL                      ;  6 T
    NOP                             ;  4 T
    DJNZ    @HN_NT_LP               ; 13 T -> 45 T-states entre escrituras
    EI
    JR      @HN_DONE

@HN_NT_SKIP:
    POP     HL
    JR      @HN_DONE

@HN_BITMAP:
    ; --- Modo Bitmap MSX2 (SCREEN 5..8): HMMM 8x8 desde MAP_ATLAS_PG a HUD_PG ---
    LD      A, (MAP_DEST_PG)
    LD      D, A
    LD      A, (MAP_TILE_SZ)
    LD      E, A
    PUSH    DE                      ; Preservar MAP_DEST_PG (D) y MAP_TILE_SZ (E)

    LD      A, (HUD_PG)
    LD      (MAP_DEST_PG), A
    XOR     A
    LD      (MAP_TILE_SZ), A        ; Digitos siempre 8x8
    LD      DE, 8
    LD      (BLIT_NX), DE
    LD      (BLIT_NY), DE

@HN_BM_LP:
    PUSH    BC
    PUSH    HL
    LD      A, (HUD_BASE)
    ADD     A, (HL)                 ; A = tile_id del digito
    LD      C, A
    LD      A, (HUD_TX)
    LD      D, A
    INC     A
    LD      (HUD_TX), A
    LD      A, (HUD_TY)
    LD      E, A
    LD      A, C
    CALL    BLIT_SINGLE_TILE_HMMM
    POP     HL
    POP     BC
    INC     HL
    DJNZ    @HN_BM_LP

    POP     DE                      ; Restaurar MAP_DEST_PG y MAP_TILE_SZ
    LD      A, D
    LD      (MAP_DEST_PG), A
    LD      A, E
    LD      (MAP_TILE_SZ), A

@HN_DONE:
    POP     IX
    RET

; ==============================================================================
; E = 34 : FUNC_TRIG_LUT
; Devuelve seno y coseno enteros (-127..+127, 16 bits con signo) para angulo 0..255.
; Entrada (DE = SCRAP): +0..+1 : angle (0..255 = 0..360 grados)
; Salida  (SCRAP):      +0..+1 : sin%, +2..+3 : cos%
; ==============================================================================
FUNC_TRIG_LUT:
    PUSH    DE                      ; Guardar puntero SCRAP
    LD      A, (DE)                 ; A = angle (0..255)
    PUSH    AF
    CALL    TRIG_CALC_SIN           ; HL = sin(angle) en 16 bits con signo
    POP     AF
    PUSH    HL                      ; Guardar sin%
    ADD     A, 64                   ; cos(a) = sin(a + 64)
    CALL    TRIG_CALC_SIN           ; HL = cos(angle)
    EX      DE, HL                  ; DE = cos%
    POP     BC                      ; BC = sin%
    POP     HL                      ; HL = SCRAP
    LD      (HL), C
    INC     HL
    LD      (HL), B
    INC     HL
    LD      (HL), E
    INC     HL
    LD      (HL), D
    RET

; Helper TRIG_CALC_SIN: A = angulo (0..255) -> HL = entero 16 bits (-127..+127)
TRIG_CALC_SIN:
    LD      C, A                    ; Guardar bit 7 (signo: 128..255 negativo)
    AND     7FH                     ; Cuadrante en [0..127]
    CP      64
    JR      C, @TCS_IDX_OK
    LD      B, A
    LD      A, 128
    SUB     B                       ; 128 - q (64..1)
@TCS_IDX_OK:
    LD      E, A
    LD      D, 0
    LD      HL, SIN_QTR_LUT
    ADD     HL, DE
    LD      A, (HL)                 ; Magnitud 0..127
    BIT     7, C
    JR      Z, @TCS_SIGNEXT
    NEG                             ; Negar si angulo en 128..255
@TCS_SIGNEXT:
    LD      L, A
    RLA                             ; Bit 7 (signo) -> Carry
    SBC     A, A                    ; 00h si >= 0, FFh si < 0
    LD      H, A
    RET

; ==============================================================================
; E = 35 : FUNC_RND16
; Generador pseudoaleatorio Xorshift16 (shifts 7, 9, 8; periodo exacto 65535).
; Entrada (DE = SCRAP): +0..+1 : seed (0 = continuar secuencia, != 0 = nueva semilla)
; Salida  (SCRAP):      +0..+1 : val% (1..65535)
; ==============================================================================
FUNC_RND16:
    PUSH    DE                      ; Guardar puntero SCRAP
    EX      DE, HL
    LD      E, (HL)
    INC     HL
    LD      D, (HL)                 ; DE = seed
    LD      A, D
    OR      E
    JR      NZ, @RND_USE_SEED
    LD      HL, (RNG_SEED)
    LD      A, H
    OR      L
    JR      NZ, @RND_STEP
    LD      HL, 0ACE1H              ; Semilla segura por defecto (nunca 0)
    JR      @RND_STEP
@RND_USE_SEED:
    EX      DE, HL                  ; HL = nueva semilla != 0
@RND_STEP:
    ; Xorshift16(7, 9, 8): x ^= x<<7; x ^= x>>9; x ^= x<<8
    LD      A, H
    RRA                             ; H.0 -> Carry
    LD      A, L
    RRA                             ; Carry(H.0)->A.7, L.7..1->A.6..0, L.0->Carry
    XOR     H
    LD      H, A
    LD      A, 0                    ; Preservar Carry (L.0)!
    RRA                             ; L.0 -> A.7
    XOR     L
    LD      L, A                    ; HL ^= (HL << 7)
    LD      A, H
    SRL     A
    XOR     L
    LD      L, A                    ; HL ^= (HL >> 9); A = nuevo L
    XOR     H
    LD      H, A                    ; HL ^= (HL << 8)
    LD      (RNG_SEED), HL

    EX      DE, HL                  ; DE = val%
    POP     HL                      ; HL = SCRAP
    LD      (HL), E
    INC     HL
    LD      (HL), D
    RET

; ==============================================================================
; E = 36 : FUNC_DISK_SAVE_MEM
; Crea/sobrescribe un archivo en disco MSX-DOS 2 y vuelca `length` bytes desde
; `src_addr` (0 = INTERNAL_MAP_BUF en P1) usando DMA_BUF (0080h) como puente.
; Entrada (DE = SCRAP):
;   +0..+1 : name_addr (0 = usar DMA_BUF en 0080h, ej. $&80 = "SAVE.DAT")
;   +2..+3 : src_addr  (0 = INTERNAL_MAP_BUF, o direccion en P0/P1/P2/P3)
;   +4..+5 : length    (bytes a escribir, 0..65535)
; Salida (SCRAP):
;   +0..+1 : err%           (0 = OK, != 0 = error MSX-DOS 2)
;   +2..+3 : bytes_written% (bytes realmente escritos)
; ==============================================================================
FUNC_DISK_SAVE_MEM:
    PUSH    DE                      ; Guardar puntero SCRAP
    EX      DE, HL
    LD      E, (HL)
    INC     HL
    LD      D, (HL)                 ; DE = name_addr
    INC     HL
    LD      C, (HL)
    INC     HL
    LD      B, (HL)                 ; BC = src_addr
    LD      A, B
    OR      C
    JR      NZ, @DSM_SRC_OK
    LD      BC, INTERNAL_MAP_BUF
@DSM_SRC_OK:
    LD      (DK_DST_PTR), BC
    INC     HL
    LD      C, (HL)
    INC     HL
    LD      B, (HL)                 ; BC = length
    LD      (DK_REM_LEN), BC

    LD      HL, 0
    LD      (DK_TOTAL), HL

    ; 1. Crear archivo (convirtiendo CR -> 0 en DMA_BUF)
    CALL    DISK_CREATE_PATH        ; Carry=1 si error (A=err); Carry=0 -> DK_HANDLE
    JR      C, @DSM_ERR

@DSM_LP:
    LD      HL, (DK_REM_LEN)
    LD      A, H
    OR      L
    JR      Z, @DSM_OK
    LD      DE, 128
    OR      A
    SBC     HL, DE
    JR      C, @DSM_LAST
    LD      (DK_REM_LEN), HL
    LD      BC, 128
    JR      @DSM_CPY
@DSM_LAST:
    ADD     HL, DE                  ; HL = restante (1..127)
    LD      B, H
    LD      C, L
    LD      DE, 0
    LD      (DK_REM_LEN), DE
@DSM_CPY:
    ; Copiar BC bytes de DK_DST_PTR (seguro P1!) a DMA_BUF (0080h, P0)
    PUSH    BC                      ; Guardar longitud del bloque
    LD      HL, (DK_DST_PTR)
    LD      DE, DMA_BUF
    LDIR
    LD      (DK_DST_PTR), HL
    POP     HL                      ; HL = bytes a escribir (1..128)

    LD      A, (DK_HANDLE)
    LD      B, A
    LD      DE, DMA_BUF
    LD      C, DOS_WRITE
    CALL    BDOS_SAFE               ; A = error, HL = bytes escritos
    OR      A
    JR      NZ, @DSM_ERR_CL
    LD      DE, (DK_TOTAL)
    ADD     HL, DE
    LD      (DK_TOTAL), HL
    JR      @DSM_LP

@DSM_OK:
    CALL    DISK_CLOSE_HANDLE
    XOR     A
    JR      @DSM_ERR

@DSM_ERR_CL:
    PUSH    AF
    CALL    DISK_CLOSE_HANDLE
    POP     AF
@DSM_ERR:
    LD      DE, (DK_TOTAL)
    POP     HL
    JP      DK_RET_4B

; Tabla de potencias de 10 (HUD_NUM) y cuarto de onda seno 0..64 -> 0..127 (TRIG_LUT)
IR_KEY_TAB:
    ; (low_byte_NEWKEY, key_bit_mask, out_bit_mask) -> FBE9h..FBEDh
    DEFB    0EDH, 20H, 01H          ; Row8 (FBEDh) b5: UP
    DEFB    0EDH, 40H, 02H          ; Row8 (FBEDh) b6: DOWN
    DEFB    0EDH, 10H, 04H          ; Row8 (FBEDh) b4: LEFT
    DEFB    0EDH, 80H, 08H          ; Row8 (FBEDh) b7: RIGHT
    DEFB    0EDH, 01H, 10H          ; Row8 (FBEDh) b0: SPACE (FIRE A)
    DEFB    0EAH, 80H, 10H          ; Row5 (FBEAh) b7: Z     (FIRE A)
    DEFB    0EAH, 20H, 20H          ; Row5 (FBEAh) b5: X     (FIRE B)
    DEFB    0EBH, 04H, 20H          ; Row6 (FBEBh) b2: GRAPH (FIRE B)
    DEFB    0EBH, 20H, 40H          ; Row6 (FBEBh) b5: F1    (PAUSE)
    DEFB    0E9H, 20H, 40H          ; Row4 (FBE9h) b5: P     (PAUSE)
    DEFB    0ECH, 04H, 80H          ; Row7 (FBECh) b2: ESC

HUD_POW10:
    DEFW    10000, 1000, 100, 10, 1

SIN_QTR_LUT:
    DEFB      0,   3,   6,   9,  12,  16,  19,  22
    DEFB     25,  28,  31,  34,  37,  40,  43,  46
    DEFB     49,  51,  54,  57,  60,  63,  65,  68
    DEFB     71,  73,  76,  78,  81,  83,  85,  88
    DEFB     90,  92,  94,  96,  98, 100, 102, 104
    DEFB    106, 107, 109, 111, 112, 113, 115, 116
    DEFB    117, 118, 120, 121, 122, 122, 123, 124
    DEFB    125, 125, 126, 126, 126, 127, 127, 127
    DEFB    127


; ==============================================================================
; BLOQUE 5B (v1.60): MOTOR UNIFICADO 3 SCROLLS (Y R#23 + X MSX2 PRE-BLIT / MSX2+)
; ==============================================================================

; DETECT_VDP_V9958: Lee S#1 bits 5..1 (ID=2 -> V9958) bajo DI y restaura R#15=0
; VDP_READ_S1_RST (llamar bajo DI): Lee S#1 -> B, limpia FH y restaura R#15 = 0
VDP_WR_REG_AB:
    OUT     (C), A
    OUT     (C), B
    RET

VDP_READ_S1_RST:
    LD      A, 1
    OUT     (VDP_CTRL_PORT), A
    LD      A, 8FH
    OUT     (VDP_CTRL_PORT), A
    IN      A, (VDP_CTRL_PORT)      ; Puerto inmediato: solo A es valido en Z80
    LD      B, A
    XOR     A
    OUT     (VDP_CTRL_PORT), A
    LD      A, 8FH
    OUT     (VDP_CTRL_PORT), A
    RET

; DETECT_VDP_V9958: Lee S#1 bits 5..1 (ID=2 -> V9958) bajo DI y restaura R#15=0
DETECT_VDP_V9958:
    DI
    CALL    VDP_READ_S1_RST
    EI
    LD      A, B
    AND     3EH
    CP      04H                     ; ID == 2 (00010b) -> V9958
    LD      A, 0
    JR      NZ, @DVV_ST
    INC     A
@DVV_ST:
    LD      (VDP_IS_V9958), A
    RET

; ==============================================================================
; E = 37 : FUNC_SCROLL_INIT
; Args: page_a, page_b, view_rows, cam_x, cam_y [, h_mode (0=MSX2,1=M2+ auto,2=M2+)]
; Ret:  TO cam_x%, cam_y%, active_h_mode%
; ==============================================================================
FUNC_SCROLL_INIT:
    LD      A, (SCRMOD)
    CP      2
    RET     C

    PUSH    IX
    PUSH    DE
    POP     IX

    ; 1. Resolver h_mode efectivo (0 = MSX2, 1 = MSX2+ V9958)
    CP      5
    JR      C, @SI_M0
    LD      A, (IX+10)
    OR      A
    JR      Z, @SI_M0
    CP      2
    JR      Z, @SI_M2P
    LD      A, (VDP_IS_V9958)
    OR      A
    JR      Z, @SI_M0
@SI_M2P:
    LD      A, 1
    JR      @SI_MOK
@SI_M0:
    XOR     A
@SI_MOK:
    LD      (SCR_H_MODE), A

    ; 2. Configurar paginas VRAM
    LD      A, (SCRMOD)
    CP      7
    LD      C, 03H
    JR      C, @SI_PGM
    LD      C, 01H
@SI_PGM:
    LD      A, (SCR_H_MODE)
    OR      A
    JR      NZ, @SI_PG_M2P

    LD      A, (IX+0)
    AND     C
    LD      (SCR_VIS_PG), A
    LD      A, (IX+2)
    AND     C
    LD      (SCR_BAK_PG), A
    JR      @SI_ROWS_INIT

@SI_PG_M2P:
    ; V9958 SP2=1: par contiguo (P0+P1 o P2+P3), R#2 bit 5 debe valer 1 (vis=pg_a+1)
    LD      A, (SCRMOD)
    CP      7
    JR      NC, @SI_M2P_01
    LD      A, (IX+0)
    AND     02H                     ; 0 -> P0+P1, 2 -> P2+P3
    JR      @SI_M2P_SET
@SI_M2P_01:
    XOR     A
@SI_M2P_SET:
    LD      (SCR_PG_A), A
    INC     A                       ; 1 (R#2=3Fh) o 3 (R#2=7Fh)
    LD      (SCR_VIS_PG), A
    LD      (SCR_BAK_PG), A

@SI_ROWS_INIT:
    LD      A, (SCRMOD)
    CP      5
    LD      B, 24
    JR      C, @SI_MAXR
    LD      B, 26
@SI_MAXR:
    LD      A, (IX+4)
    OR      A
    JR      NZ, @SI_RNZ
    LD      A, B
@SI_RNZ:
    CP      B
    JR      C, @SI_ROK
    LD      A, B
@SI_ROK:
    LD      (SCR_ROWS), A

    ; SCR_DRAW_ROWS = min(SCR_ROWS + 1, MAP_H) en SC5..8 para borde inferior suave
    LD      B, A
    LD      A, (SCRMOD)
    CP      5
    JR      C, @SI_DR_OK
    INC     B
    LD      HL, (MAP_H)
    LD      A, H
    OR      A
    JR      NZ, @SI_DR_OK
    LD      A, L
    CP      B
    JR      NC, @SI_DR_OK
    LD      B, A
@SI_DR_OK:
    LD      A, B
    LD      (SCR_DRAW_ROWS), A

    CALL    IS_WIDE_MODE
    LD      A, 32
    JR      NZ, @SI_COLS
    LD      A, 64
@SI_COLS:
    LD      (SCR_COLS), A

    ; Limites maximos en pixeles (en MSX2+ con MSK=1 hay SCR_COLS-1 visibles)
    LD      HL, (MAP_W)
    LD      A, (SCR_COLS)
    LD      B, A
    LD      A, (SCR_H_MODE)
    OR      A
    JR      Z, @SI_MX_GO
    DEC     B
@SI_MX_GO:
    LD      A, B
    CALL    SCR_CALC_MAX_PX
    LD      (SCR_MAX_X), HL

    LD      HL, (MAP_H)
    LD      A, (SCR_ROWS)
    CALL    SCR_CALC_MAX_PX
    LD      (SCR_MAX_Y), HL

    ; Leer cam_x/cam_y, inicializar SCR_PREV_X y limpiar cola pre-blit
    PUSH    IX
    POP     HL
    LD      DE, 6
    ADD     HL, DE
    CALL    SCR_LOAD_CAM_HL
    LD      HL, (SCR_CAM_X)
    LD      (SCR_PREV_X), HL
    CALL    SCR_SHR3_HL
    LD      (SCR_TX), HL
    LD      HL, (SCR_CAM_Y)
    CALL    SCR_SHR3_HL
    LD      (SCR_TY), HL

    XOR     A
    LD      (SCR_PREP_DIR), A
    LD      (SCR_PREP_ROW), A

    ; Pintar vista inicial
    LD      A, (SCR_H_MODE)
    OR      A
    JR      NZ, @SI_PAINT_M2P
    CALL    SCR_PAINT_VIS_FULL
    JR      @SI_FINISH
@SI_PAINT_M2P:
    CALL    SCR_M2P_PAINT_FULL

@SI_FINISH:
    LD      A, 1
    LD      (SCR_ACTIVE), A
    CALL    SCR_APPLY_HW

    CALL    SCR_STORE_CAM_RET
    LD      A, (SCR_H_MODE)
    LD      (IX+4), A
    LD      (IX+5), 0
    POP     IX
    RET

; ==============================================================================
; E = 38 : FUNC_SCROLL_SET
; Args: cam_x, cam_y -> Ret: TO cam_x%, cam_y%
; ==============================================================================
FUNC_SCROLL_SET:
    LD      A, (SCR_ACTIVE)
    OR      A
    RET     Z

    PUSH    IX
    PUSH    DE
    POP     IX

    PUSH    IX
    POP     HL
    CALL    SCR_LOAD_CAM_HL

    LD      HL, (SCR_CAM_X)
    CALL    SCR_SHR3_HL
    LD      (SCR_NEW_TX), HL
    LD      HL, (SCR_CAM_Y)
    CALL    SCR_SHR3_HL
    LD      (SCR_NEW_TY), HL

    ; SCREEN 2 / 4: Name Table directa
    LD      A, (SCRMOD)
    CP      5
    JR      NC, @SS_BITMAP

    LD      HL, (SCR_NEW_TX)
    LD      DE, (SCR_TX)
    OR      A
    SBC     HL, DE
    JR      NZ, @SS_T_REDRAW
    LD      HL, (SCR_NEW_TY)
    LD      DE, (SCR_TY)
    OR      A
    SBC     HL, DE
    JP      Z, @SS_APPLY_RET
@SS_T_REDRAW:
    LD      HL, (SCR_NEW_TX)
    LD      (SCR_TX), HL
    LD      HL, (SCR_NEW_TY)
    LD      (SCR_TY), HL
    CALL    SCR_PAINT_VIS_FULL
    JP      @SS_APPLY_RET

@SS_BITMAP:
    LD      A, (SCR_H_MODE)
    OR      A
    JP      NZ, @SS_M2P_BITMAP

    ; ==========================================================================
    ; RAMA MSX2 (h_mode = 0): Vertical R#23 + Horizontal R#18 con PRE-BLIT
    ; ==========================================================================
    LD      HL, (SCR_NEW_TY)
    LD      DE, (SCR_TY)
    CALL    SCR_DELTA_STEP
    JR      Z, @SS_STEP_X

    ; Cambio en Y: invalidar cualquier pre-blit horizontal en curso
    PUSH    AF
    XOR     A
    LD      (SCR_PREP_DIR), A
    LD      (SCR_PREP_ROW), A
    POP     AF
    CP      3
    JR      Z, @SS_Y_FULL

    LD      HL, (SCR_NEW_TY)
    LD      (SCR_TY), HL
    DEC     A
    JR      NZ, @SS_Y_ROW_OK        ; delta == -1 -> fila superior = SCR_NEW_TY
    LD      A, (SCR_ROWS)
    LD      E, A
    LD      D, 0
    ADD     HL, DE                  ; delta == +1 -> fila extra = SCR_NEW_TY + SCR_ROWS
@SS_Y_ROW_OK:
    EX      DE, HL
    LD      HL, (MAP_H)
    OR      A
    SBC     HL, DE
    JR      C, @SS_STEP_X
    JR      Z, @SS_STEP_X
    EX      DE, HL                  ; HL = map_ty valido
    LD      A, (SCR_VIS_PG)
    LD      B, A
    LD      DE, (SCR_TX)
    LD      C, 1
    CALL    SCR_BLIT_H_STRIP
    JR      @SS_STEP_X

@SS_Y_FULL:
    LD      HL, (SCR_NEW_TY)
    LD      (SCR_TY), HL
    CALL    SCR_PAINT_VIS_FULL

@SS_STEP_X:
    ; Calcular delta en pixeles dx = SCR_CAM_X - SCR_PREV_X
    LD      HL, (SCR_CAM_X)
    LD      DE, (SCR_PREV_X)
    LD      (SCR_PREV_X), HL
    OR      A
    SBC     HL, DE                  ; HL = dx con signo
    LD      (SCR_DX_PX), HL

    LD      HL, (SCR_NEW_TX)
    LD      DE, (SCR_TX)
    CALL    SCR_DELTA_STEP
    JR      Z, @SS_PREBLIT          ; Mismo tile -> adelantar franja en bak_pg!
    CP      3
    JP      Z, @SS_X_FULL

    ; Cruce de tile (+1 o -1): terminar filas restantes de bak_pg y conmutar
    LD      B, A                    ; B = 1 (der) o 2 (izq)
    LD      A, (SCR_PREP_DIR)
    CP      B
    JR      Z, @SS_FIN_PREP
    LD      A, B
    LD      (SCR_PREP_DIR), A
    XOR     A
    LD      (SCR_PREP_ROW), A
@SS_FIN_PREP:
    LD      A, 32                   ; Terminar todas las filas restantes (0 si ya acabo!)
    CALL    SCR_PREP_SLICE

    LD      HL, (SCR_NEW_TX)
    LD      (SCR_TX), HL
    CALL    WAIT_VDP_READY          ; Garantizar ultimo tile listo antes del swap

    CALL    SCR_SWAP_VIS_BAK
    JP      @SS_APPLY_RET

@SS_PREBLIT:
    ; Adelantar 4 filas (|dx|<=1) o 6 filas (|dx|>=2) en SCR_BAK_PG
    LD      HL, (SCR_DX_PX)
    LD      A, H
    OR      L
    JR      Z, @SS_PB_IDLE
    BIT     7, H
    JR      NZ, @SS_PB_LEFT

    ; Moviendo a la derecha (dx > 0): cam_x < SCR_MAX_X garantizado aqui
    LD      A, L
    CP      2
    LD      C, 4
    JR      C, @SS_PB_R1
    LD      C, 6
@SS_PB_R1:
    LD      B, 1
    JR      @SS_PB_GO

@SS_PB_LEFT:
    ; Moviendo a la izquierda (dx < 0): no preparar si SCR_TX == 0
    LD      A, L
    NEG
    CP      2
    LD      C, 4
    JR      C, @SS_PB_LCHK
    LD      C, 6
@SS_PB_LCHK:
    LD      HL, (SCR_TX)
    LD      A, H
    OR      L
    JP      Z, @SS_APPLY_RET
    LD      B, 2
    JR      @SS_PB_GO

@SS_PB_IDLE:
    LD      A, (SCR_PREP_DIR)
    OR      A
    JP      Z, @SS_APPLY_RET
    LD      B, A
    LD      C, 4

@SS_PB_GO:
    LD      A, (SCR_PREP_DIR)
    CP      B
    JR      Z, @SS_PB_RUN
    LD      A, B
    LD      (SCR_PREP_DIR), A
    XOR     A
    LD      (SCR_PREP_ROW), A
@SS_PB_RUN:
    LD      A, C                    ; Filas por cuadro (4 o 6)
    CALL    SCR_PREP_SLICE
    JP      @SS_APPLY_RET

@SS_X_FULL:
    LD      HL, (SCR_NEW_TX)
    LD      (SCR_TX), HL
    XOR     A
    LD      (SCR_PREP_DIR), A
    LD      (SCR_PREP_ROW), A
    LD      A, (SCR_BAK_PG)
    LD      B, A
    LD      DE, (SCR_NEW_TX)
    LD      HL, (SCR_TY)
    LD      A, (SCR_DRAW_ROWS)
    LD      C, A
    CALL    SCR_BLIT_VIEW_FULL
    CALL    WAIT_VDP_READY
    CALL    SCR_SWAP_VIS_BAK
    JP      @SS_APPLY_RET

    ; ==========================================================================
    ; RAMA MSX2+ V9958 (h_mode = 1): Toro de 2 paginas contiguas (R#25..27)
    ; ==========================================================================
@SS_M2P_BITMAP:
    LD      HL, (SCR_NEW_TY)
    LD      DE, (SCR_TY)
    CALL    SCR_DELTA_STEP
    JR      Z, @SM2P_STEP_X
    CP      3
    JP      Z, @SM2P_FULL_BOTH

    LD      HL, (SCR_NEW_TY)
    LD      (SCR_TY), HL
    DEC     A
    JR      NZ, @SM2P_Y_OK
    LD      A, (SCR_ROWS)
    LD      E, A
    LD      D, 0
    ADD     HL, DE                  ; Fila extra inferior = SCR_NEW_TY + SCR_ROWS
@SM2P_Y_OK:
    CALL    SCR_M2P_BLIT_ROW_AT

@SM2P_STEP_X:
    LD      HL, (SCR_NEW_TX)
    LD      DE, (SCR_TX)
    CALL    SCR_DELTA_STEP
    JP      Z, @SS_APPLY_RET
    CP      3
    JP      Z, @SM2P_FULL_BOTH

    LD      HL, (SCR_NEW_TX)
    LD      (SCR_TX), HL
    DEC     A
    JR      NZ, @SM2P_XM1

    ; delta_tx = +1: columna entrante derecha = new_tx + SCR_COLS + 1
    LD      A, (SCR_COLS)
    INC     A
    LD      E, A
    LD      D, 0
    ADD     HL, DE
    EX      DE, HL
    CALL    SCR_M2P_BLIT_COL_AT
    JP      @SS_APPLY_RET

@SM2P_XM1:
    DEC     HL                      ; delta_tx = -1: pre-pintar new_tx - 1 bajo MSK
    EX      DE, HL
    CALL    SCR_M2P_BLIT_COL_AT
    JP      @SS_APPLY_RET

@SM2P_FULL_BOTH:
    LD      HL, (SCR_NEW_TY)
    LD      (SCR_TY), HL
    LD      HL, (SCR_NEW_TX)
    LD      (SCR_TX), HL
    CALL    SCR_M2P_PAINT_FULL

@SS_APPLY_RET:
    CALL    SCR_APPLY_HW
    CALL    SCR_STORE_CAM_RET
    POP     IX
    RET

; ------------------------------------------------------------------------------
; Helpers del motor de scroll 2D
; ------------------------------------------------------------------------------

; SCR_DELTA_STEP: HL = new, DE = old -> A = 0 (Z=1), 1 (+1, Z=0), 2 (-1, Z=0), 3 (salto, Z=0)
SCR_DELTA_STEP:
    OR      A
    SBC     HL, DE
    LD      A, 0
    RET     Z
    LD      A, H
    OR      A
    JR      NZ, @SDS_NEG
    LD      A, L
    CP      1
    LD      A, 1
    JR      Z, @SDS_NZ
    JR      @SDS_BIG
@SDS_NEG:
    INC     H
    JR      NZ, @SDS_BIG
    LD      A, L
    INC     A
    LD      A, 2
    JR      Z, @SDS_NZ
@SDS_BIG:
    LD      A, 3
@SDS_NZ:
    OR      A                       ; Garantiza Z = 0 para A = 1, 2 o 3
    RET

SCR_CALC_MAX_PX:
    LD      E, A
    LD      D, 0
    OR      A
    SBC     HL, DE
    JR      NC, @SCMP_POS
    LD      HL, 0
@SCMP_POS:
    ADD     HL, HL
    ADD     HL, HL
    ADD     HL, HL
    RET

SCR_LOAD_CAM_HL:
    LD      E, (HL)
    INC     HL
    LD      D, (HL)
    INC     HL
    PUSH    HL
    EX      DE, HL
    LD      DE, (SCR_MAX_X)
    CALL    SCR_CLAMP_U16
    LD      (SCR_CAM_X), HL
    POP     HL
    LD      E, (HL)
    INC     HL
    LD      D, (HL)
    EX      DE, HL
    LD      DE, (SCR_MAX_Y)
    CALL    SCR_CLAMP_U16
    LD      (SCR_CAM_Y), HL
    RET

SCR_SWAP_VIS_BAK:
    LD      A, (SCR_VIS_PG)
    LD      B, A
    LD      A, (SCR_BAK_PG)
    LD      (SCR_VIS_PG), A
    LD      A, B
    LD      (SCR_BAK_PG), A
    XOR     A
    LD      (SCR_PREP_DIR), A
    LD      (SCR_PREP_ROW), A
    RET

SCR_STORE_CAM_RET:
    LD      HL, (SCR_CAM_X)
    LD      (IX+0), L
    LD      (IX+1), H
    LD      HL, (SCR_CAM_Y)
    LD      (IX+2), L
    LD      (IX+3), H
    RET

SCR_PAINT_VIS_FULL:
    LD      A, (SCR_VIS_PG)
    LD      B, A
    LD      DE, (SCR_TX)
    LD      HL, (SCR_TY)
    LD      A, (SCR_DRAW_ROWS)
    LD      C, A
    JP      SCR_BLIT_VIEW_FULL

; SCR_PREP_SLICE: Prepara hasta A filas (HMMM +-8px + borde) en SCR_BAK_PG
SCR_PREP_SLICE:
    LD      B, A                    ; B = max_rows
    LD      A, (SCR_PREP_ROW)
    LD      C, A                    ; C = start_row
    LD      A, (SCR_DRAW_ROWS)
    SUB     C                       ; A = restantes
    RET     Z
    RET     C
    CP      B
    JR      C, @SPS_COK
    LD      A, B
@SPS_COK:
    LD      B, A                    ; B = count (1..27), C = start_row
    PUSH    BC

    LD      HL, 0
    LD      DE, 8
    LD      A, (SCR_PREP_DIR)
    DEC     A
    JR      NZ, @SPS_R
    EX      DE, HL
@SPS_R:
    LD      (BLIT_SX), HL
    LD      (BLIT_DX), DE
    CALL    IS_WIDE_MODE
    LD      HL, 248
    JR      NZ, @SPS_WOK
    LD      HL, 504
@SPS_WOK:
    LD      (BLIT_NX), HL

    LD      A, (SCR_TY)
    ADD     A, C
    ADD     A, A
    ADD     A, A
    ADD     A, A
    LD      E, A                    ; E = y_in_page (0..248)
    LD      A, B
    ADD     A, A
    ADD     A, A
    ADD     A, A
    LD      D, A                    ; D = total_h (8..216)

    LD      A, E
    ADD     A, D
    JR      C, @SPS_WRAP
    JR      Z, @SPS_WRAP
    CALL    SCR_EXEC_HMMM_STRIP
    JR      @SPS_COL

@SPS_WRAP:
    LD      A, E
    NEG
    PUSH    DE                      ; Guardar D = total_h
    LD      D, A                    ; h1 = 256 - E
    PUSH    AF                      ; Guardar h1
    CALL    SCR_EXEC_HMMM_STRIP
    POP     AF                      ; A = h1
    POP     DE                      ; D = total_h
    LD      B, A
    LD      A, D
    SUB     B                       ; h2 = total_h - h1
    JR      Z, @SPS_COL
    LD      D, A
    LD      E, 0
    CALL    SCR_EXEC_HMMM_STRIP

@SPS_COL:
    POP     BC                      ; B = count, C = start_row
    LD      A, (SCR_PREP_ROW)
    ADD     A, B
    LD      (SCR_PREP_ROW), A

    LD      HL, (SCR_TY)
    LD      E, C
    LD      D, 0
    ADD     HL, DE                  ; HL = map_ty inicial
    PUSH    HL
    PUSH    BC

    LD      A, (SCR_PREP_DIR)
    CP      1
    JR      NZ, @SPS_CL
    LD      A, (SCR_COLS)
    LD      E, A
    LD      D, 0
    LD      HL, (SCR_TX)
    ADD     HL, DE
    EX      DE, HL                  ; DE = SCR_TX + SCR_COLS
    DEC     A                       ; dst_tx = SCR_COLS - 1
    JR      @SPS_CGO
@SPS_CL:
    LD      HL, (SCR_TX)
    DEC     HL
    EX      DE, HL                  ; DE = SCR_TX - 1
    XOR     A                       ; dst_tx = 0
@SPS_CGO:
    POP     BC                      ; B = count
    POP     HL                      ; HL = map_ty inicial
    LD      C, A                    ; C = dst_tx
    JP      SCR_BLIT_V_SEG

SCR_EXEC_HMMM_STRIP:
    LD      L, E
    LD      A, (SCR_VIS_PG)
    LD      H, A
    LD      (BLIT_SY), HL
    LD      L, E
    LD      A, (SCR_BAK_PG)
    LD      H, A
    LD      (BLIT_DY), HL
    LD      L, D
    LD      H, 0
    LD      (BLIT_NY), HL
    LD      DE, VDP_CMD_HMMM
    JP      VDP_EXEC_CMD_12

; SCR_M2P_COL_TO_PG_TX: E = map_tx -> B = page destino, C = dst_tx (preserva HL)
SCR_M2P_COL_TO_PG_TX:
    LD      A, (SCR_COLS)
    CP      64
    LD      A, E
    JR      NZ, @SMCP_256
    RLCA
    RLCA
    AND     01H
    LD      B, A
    LD      A, E
    AND     3FH
    LD      C, A
    JR      @SMCP_ADD
@SMCP_256:
    RLCA
    RLCA
    RLCA
    AND     01H
    LD      B, A
    LD      A, E
    AND     1FH
    LD      C, A
@SMCP_ADD:
    LD      A, (SCR_PG_A)
    ADD     A, B
    LD      B, A
    RET

SCR_M2P_BLIT_COL_AT:
    CALL    SCR_M2P_COL_TO_PG_TX
    LD      A, (SCR_BAK_PG)
    PUSH    AF
    LD      A, B
    LD      (SCR_BAK_PG), A
    CALL    SCR_BLIT_V_COL
    POP     AF
    LD      (SCR_BAK_PG), A
    RET

SCR_M2P_BLIT_ROW_AT:
    LD      A, (SCR_COLS)
    ADD     A, 2
    LD      B, A
    LD      DE, (SCR_TX)
@SMBR_LP:
    PUSH    BC
    PUSH    DE
    PUSH    HL
    CALL    MAP_CALC_CELL_PTR
    JR      C, @SMBR_SKIP
    LD      A, (HL)
    POP     HL
    POP     DE
    PUSH    DE
    PUSH    HL
    PUSH    AF
    CALL    SCR_M2P_COL_TO_PG_TX
    LD      D, C
    LD      A, L
    AND     1FH
    LD      E, A
    POP     AF
    CALL    SCR_BLIT_TILE8_PG
@SMBR_SKIP:
    POP     HL
    POP     DE
    INC     DE
    POP     BC
    DJNZ    @SMBR_LP
    RET

SCR_M2P_PAINT_FULL:
    LD      A, (SCR_COLS)
    ADD     A, 2
    LD      B, A
    LD      DE, (SCR_TX)
    DEC     DE                      ; Incluir col oculta izq. (ignora si < 0)
@SMPF_LP:
    PUSH    BC
    PUSH    DE
    CALL    SCR_M2P_BLIT_COL_AT
    POP     DE
    INC     DE
    POP     BC
    DJNZ    @SMPF_LP
    RET

; SCR_APPLY_HW: Volcado 100% atomico (R#18, R#2, R#23 y R#25..27) bajo un DI
SCR_APPLY_HW:
    LD      A, (SCR_H_MODE)
    OR      A
    JR      NZ, @SAH_PREP_M2P

    XOR     A
    LD      (SCR_V25), A
    LD      (SCR_V26), A
    LD      (SCR_V27), A
    LD      A, (SCR_CAM_X)
    AND     07H
    SUB     3
    AND     0FH
    LD      (SPL_CUR_R18), A
    JR      @SAH_COMMIT

@SAH_PREP_M2P:
    LD      A, (RG18SAV)
    LD      (SPL_CUR_R18), A
    LD      HL, (SCR_CAM_X)
    CALL    IS_WIDE_MODE
    JR      NZ, @SAH_U_OK
    SRL     H
    RR      L
@SAH_U_OK:
    LD      DE, 0FFF8H              ; -8 unidades: col 0 visible en X=8..15 (fuera de MSK)
    ADD     HL, DE
    LD      A, L
    NEG
    AND     07H
    LD      (SCR_V27), A
    LD      DE, 7
    ADD     HL, DE
    CALL    SCR_SHR3_HL
    LD      A, L
    AND     3FH
    LD      (SCR_V26), A
    LD      A, 03H                  ; R#25 = SP2 (bit 0) | MSK 8px (bit 1)
    LD      (SCR_V25), A

@SAH_COMMIT:
    LD      A, (SCR_CAM_Y)
    LD      C, A
    LD      A, (SCR_VIS_PG)
    LD      B, A

    DI
    LD      A, (SPL_HOOKED)
    OR      A
    JR      Z, @SAH_NOSPLIT
    LD      A, (P3_ACTIVE)
    OR      A
    JR      Z, @SAH_NOSPLIT

    LD      A, (SPL_CUR_FLAGS)
    BIT     4, A
    JR      NZ, @SAH_SPL_BOT
    LD      A, B
    LD      (SPL_CUR_TOP_PG), A
    LD      A, C
    LD      (SPL_CUR_TOP_SY), A
    JR      @SAH_SPL_SYNC
@SAH_SPL_BOT:
    LD      A, B
    LD      (SPL_CUR_BOT_PG), A
    LD      A, C
    LD      (SPL_CUR_BOT_VY), A
@SAH_SPL_SYNC:
    CALL    SPL_SYNC_P3_BLOCK
    ; En h_mode=0, limpiar R#25..27 en hardware bajo el mismo DI
    LD      A, (SCR_H_MODE)
    OR      A
    CALL    Z, SCR_FLUSH_V9958
    EI
    RET

@SAH_NOSPLIT:
    LD      E, C                    ; E = vram_y
    LD      D, B                    ; D = vis_pg
    LD      C, VDP_CTRL_PORT
    LD      A, (SPL_CUR_R18)
    LD      B, 92H
    CALL    VDP_WR_REG_AB
    LD      A, D
    CALL    SSP_MAKE_R2
    LD      (RG2SAV), A
    LD      B, 82H
    CALL    VDP_WR_REG_AB
    LD      A, E
    LD      (RG23SAV), A
    LD      B, 97H
    CALL    VDP_WR_REG_AB

    CALL    SCR_FLUSH_V9958
    EI
    RET

; Helper SCR_FLUSH_V9958 (llamar bajo DI): vuelca SCR_V25..27 si hay V9958
SCR_FLUSH_V9958:
    LD      A, (VDP_IS_V9958)
    OR      A
    RET     Z
    LD      C, VDP_CTRL_PORT
    LD      HL, SCR_V25
    LD      D, 99H                  ; R#25, R#26, R#27
    LD      E, 3
@SFV_LP:
    OUTI
    OUT     (C), D
    INC     D
    DEC     E
    JR      NZ, @SFV_LP
    RET

; Helper SCR_BLIT_TILE8_PG: A=tile_id, B=dest_pg, D=dst_tx, E=dst_ty
SCR_BLIT_TILE8_PG:
    LD      C, A
    LD      A, (MAP_DEST_PG)
    LD      H, A
    LD      A, (MAP_TILE_SZ)
    LD      L, A
    PUSH    HL
    LD      A, B
    LD      (MAP_DEST_PG), A
    XOR     A
    LD      (MAP_TILE_SZ), A
    LD      HL, 8
    LD      (BLIT_NX), HL
    LD      (BLIT_NY), HL
    LD      A, C
    CALL    BLIT_SINGLE_TILE_HMMM
    POP     HL
    LD      A, H
    LD      (MAP_DEST_PG), A
    LD      A, L
    LD      (MAP_TILE_SZ), A
    RET

SCR_BLIT_V_COL:
    LD      HL, (SCR_TY)
    LD      A, (SCR_DRAW_ROWS)
    LD      B, A
SCR_BLIT_V_SEG:
    LD      A, C
    LD      (SCR_DST_TX), A
    BIT     7, D
    RET     NZ
    PUSH    HL
    LD      HL, (MAP_W)
    OR      A
    SBC     HL, DE
    POP     HL
    RET     C
    RET     Z
@SBVS_LP:
    PUSH    BC
    PUSH    DE
    PUSH    HL
    CALL    MAP_CALC_CELL_PTR
    JR      C, @SBVS_SKIP
    LD      A, (HL)
    POP     HL
    PUSH    HL
    PUSH    AF
    LD      A, (SCR_DST_TX)
    LD      D, A
    LD      A, L
    AND     1FH
    LD      E, A
    LD      A, (SCR_BAK_PG)
    LD      B, A
    POP     AF
    CALL    SCR_BLIT_TILE8_PG
@SBVS_SKIP:
    POP     HL
    INC     HL
    POP     DE
    POP     BC
    DJNZ    @SBVS_LP
    RET

SCR_BLIT_VIEW_FULL:
SCR_BLIT_H_STRIP:
    PUSH    BC
    PUSH    HL
    PUSH    DE

    LD      A, (MAP_DEST_PG)
    LD      H, A
    LD      A, (MAP_TILE_SZ)
    LD      L, A
    EX      (SP), HL
    EX      DE, HL

    LD      A, B
    LD      (MAP_DEST_PG), A
    XOR     A
    LD      (MAP_TILE_SZ), A

    LD      (MD_CAM_X), DE
    POP     HL
    POP     DE
    POP     BC
    PUSH    HL

    LD      (MD_CAM_Y), DE
    XOR     A
    LD      (MD_DST_X), A

    LD      A, (SCRMOD)
    CP      5
    LD      A, 0
    JR      C, @SBH_DY_OK
    LD      A, E
    AND     1FH
@SBH_DY_OK:
    LD      (MD_DST_Y), A

    LD      A, (SCR_COLS)
    LD      (MD_COLS), A
    LD      A, C
    LD      (MD_ROWS), A

    LD      BC, (MAP_W)
    CALL    MUL_U16_LO16
    LD      DE, (MD_CAM_X)
    ADD     HL, DE
    LD      DE, (MAP_ADDR)
    ADD     HL, DE
    LD      (MD_ROW_PTR), HL

    LD      A, (SCRMOD)
    CP      5
    JR      NC, @SBH_BM
    CALL    MD_DRAW_NAMETABLE
    JR      @SBH_RESTORE
@SBH_BM:
    CALL    MD_DRAW_BITMAP
@SBH_RESTORE:
    POP     HL
    LD      A, H
    LD      (MAP_DEST_PG), A
    LD      A, L
    LD      (MAP_TILE_SZ), A
    RET

SCR_CLAMP_U16:
    BIT     7, H
    JR      Z, @SCU_POS
    LD      HL, 0
    RET
@SCU_POS:
    OR      A
    SBC     HL, DE
    JR      C, @SCU_LE
    EX      DE, HL
    RET
@SCU_LE:
    ADD     HL, DE
    RET

SCR_SHR3_HL:
    SRL     H
    RR      L
    SRL     H
    RR      L
    SRL     H
    RR      L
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
FL_HIDE_Y:          DEFB 212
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
AABB_BOX            EQU PAL_WORK    ; Reutiliza 16B de PAL_WORK (mutuamente excl.)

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


; --- Bloque 4: Paleta V9938 y Split-Screen R#19 ---
PAL_CUR_LVL:        DEFB 7
PF_TGT_LVL:         DEFB 7
PF_FIRST:           DEFB 0
PF_COUNT:           DEFB 16
PF_SPEED:           DEFB 0
PF_DELTA:           DEFB 0
PF_MODE:            DEFB 0

SPL_HOOKED:         DEFB 0
SPL_CUR_Y:          DEFB 176
SPL_CUR_TOP_PG:     DEFB 0
SPL_CUR_TOP_SY:     DEFB 0
SPL_CUR_BOT_PG:     DEFB 1
SPL_CUR_BOT_VY:     DEFB 0
SPL_CUR_FLAGS:      DEFB 0
SPL_CUR_BOT_BG:     DEFB 0
SPL_CUR_R18:        DEFB 0

; Paleta MSX2 estandar (16 entradas x 2 bytes: (R<<4)|B, G)
PAL_MSX2_DEF:
    DEFB    00H, 00H, 00H, 00H, 11H, 06H, 33H, 07H
    DEFB    17H, 01H, 27H, 03H, 51H, 01H, 27H, 06H
    DEFB    71H, 01H, 73H, 03H, 61H, 06H, 64H, 06H
    DEFB    11H, 04H, 65H, 02H, 55H, 05H, 77H, 07H

PAL_BASE:
    DEFB    00H, 00H, 00H, 00H, 11H, 06H, 33H, 07H
    DEFB    17H, 01H, 27H, 03H, 51H, 01H, 27H, 06H
    DEFB    71H, 01H, 73H, 03H, 61H, 06H, 64H, 06H
    DEFB    11H, 04H, 65H, 02H, 55H, 05H, 77H, 07H

PAL_WORK:           DEFS 32


; --- Bloque 5: Input, HUD Numerico y PRNG ---
INP_PREV:           DEFB 0, 0       ; Estado previo Joy1/KB y Joy2/KB
HUD_TX:             DEFB 0
HUD_TY:             DEFB 0
HUD_DIG:            DEFB 5
HUD_BASE:           DEFB 48
HUD_PG:             DEFB 0
HUD_DIGITS          EQU PAL_WORK    ; Reutiliza 5B de PAL_WORK (mutuamente excl.)
RNG_SEED:           DEFW 0ACE1H


; --- Bloque 5B: Motor Unificado 3 Scrolls (AGX v1.60) ---
VDP_IS_V9958:       DEFB 0          ; 1 = V9958 (MSX2+), 0 = V9938 (MSX2)
SCR_H_MODE:         DEFB 0          ; 0 = MSX2 pre-blit, 1 = MSX2+ V9958
SCR_V25:            DEFB 0
SCR_V26:            DEFB 0
SCR_V27:            DEFB 0
SCR_ACTIVE:         DEFB 0
SCR_PG_A:           DEFB 0
SCR_VIS_PG:         DEFB 0
SCR_BAK_PG:         DEFB 2
SCR_COLS:           DEFB 32
SCR_ROWS:           DEFB 26
SCR_DRAW_ROWS:      DEFB 26
SCR_PREP_DIR:       DEFB 0
SCR_PREP_ROW:       DEFB 0
SCR_DST_TX:         DEFB 0
SCR_MAX_X:          DEFW 0
SCR_MAX_Y:          DEFW 0
SCR_CAM_X:          DEFW 0
SCR_CAM_Y:          DEFW 0
SCR_PREV_X:         DEFW 0
SCR_DX_PX:          DEFW 0
SCR_TX:             DEFW 0
SCR_TY:             DEFW 0
SCR_NEW_TX:         DEFW 0
SCR_NEW_TY:         DEFW 0

; --- Tablas sombra de sprites (Pagina 1) ---
SHADOW_SAT:         DEFS 128        ; 32 sprites x 4 bytes
SHADOW_SCT:         DEFS 512        ; 32 sprites x 16 bytes

; --- Buffer interno de 8 KB para mapas y descompresion ZX0 (Pagina 1) ---
INTERNAL_MAP_BUF:   DEFS INT_MAP_SIZE

END_OF_DEVICE_HANDLER:
