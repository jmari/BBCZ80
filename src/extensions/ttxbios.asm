; =============================================================================
; TTX.LIB - Teletext MODE &87/&88 (Mullard SAA5050) EXTBIO Driver v1.05
; Target:    BBC BASIC (Z80) v5.0 for MSX-DOS 2 / Nextor (MSX2 V9938/V9958)
; Memory:    Page 1 (ORG 4000h), 0 bytes in Page 3 BUF
; Device ID: 154 (9Ah), Version: 0105h
; Assembler: z88dk-z80asm
; =============================================================================

ORG 4000h

; --- Constantes EXTBIO y Sistema MSX-DOS 2 ---
TTX_DEV_ID      EQU 154
TTX_VER         EQU 0105h
BDOS            EQU 0005h
DMA_BUF         EQU 0080h       ; Buffer Page 0 obligatorio para BDOS
KFUNC           EQU 0F87Fh      ; Buffer de nombre EXTBIO (FUNC_PRESENCE)

; --- Variables de sistema MSX ---
RG0SAV          EQU 0F3DFh
RG1SAV          EQU 0F3E0h
RG2SAV          EQU 0F3E1h
RG5SAV          EQU 0F3E4h
RG6SAV          EQU 0F3E5h
RG7SAV          EQU 0F3E6h
SCRMOD          EQU 0FCAFh
JIFFY           EQU 0FC9Eh
RG8SAV          EQU 0FFE7h
RG9SAV          EQU 0FFE8h
RG11SAV         EQU 0FFEAh
RG18SAV         EQU 0FFF1h
RG23SAV         EQU 0FFF6h

; --- Puertos VDP V9938/V9958 ---
VDP_DATA        EQU 98h
VDP_CTRL        EQU 99h
VDP_PAL         EQU 9Ah
VDP_IND         EQU 9Bh

; --- Funciones MSX-DOS 2 ---
DOS_OPEN        EQU 43h
DOS_CREATE      EQU 44h
DOS_CLOSE       EQU 45h
DOS_READ        EQU 48h
DOS_WRITE       EQU 49h
DOS_SEEK        EQU 4Ah

; --- Constantes geométricas Teletexto en SCREEN 7 ---
TTX_COLS        EQU 40
TTX_ROWS        EQU 25
TTX_X_BYTE0     EQU 8           ; Margen izq: 16 px = 8 bytes (4 bpp)
TTX_Y_TOP       EQU 6           ; Margen sup: 6 px (6 + 200 + 6 = 212 px)

; =============================================================================
; CABECERA ESTÁNDAR EXTBIO (Page 1, ORG 4000h — idéntica a agxbios.asm/ppibios.asm)
; =============================================================================
START:
    JR DISPATCHER               ; +0..+1: salto al despachador
    DEFB TTX_DEV_ID             ; +2: Device ID = 154
DRV_NAME:
    DEFM "MSX TTX Engine", 0    ; +3..+11h (15 bytes, < 16 bytes)
DRV_NAME_END:
DRV_VER:
    DEFW TTX_VER                ; +12h..+13h (Version 1.05)

; =============================================================================
; DESPACHADOR EXTBIO (idéntico a agxbios.asm)
; Entrada: E = func (0..19), HL = SCRAP (Page 0)
; Nota: ld.com ya filtra por DEVICE_ID (+2) antes de entrar en 4000h.
; Convención interna: todos los FUNC_* (salvo 0 y 18) reciben SCRAP en DE.
; =============================================================================
DISPATCHER:
    PUSH AF
    LD A, E
    OR A
    JR Z, FUNC_PRESENCE

    CP 18                       ; E = 18: entrada rápida VDU con byte en L
    JR Z, FUNC_VDU_RAW_L

    CP NUM_TTX_FUNCS            ; E = 1..17 y 19
    JR NC, @NO_FN

    POP AF
    PUSH HL                     ; Guardar puntero SCRAP en pila
    LD L, E                     ; Usar E (NUNCA A tras POP AF!)
    LD H, 0
    ADD HL, HL                  ; E * 2
    LD DE, FUNC_TABLE
    ADD HL, DE
    LD E, (HL)
    INC HL
    LD D, (HL)
    POP HL                      ; HL = SCRAP (Page 0)
    EX DE, HL                   ; HL = direccion handler, DE = SCRAP
    JP (HL)

@NO_FN:
    POP AF
    RET

; --- E = 0: FUNC_PRESENCE (A/BC + KFUNC + escritura en SCRAP si HL en P0) ---
FUNC_PRESENCE:
    POP AF
    ; Si HL apunta a Page 0 (0100h..3FFFh, ej. SYS 154, 0 TO id%, ver%),
    ; escribir también id y versión en SCRAP+0..+3
    LD A, H
    OR A
    JR Z, @FP_NO_SCRAP
    CP 40h
    JR NC, @FP_NO_SCRAP
    LD (HL), TTX_DEV_ID
    INC HL
    LD (HL), 0
    INC HL
    LD (HL), TTX_VER & 0FFh
    INC HL
    LD (HL), (TTX_VER >> 8) & 0FFh
    DEC HL
    DEC HL
    DEC HL
@FP_NO_SCRAP:
    PUSH HL
    PUSH DE
    LD HL, DRV_NAME
    LD DE, KFUNC
    LD BC, DRV_NAME_END - DRV_NAME
    LDIR
    POP DE
    POP HL
    LD A, TTX_DEV_ID
    LD BC, TTX_VER
    RET

; --- E = 18: FUNC_VDU_RAW_L (gancho rápido desde msx.asm, byte en L) ---
FUNC_VDU_RAW_L:
    POP AF
    PUSH AF
    PUSH BC
    PUSH DE
    PUSH HL
    PUSH IX
    PUSH IY
    LD A, L
    CALL TTX_PROC_BYTE
    POP IY
    POP IX
    POP HL
    POP DE
    POP BC
    POP AF
    RET

; --- E = 19: FUNC_INFO (-> TO id%, ver%, mode%) ---
FUNC_INFO:
    LD HL, TTX_DEV_ID
    XOR A
    CALL SCRAP_WR
    LD HL, TTX_VER
    LD A, 2
    CALL SCRAP_WR
    LD A, (TTX_MODE)
    LD L, A
    LD H, 0
    LD A, 4
    JP SCRAP_WR

FUNC_TABLE:
    DEFW 0000h                  ; 0  (atendido antes por FUNC_PRESENCE)
    DEFW FUNC_VDU_OUT           ; 1  (byte)
    DEFW FUNC_INIT              ; 2  (mode, charset -> ver, mode)
    DEFW FUNC_EXIT              ; 3  (0)
    DEFW FUNC_FLUSH             ; 4  (0)
    DEFW FUNC_POKE              ; 5  (col, row, byte)
    DEFW FUNC_PEEK              ; 6  (col, row -> val)
    DEFW FUNC_WRITE_ROW         ; 7  (row, ram_addr)
    DEFW FUNC_CLS               ; 8  (0)
    DEFW FUNC_LOCATE            ; 9  (col, row)
    DEFW FUNC_GET_POS           ; 10 (-> col, row)
    DEFW FUNC_CURSOR            ; 11 (on_off, style)
    DEFW FUNC_REVEAL            ; 12 (state)
    DEFW FUNC_FLASH_TICK        ; 13 (phase -> phase)
    DEFW FUNC_LOAD_FILE         ; 14 (name_addr, skip_hdr -> err, bytes)
    DEFW FUNC_SAVE_FILE         ; 15 (name_addr -> err, bytes)
    DEFW FUNC_CONFIG            ; 16 (flags -> old_flags)
    DEFW FUNC_LOAD_MEM          ; 17 (ram_addr, count)
    DEFW 0000h                  ; 18 (atendido antes por FUNC_VDU_RAW_L)
    DEFW FUNC_INFO              ; 19 (-> id, ver, mode)
NUM_TTX_FUNCS   EQU ($ - FUNC_TABLE) / 2

; =============================================================================
; UTILIDADES SCRAP Y BDOS SEGURO
; =============================================================================

; Lee entero de 16 bits en SCRAP+offset -> HL (DE = SCRAP, A = offset en bytes)
SCRAP_RD:
    PUSH DE
    LD L, A
    LD H, 0
    ADD HL, DE
    LD E, (HL)
    INC HL
    LD D, (HL)
    EX DE, HL
    POP DE
    RET

; Escribe HL en SCRAP+offset (DE = SCRAP, A = offset en bytes)
SCRAP_WR:
    PUSH DE
    PUSH HL
    LD L, A
    LD H, 0
    ADD HL, DE
    EX DE, HL                   ; DE = destino en SCRAP
    POP HL                      ; HL = valor
    LD A, L
    LD (DE), A
    INC DE
    LD A, H
    LD (DE), A
    POP DE
    RET

; Llamada BDOS segura preservando IX e IY
BDOS_SAFE:
    PUSH IX
    PUSH IY
    CALL BDOS
    POP IY
    POP IX
    RET

; =============================================================================
; UTILIDADES VDP V9938 (SCREEN 7, siempre restauran R#15 = 0 antes de EI)
; =============================================================================

; Escribe registro VDP: A = valor, B = num_reg (0..46)
VDP_WR_REG:
    DI
    OUT (VDP_CTRL), A
    LD A, B
    OR 80h
    OUT (VDP_CTRL), A
    EI
    RET

; Espera fin de comando VDP (S#2 bit 0 = CE) restaurando R#15 = 0 antes de EI
VDP_WAIT_CE:
    DI
    LD A, 2
    OUT (VDP_CTRL), A
    LD A, 8Fh                   ; R#15 = 2 (S#2)
    OUT (VDP_CTRL), A
@VDP_WCE_LP:
    IN A, (VDP_CTRL)
    RRA                         ; Bit 0 -> Carry
    JR C, @VDP_WCE_LP
    XOR A
    OUT (VDP_CTRL), A
    LD A, 8Fh                   ; OBLIGATORIO: R#15 = 0 antes de EI
    OUT (VDP_CTRL), A
    EI
    RET

; Ejecuta comando VDP de 15 bytes en VDP_CMD_BUF (R#32..R#46)
VDP_EXEC_CMD:
    CALL VDP_WAIT_CE
    DI
    LD A, 32                    ; R#17 = 32 (auto-incremento)
    OUT (VDP_CTRL), A
    LD A, 91h
    OUT (VDP_CTRL), A
    LD HL, VDP_CMD_BUF
    LD BC, 0F00h + VDP_IND      ; B = 15, C = 9Bh
    OTIR
    EI
    RET

; Fija dirección de escritura VRAM de 17 bits (entra y sale con DI)
; Entrada: A = bit16 (0 o 1), HL = bits15..0
VDP_SET_WR_17_DI:
    ADD A, A
    ADD A, A                    ; A = bit16 << 2
    LD B, A
    LD A, H
    RLCA
    RLCA
    AND 03h                     ; bits 15..14
    OR B
    DI
    OUT (VDP_CTRL), A
    LD A, 8Eh                   ; R#14
    OUT (VDP_CTRL), A
    LD A, L
    OUT (VDP_CTRL), A           ; A7..A0
    LD A, H
    AND 3Fh
    OR 40h                      ; Bit 6 = escritura
    OUT (VDP_CTRL), A           ; A13..A8
    RET

; Fija dirección de escritura SCREEN 7: A = page (0/1), H = Y (0..211), L = X_byte
VDP_SET_WR_SC7_DI:
    JR VDP_SET_WR_17_DI

; Rellena página completa de SCREEN 7 (512x212) con negro mediante HMMV
; Entrada: A = página (0 o 1)
VDP_CLS_PAGE:
    LD HL, VDP_CMD_BUF
    LD B, 15
    PUSH AF
    XOR A
@VCP_CLR:
    LD (HL), A
    INC HL
    DJNZ @VCP_CLR
    POP AF
    LD (VDP_CMD_BUF + 7), A     ; DY_H = página (0 o 1 -> DY = 0 o 256)
    LD A, 2
    LD (VDP_CMD_BUF + 9), A     ; NX = 512 (0200h)
    LD A, 212
    LD (VDP_CMD_BUF + 10), A    ; NY = 212 (00D4h)
    LD A, 0C0h                  ; HMMV
    LD (VDP_CMD_BUF + 14), A
    JP VDP_EXEC_CMD

; Scroll vertical hardware de 8 px hacia arriba en una página SC7 (HMMM)
; Copia (16, 14) -> (16, 6), tamaño 480x192
; Entrada: A = página (0 o 1)
VDP_SCROLL_PAGE:
    LD HL, VDP_CMD_BUF
    LD B, 15
    PUSH AF
    XOR A
@VSP_CLR:
    LD (HL), A
    INC HL
    DJNZ @VSP_CLR
    POP AF
    LD (VDP_CMD_BUF + 3), A     ; SY_H = página
    LD (VDP_CMD_BUF + 7), A     ; DY_H = página
    LD A, 16
    LD (VDP_CMD_BUF + 0), A     ; SX = 16
    LD (VDP_CMD_BUF + 4), A     ; DX = 16
    LD A, TTX_Y_TOP + 8
    LD (VDP_CMD_BUF + 2), A     ; SY_L = 14
    LD A, TTX_Y_TOP
    LD (VDP_CMD_BUF + 6), A     ; DY_L = 6
    LD A, 0E0h                  ; NX = 480 (01E0h)
    LD (VDP_CMD_BUF + 8), A
    LD A, 01h
    LD (VDP_CMD_BUF + 9), A
    LD A, 192                   ; NY = 192 (24 * 8)
    LD (VDP_CMD_BUF + 10), A
    LD A, 0D0h                  ; HMMM
    LD (VDP_CMD_BUF + 14), A
    JP VDP_EXEC_CMD

; =============================================================================
; E = 2: FUNC_INIT (mode, charset -> TO ver%, mode%)
; Configura SCREEN 7, paleta Teletexto, sprites de cursor y buffer limpio
; =============================================================================
FUNC_INIT:
    PUSH DE                     ; preservar puntero SCRAP
    XOR A
    CALL SCRAP_RD               ; arg1 = mode (0=prog, 1=interlaced)
    LD A, L
    AND 01h
    LD (TTX_MODE), A

    LD A, 2
    CALL SCRAP_RD               ; arg2 = charset (0=UK, 1=ES)
    LD A, L
    AND 01h
    LD (TTX_CHARSET), A

    ; Estado inicial de flags: bit 0 = auto-flush ON, bit 1 = charset
    RLCA                        ; bit 1 = charset
    OR 01h                      ; bit 0 = auto-flush ON
    LD (TTX_FLAGS), A

    XOR A
    LD (TTX_REVEAL_FL), A
    LD (TTX_FLASH_PH), A
    LD (TTX_CUR_X), A
    LD (TTX_CUR_Y), A
    LD (TERM_STATE), A
    LD (TTX_CUR_STYLE), A
    LD A, 1
    LD (TTX_CUR_ON), A          ; Cursor visible por defecto

    LD HL, (JIFFY)
    LD (FLASH_LAST_JF), HL

    ; --- Programar V9938 en SCREEN 7 (Graphic 6: 512x212, 4 bpp) ---
    CALL VDP_WAIT_CE
    DI
    ; R#0 = 0Ah (M5=1, M4=0, M3=1 -> SCREEN 7, IE1=0)
    LD A, 0Ah
    LD (RG0SAV), A
    OUT (VDP_CTRL), A
    LD A, 80h
    OUT (VDP_CTRL), A

    ; R#1 = 60h (BL=1, IE0=1, sprites 8x8)
    LD A, 60h
    LD (RG1SAV), A
    OUT (VDP_CTRL), A
    LD A, 81h
    OUT (VDP_CTRL), A

    ; R#2 = 1Fh (progresivo Pág 0) o 3Fh (entrelazado P0+P1)
    LD A, (TTX_MODE)
    OR A
    LD A, 1Fh
    JR Z, @INIT_R2
    LD A, 3Fh
@INIT_R2:
    LD (RG2SAV), A
    OUT (VDP_CTRL), A
    LD A, 82h
    OUT (VDP_CTRL), A

    ; Tablas de sprites al final de Página 1 (mismo mapa que GRX.LIB v2.6):
    ; SPT = 1F000h (R#6=3Eh), SCT = 1F800h, SAT = 1FA00h (R#5=F7h, R#11=03h)
    LD A, 0F7h
    LD (RG5SAV), A
    OUT (VDP_CTRL), A
    LD A, 85h
    OUT (VDP_CTRL), A

    LD A, 3Eh
    LD (RG6SAV), A
    OUT (VDP_CTRL), A
    LD A, 86h
    OUT (VDP_CTRL), A

    LD A, 03h
    LD (RG11SAV), A
    OUT (VDP_CTRL), A
    LD A, 8Bh
    OUT (VDP_CTRL), A

    ; R#7 = 00h (borde negro)
    XOR A
    LD (RG7SAV), A
    OUT (VDP_CTRL), A
    LD A, 87h
    OUT (VDP_CTRL), A

    ; R#8 = 08h (VR=1, TP=0, sprites habilitados)
    LD A, 08h
    LD (RG8SAV), A
    OUT (VDP_CTRL), A
    LD A, 88h
    OUT (VDP_CTRL), A

    ; R#9 = preservar bit 1 (PAL/NTSC), LN=1 (212 líneas), IL+EO si mode=1
    LD A, (RG9SAV)
    AND 02h
    OR 80h                      ; LN = 1
    LD B, A
    LD A, (TTX_MODE)
    OR A
    LD A, B
    JR Z, @INIT_R9
    OR 0Ch                      ; IL=1 (bit 3) + EO=1 (bit 2)
@INIT_R9:
    LD (RG9SAV), A
    OUT (VDP_CTRL), A
    LD A, 89h
    OUT (VDP_CTRL), A

    ; R#18 = 0, R#23 = 0, R#15 = 0
    XOR A
    LD (RG18SAV), A
    OUT (VDP_CTRL), A
    LD A, 92h
    OUT (VDP_CTRL), A

    XOR A
    LD (RG23SAV), A
    OUT (VDP_CTRL), A
    LD A, 97h
    OUT (VDP_CTRL), A

    XOR A
    OUT (VDP_CTRL), A
    LD A, 8Fh
    OUT (VDP_CTRL), A

    ; Cargar paleta Teletexto (0..7 + espejo en 8..15 -> 15 = blanco cursor)
    XOR A
    OUT (VDP_CTRL), A
    LD A, 90h                   ; R#16 = 0
    OUT (VDP_CTRL), A
    LD HL, TTX_PALETTE
    LD B, 32
    LD C, VDP_PAL
@INIT_PAL_LP:
    OUTI
    NOP
    NOP
    JR NZ, @INIT_PAL_LP

    LD A, 7
    LD (SCRMOD), A
    EI

    ; Subir patrones y color del sprite cursor hardware a Página 1 VRAM
    CALL INIT_CURSOR_SPRITE

    ; Limpiar buffer Teletexto y ambas páginas VRAM
    CALL DO_CLS

    ; Retorno TO ver%, mode%
    POP DE                      ; restaurar SCRAP
    LD HL, TTX_VER
    XOR A
    CALL SCRAP_WR
    LD A, (TTX_MODE)
    LD L, A
    LD H, 0
    LD A, 2
    JP SCRAP_WR

; =============================================================================
; E = 3: FUNC_EXIT (0)
; Apaga entrelazado, restaura R#2 = 1Fh, oculta cursor, asegura R#15 = 0
; =============================================================================
FUNC_EXIT:
    CALL VDP_WAIT_CE
    XOR A
    LD (TTX_CUR_ON), A
    CALL UPDATE_CURSOR_SPRITE

    DI
    LD A, (RG9SAV)
    AND 0F3h                    ; IL = 0, EO = 0
    LD (RG9SAV), A
    OUT (VDP_CTRL), A
    LD A, 89h
    OUT (VDP_CTRL), A

    LD A, 1Fh
    LD (RG2SAV), A
    OUT (VDP_CTRL), A
    LD A, 82h
    OUT (VDP_CTRL), A

    XOR A
    OUT (VDP_CTRL), A
    LD A, 8Fh                   ; R#15 = 0
    OUT (VDP_CTRL), A
    EI
    RET

; =============================================================================
; SPRITE HARDWARE DEL CURSOR (1F000h SPT, 1F800h SCT, 1FA00h SAT)
; En SCREEN 7 (512 px), 1 unidad X de sprite = 2 px SC7 -> 6 px sprite = 12 px
; =============================================================================
INIT_CURSOR_SPRITE:
    CALL VDP_WAIT_CE
    ; 1. Patrón 0 (subrayado 12x2) y Patrón 1 (bloque 12x8) en 1F000h
    LD A, 1
    LD HL, 0F000h
    CALL VDP_SET_WR_17_DI
    LD HL, CUR_PATTERNS
    LD B, 16
    LD C, VDP_DATA
@ICS_PAT:
    OUTI
    NOP
    NOP
    JR NZ, @ICS_PAT
    EI

    ; 2. Color sprite 0 (8 líneas = 0Fh blanco) en 1F800h
    LD A, 1
    LD HL, 0F800h
    CALL VDP_SET_WR_17_DI
    LD B, 8
    LD C, VDP_DATA
    LD D, 0Fh
@ICS_COL:
    OUT (C), D
    NOP
    NOP
    NOP
    DJNZ @ICS_COL
    EI

    ; 3. Terminador SAT en sprite 1 (1FA04h = 0D8h) y posición inicial sprite 0
    LD A, 1
    LD HL, 0FA04h
    CALL VDP_SET_WR_17_DI
    LD A, 0D8h
    OUT (VDP_DATA), A
    EI
    JP UPDATE_CURSOR_SPRITE

UPDATE_CURSOR_SPRITE:
    CALL VDP_WAIT_CE
    LD A, 1
    LD HL, 0FA00h
    CALL VDP_SET_WR_17_DI
    LD A, (TTX_CUR_ON)
    OR A
    JR Z, @UCS_HIDE

    ; Y_sat = TTX_CUR_Y * 8 + TTX_Y_TOP - 1
    LD A, (TTX_CUR_Y)
    ADD A, A
    ADD A, A
    ADD A, A
    ADD A, TTX_Y_TOP - 1
    OUT (VDP_DATA), A           ; Y
    NOP
    NOP
    NOP
    NOP

    ; X_sat = 8 + TTX_CUR_X * 6
    LD A, (TTX_CUR_X)
    ADD A, A                    ; *2
    LD B, A
    ADD A, A                    ; *4
    ADD A, B                    ; *6
    ADD A, TTX_X_BYTE0
    OUT (VDP_DATA), A           ; X
    NOP
    NOP
    NOP
    NOP

    LD A, (TTX_CUR_STYLE)
    AND 01h
    OUT (VDP_DATA), A           ; Patrón 0 o 1
    NOP
    NOP
    NOP
    NOP
    XOR A
    OUT (VDP_DATA), A           ; Reservado SM2
    EI
    RET

@UCS_HIDE:
    LD A, 0D8h                  ; Terminador SAT Sprite Mode 2
    OUT (VDP_DATA), A
    EI
    RET

; =============================================================================
; E = 8: FUNC_CLS / DO_CLS
; =============================================================================
FUNC_CLS:
DO_CLS:
    ; Rellenar TTX_BUF (1000 bytes) con espacios (20h)
    LD HL, TTX_BUF
    LD DE, TTX_BUF + 1
    LD BC, 999
    LD (HL), 20h
    LDIR

    ; Limpiar tablas de estado por fila (25 * 4 = 100 bytes)
    LD HL, DIRTY_ROWS
    LD DE, DIRTY_ROWS + 1
    LD BC, 99
    LD (HL), 0
    LDIR

    XOR A
    LD (TTX_CUR_X), A
    LD (TTX_CUR_Y), A

    ; Limpiar Página 0 y Página 1 por HMMV
    XOR A
    CALL VDP_CLS_PAGE
    LD A, 1
    CALL VDP_CLS_PAGE
    CALL VDP_WAIT_CE
    JP UPDATE_CURSOR_SPRITE

; =============================================================================
; E = 1: FUNC_VDU_OUT (byte)
; =============================================================================
FUNC_VDU_OUT:
    XOR A
    CALL SCRAP_RD
    LD A, L
    JP TTX_PROC_BYTE

; =============================================================================
; E = 4: FUNC_FLUSH (0)
; =============================================================================
FUNC_FLUSH:
    CALL DO_FLUSH
    JP UPDATE_CURSOR_SPRITE

; =============================================================================
; E = 5: FUNC_POKE (col, row, byte)
; =============================================================================
FUNC_POKE:
    XOR A
    CALL SCRAP_RD               ; col
    LD A, H
    OR A
    RET NZ
    LD A, L
    CP TTX_COLS
    RET NC
    LD B, A                     ; B = col

    LD A, 2
    CALL SCRAP_RD               ; row
    LD A, H
    OR A
    RET NZ
    LD A, L
    CP TTX_ROWS
    RET NC
    LD C, A                     ; C = row

    LD A, 4
    CALL SCRAP_RD               ; byte en L
    PUSH HL
    LD A, C
    CALL CALC_ROW_PTR           ; HL = TTX_BUF + row * 40
    LD E, B
    LD D, 0
    ADD HL, DE
    POP DE                      ; E = byte
    LD (HL), E
    LD A, C
    CALL MARK_ROW_DIRTY
    RET

; =============================================================================
; E = 6: FUNC_PEEK (col, row -> TO val%)
; =============================================================================
FUNC_PEEK:
    PUSH DE                     ; preservar SCRAP
    XOR A
    CALL SCRAP_RD
    LD A, H
    OR A
    JR NZ, @PEEK_ZERO
    LD A, L
    CP TTX_COLS
    JR NC, @PEEK_ZERO
    LD B, A                     ; B = col

    LD A, 2
    CALL SCRAP_RD
    LD A, H
    OR A
    JR NZ, @PEEK_ZERO
    LD A, L
    CP TTX_ROWS
    JR NC, @PEEK_ZERO
    CALL CALC_ROW_PTR           ; clobbers DE
    LD C, B
    LD B, 0
    ADD HL, BC
    LD L, (HL)
    LD H, 0
    POP DE                      ; restaurar SCRAP
    XOR A
    JP SCRAP_WR

@PEEK_ZERO:
    POP DE                      ; restaurar SCRAP
    LD HL, 0
    XOR A
    JP SCRAP_WR

; =============================================================================
; E = 7: FUNC_WRITE_ROW (row, ram_addr)
; Copia 40 bytes desde RAM (Page 0/2/3) a la fila row de TTX_BUF
; =============================================================================
FUNC_WRITE_ROW:
    XOR A
    CALL SCRAP_RD               ; row
    LD A, H
    OR A
    RET NZ
    LD A, L
    CP TTX_ROWS
    RET NC
    PUSH AF                     ; guarda row
    LD A, 2
    CALL SCRAP_RD               ; HL = ram_addr origen
    EX DE, HL                   ; DE = origen
    POP AF                      ; A = row
    PUSH AF
    PUSH DE
    CALL CALC_ROW_PTR           ; HL = destino en TTX_BUF
    POP DE                      ; DE = origen
    EX DE, HL                   ; HL = origen, DE = destino
    LD BC, TTX_COLS
    LDIR
    POP AF                      ; A = row
    CALL MARK_ROW_DIRTY
    RET

; =============================================================================
; E = 17: FUNC_LOAD_MEM (ram_addr, count [0=1000])
; Copia bloque completo de página desde RAM (Page 0/2/3) a TTX_BUF
; =============================================================================
FUNC_LOAD_MEM:
    XOR A
    CALL SCRAP_RD               ; HL = ram_addr
    PUSH HL
    LD A, 2
    CALL SCRAP_RD               ; HL = count
    LD A, H
    OR L
    JR NZ, @FLM_CHK
    LD HL, 1000
@FLM_CHK:
    LD DE, 1001
    OR A
    SBC HL, DE
    ADD HL, DE
    JR C, @FLM_COPY
    LD HL, 1000
@FLM_COPY:
    LD B, H
    LD C, L                     ; BC = count (1..1000)
    POP HL                      ; HL = src
    LD DE, TTX_BUF
    LDIR
    CALL MARK_ALL_DIRTY
    LD A, (TTX_FLAGS)
    BIT 0, A
    RET Z
    JP DO_FLUSH

; =============================================================================
; E = 9: FUNC_LOCATE (col, row)
; =============================================================================
FUNC_LOCATE:
    XOR A
    CALL SCRAP_RD
    LD A, L
    CP TTX_COLS
    JR C, @FLOC_X
    LD A, TTX_COLS - 1
@FLOC_X:
    LD (TTX_CUR_X), A

    LD A, 2
    CALL SCRAP_RD
    LD A, L
    CP TTX_ROWS
    JR C, @FLOC_Y
    LD A, TTX_ROWS - 1
@FLOC_Y:
    LD (TTX_CUR_Y), A
    JP UPDATE_CURSOR_SPRITE

; =============================================================================
; E = 10: FUNC_GET_POS (-> TO col%, row%)
; =============================================================================
FUNC_GET_POS:
    LD A, (TTX_CUR_X)
    LD L, A
    LD H, 0
    XOR A
    CALL SCRAP_WR
    LD A, (TTX_CUR_Y)
    LD L, A
    LD H, 0
    LD A, 2
    JP SCRAP_WR

; =============================================================================
; E = 11: FUNC_CURSOR (on_off, style)
; =============================================================================
FUNC_CURSOR:
    XOR A
    CALL SCRAP_RD
    LD A, H
    OR L
    JR Z, @FCUR_OFF
    LD A, 1
@FCUR_OFF:
    LD (TTX_CUR_ON), A
    LD A, 2
    CALL SCRAP_RD
    LD A, L
    AND 01h
    LD (TTX_CUR_STYLE), A
    JP UPDATE_CURSOR_SPRITE

; =============================================================================
; E = 12: FUNC_REVEAL (state)
; =============================================================================
FUNC_REVEAL:
    XOR A
    CALL SCRAP_RD
    LD A, H
    OR L
    JR Z, @FREV_ST
    LD A, 1
@FREV_ST:
    LD (TTX_REVEAL_FL), A
    CALL MARK_ALL_DIRTY
    JP DO_FLUSH

; =============================================================================
; E = 13: FUNC_FLASH_TICK (phase: 0=ON, 1=OFF, 255/-1=auto JIFFY -> TO phase%)
; =============================================================================
FUNC_FLASH_TICK:
    PUSH DE                     ; preservar SCRAP
    XOR A
    CALL SCRAP_RD               ; L = phase
    LD A, L
    CP 255
    JR Z, @FFT_AUTO
    AND 01h
    JR @FFT_APPLY

@FFT_AUTO:
    LD HL, (JIFFY)
    LD BC, (FLASH_LAST_JF)
    OR A
    SBC HL, BC                  ; HL = ticks transcurridos
    LD A, H
    OR A
    JR NZ, @FFT_TOGGLE          ; >= 256 ticks
    LD A, (TTX_FLAGS)
    BIT 4, A                    ; bit 4: 1=simétrico 1:1 (25/25), 0=3:1 (38/12)
    JR NZ, @FFT_SYM
    LD A, (TTX_FLASH_PH)
    OR A
    LD A, 38
    JR Z, @FFT_CMP
    LD A, 12
    JR @FFT_CMP
@FFT_SYM:
    LD A, 25
@FFT_CMP:
    CP L                        ; threshold vs elapsed
    JR Z, @FFT_TOGGLE
    JR NC, @FFT_RET             ; aún no toca cambiar

@FFT_TOGGLE:
    LD HL, (JIFFY)
    LD (FLASH_LAST_JF), HL
    LD A, (TTX_FLASH_PH)
    XOR 01h

@FFT_APPLY:
    LD B, A
    LD A, (TTX_FLASH_PH)
    CP B
    JR Z, @FFT_RET              ; sin cambio
    LD A, B
    LD (TTX_FLASH_PH), A

    LD A, (TTX_MODE)
    OR A
    JR NZ, @FFT_INTERLACE

    ; Progresivo: alternar R#2 entre 1Fh (Pág 0 ON) y 3Fh (Pág 1 OFF) -> 0% CPU
    LD A, (TTX_FLASH_PH)
    OR A
    LD A, 1Fh
    JR Z, @FFT_R2
    LD A, 3Fh
@FFT_R2:
    LD (RG2SAV), A
    LD B, 2
    CALL VDP_WR_REG
    JR @FFT_RET

@FFT_INTERLACE:
    ; Entrelazado: redibujar solo filas con atributo FLASH activo
    LD HL, ROW_HAS_FL
    LD BC, DIRTY_ROWS
    LD D, TTX_ROWS
    XOR A                       ; E = 0 (¿alguna fila sucia?)
    LD E, A
@FFT_IL_LP:
    LD A, (HL)
    OR A
    JR Z, @FFT_IL_NX
    LD A, 1
    LD (BC), A
    LD E, A
@FFT_IL_NX:
    INC HL
    INC BC
    DEC D
    JR NZ, @FFT_IL_LP
    LD A, E
    OR A
    JR Z, @FFT_RET
    CALL DO_FLUSH

@FFT_RET:
    POP DE                      ; restaurar SCRAP
    LD A, (TTX_FLASH_PH)
    LD L, A
    LD H, 0
    XOR A
    JP SCRAP_WR

; =============================================================================
; E = 16: FUNC_CONFIG (flags -> TO old_flags%)
; bit 0 = auto-flush, bit 1 = charset ES, bit 2 = Viewdata ESC,
; bit 3 = filtro Telnet IAC, bit 4 = flash 1:1
; =============================================================================
FUNC_CONFIG:
    LD A, (TTX_FLAGS)
    LD B, A                     ; B = old_flags
    XOR A
    CALL SCRAP_RD               ; L = new_flags
    LD A, L
    LD (TTX_FLAGS), A
    ; Sincronizar TTX_CHARSET con bit 1
    RRCA
    AND 01h
    LD HL, TTX_CHARSET
    CP (HL)
    LD (HL), A
    JR Z, @FCFG_RET
    ; Si cambió charset, marcar todas las filas sucias
    PUSH BC
    PUSH DE                     ; preservar SCRAP
    CALL MARK_ALL_DIRTY
    POP DE
    POP BC
@FCFG_RET:
    LD L, B
    LD H, 0
    XOR A
    JP SCRAP_WR

; =============================================================================
; E = 14: FUNC_LOAD_FILE (name_addr [0=$&80], skip_hdr -> TO err%, bytes%)
; Carga un archivo .TTX/.M7 (hasta 1000 B) vía DMA_BUF (0080h)
; =============================================================================
FUNC_LOAD_FILE:
    XOR A
    CALL SCRAP_RD               ; HL = name_addr
    PUSH DE                     ; preservar SCRAP (DISK_PREP_PATH usa DE)
    CALL DISK_PREP_PATH
    POP DE

    LD A, 2
    CALL SCRAP_RD               ; HL = skip_hdr
    LD (DK_SKIP), HL

    PUSH DE                     ; guardar SCRAP
    ; Abrir archivo en modo lectura (A = 1)
    LD DE, DMA_BUF
    LD A, 1
    LD C, DOS_OPEN
    CALL BDOS_SAFE
    OR A
    JR Z, @FLF_OPEN_OK

    ; Error al abrir
    POP DE
    LD L, A
    LD H, 0
    XOR A
    CALL SCRAP_WR
    LD HL, 0
    LD A, 2
    JP SCRAP_WR

@FLF_OPEN_OK:
    LD A, B
    LD (DK_HANDLE), A

    ; Saltar skip_hdr si != 0
    LD HL, (DK_SKIP)
    LD A, H
    OR L
    JR Z, @FLF_CLR
    LD A, (DK_HANDLE)
    LD B, A
    XOR A                       ; A = 0 desde inicio
    LD DE, 0                    ; offset alto = 0
    LD C, DOS_SEEK
    CALL BDOS_SAFE

@FLF_CLR:
    ; Inicializar TTX_BUF con espacios (por si el archivo tiene < 1000 B)
    LD HL, TTX_BUF
    LD DE, TTX_BUF + 1
    LD BC, 999
    LD (HL), 20h
    LDIR

    LD HL, TTX_BUF
    LD (DK_PTR), HL
    LD HL, 1000
    LD (DK_REM), HL
    LD HL, 0
    LD (DK_TOTAL), HL
    XOR A
    LD (DK_ERR), A

@FLF_LOOP:
    LD HL, (DK_REM)
    LD A, H
    OR L
    JR Z, @FLF_DONE

    ; chunk = min(128, DK_REM)
    LD DE, 128
    OR A
    SBC HL, DE
    JR NC, @FLF_USE128
    LD HL, (DK_REM)
    JR @FLF_READ
@FLF_USE128:
    LD HL, 128

@FLF_READ:
    LD A, (DK_HANDLE)
    LD B, A
    LD DE, DMA_BUF
    LD C, DOS_READ
    CALL BDOS_SAFE              ; A = err, HL = bytes leídos
    PUSH AF
    LD A, H
    OR L
    JR Z, @FLF_NO_DATA

    ; Copiar HL bytes desde DMA_BUF a (DK_PTR)
    PUSH HL
    LD B, H
    LD C, L
    LD HL, DMA_BUF
    LD DE, (DK_PTR)
    LDIR
    LD (DK_PTR), DE
    POP HL                      ; HL = bytes leídos

    ; DK_TOTAL += HL
    LD DE, (DK_TOTAL)
    ADD HL, DE
    LD (DK_TOTAL), HL

    ; DK_REM = 1000 - DK_TOTAL
    EX DE, HL
    LD HL, 1000
    OR A
    SBC HL, DE
    LD (DK_REM), HL

@FLF_NO_DATA:
    POP AF                      ; A = código de error DOS2
    OR A
    JR Z, @FLF_LOOP
    CP 0C7h                     ; .EOF (normal en MSX-DOS 2)
    JR Z, @FLF_DONE
    LD (DK_ERR), A

@FLF_DONE:
    LD A, (DK_HANDLE)
    LD B, A
    LD C, DOS_CLOSE
    CALL BDOS_SAFE

    CALL MARK_ALL_DIRTY
    CALL DO_FLUSH

    POP DE                      ; restaurar SCRAP
    LD A, (DK_ERR)
    LD L, A
    LD H, 0
    XOR A
    CALL SCRAP_WR
    LD HL, (DK_TOTAL)
    LD A, 2
    JP SCRAP_WR

; =============================================================================
; E = 15: FUNC_SAVE_FILE (name_addr [0=$&80] -> TO err%, bytes%)
; Guarda TTX_BUF (1000 B) a disco vía DMA_BUF (0080h)
; =============================================================================
FUNC_SAVE_FILE:
    XOR A
    CALL SCRAP_RD
    PUSH DE                     ; preservar SCRAP
    CALL DISK_PREP_PATH
    POP DE

    PUSH DE
    LD DE, DMA_BUF
    XOR A                       ; A = 0 crear/sobrescribir
    LD B, 0                     ; atributos normales
    LD C, DOS_CREATE
    CALL BDOS_SAFE
    OR A
    JR Z, @FSF_OPEN_OK

    POP DE
    LD L, A
    LD H, 0
    XOR A
    CALL SCRAP_WR
    LD HL, 0
    LD A, 2
    JP SCRAP_WR

@FSF_OPEN_OK:
    LD A, B
    LD (DK_HANDLE), A
    LD HL, TTX_BUF
    LD (DK_PTR), HL
    LD HL, 1000
    LD (DK_REM), HL
    LD HL, 0
    LD (DK_TOTAL), HL
    XOR A
    LD (DK_ERR), A

@FSF_LOOP:
    LD HL, (DK_REM)
    LD A, H
    OR L
    JR Z, @FSF_DONE

    LD DE, 128
    OR A
    SBC HL, DE
    JR NC, @FSF_USE128
    LD HL, (DK_REM)
    JR @FSF_WRITE
@FSF_USE128:
    LD HL, 128

@FSF_WRITE:
    PUSH HL                     ; guarda chunk
    LD B, H
    LD C, L
    LD HL, (DK_PTR)
    LD DE, DMA_BUF
    LDIR
    LD (DK_PTR), HL
    POP HL                      ; HL = chunk

    LD A, (DK_HANDLE)
    LD B, A
    LD DE, DMA_BUF
    LD C, DOS_WRITE
    CALL BDOS_SAFE              ; A = err, HL = escritos
    OR A
    JR NZ, @FSF_ERR

    LD DE, (DK_TOTAL)
    ADD HL, DE
    LD (DK_TOTAL), HL
    EX DE, HL
    LD HL, 1000
    OR A
    SBC HL, DE
    LD (DK_REM), HL
    JR @FSF_LOOP

@FSF_ERR:
    LD (DK_ERR), A

@FSF_DONE:
    LD A, (DK_HANDLE)
    LD B, A
    LD C, DOS_CLOSE
    CALL BDOS_SAFE

    POP DE
    LD A, (DK_ERR)
    LD L, A
    LD H, 0
    XOR A
    CALL SCRAP_WR
    LD HL, (DK_TOTAL)
    LD A, 2
    JP SCRAP_WR

; Prepara ruta ASCIIZ en DMA_BUF (0080h); HL = 0 usa $&80 convirtiendo CR->0
DISK_PREP_PATH:
    LD A, H
    OR L
    JR NZ, @DPP_COPY
    LD HL, DMA_BUF
    LD B, 64
@DPP_SCAN:
    LD A, (HL)
    OR A
    RET Z
    CP 0Dh
    JR Z, @DPP_TERM
    INC HL
    DJNZ @DPP_SCAN
@DPP_TERM:
    LD (HL), 0
    RET

@DPP_COPY:
    LD DE, DMA_BUF
    LD B, 63
@DPP_LP:
    LD A, (HL)
    OR A
    JR Z, @DPP_END
    CP 0Dh
    JR Z, @DPP_END
    LD (DE), A
    INC HL
    INC DE
    DJNZ @DPP_LP
@DPP_END:
    XOR A
    LD (DE), A
    RET

; =============================================================================
; MOTOR DE TERMINAL MODE 7 + VIEWDATA/PRESTEL + FILTRO TELNET IAC
; Entrada: A = byte recibido
; =============================================================================
TTX_PROC_BYTE:
    LD B, A                     ; B = byte original

    ; 1. Filtro Telnet IAC (si bit 3 de TTX_FLAGS activo)
    LD A, (TTX_FLAGS)
    BIT 3, A
    JR Z, @TPB_NO_IAC

    LD A, (TERM_STATE)
    CP 4
    JR Z, @TPB_IAC_CMD
    CP 5
    JR Z, @TPB_IAC_OPT
    LD A, B
    CP 0FFh                     ; IAC?
    JR NZ, @TPB_NO_IAC
    LD A, 4
    LD (TERM_STATE), A
    RET

@TPB_IAC_CMD:
    LD A, B
    CP 0FFh                     ; FF FF -> literal FF
    JR Z, @TPB_IAC_LIT
    CP 0FBh                     ; WILL/WONT/DO/DONT (FB..FE) tienen 3er byte
    JR C, @TPB_IAC_CLR
    CP 0FFh
    JR NC, @TPB_IAC_CLR
    LD A, 5
    LD (TERM_STATE), A
    RET
@TPB_IAC_OPT:
@TPB_IAC_CLR:
    XOR A
    LD (TERM_STATE), A
    RET
@TPB_IAC_LIT:
    XOR A
    LD (TERM_STATE), A
    ; cae a proceso normal con B = FFh

@TPB_NO_IAC:
    ; 2. Comprobar estados multi-byte (VDU 31, Viewdata ESC, VDU 23)
    LD A, (TERM_STATE)
    OR A
    JR Z, @TPB_NORMAL
    CP 1
    JR Z, @TPB_VDU31_X
    CP 2
    JR Z, @TPB_VDU31_Y
    CP 3
    JR Z, @TPB_VD_ESC
    CP 6
    JR Z, @TPB_VDU23_DATA
    XOR A
    LD (TERM_STATE), A
    RET

@TPB_VDU31_X:
    LD A, B
    CP TTX_COLS
    JR C, @TPB_V31X_OK
    LD A, TTX_COLS - 1
@TPB_V31X_OK:
    LD (TERM_ARG0), A
    LD A, 2
    LD (TERM_STATE), A
    RET

@TPB_VDU31_Y:
    XOR A
    LD (TERM_STATE), A
    LD A, (TERM_ARG0)
    LD (TTX_CUR_X), A
    LD A, B
    CP TTX_ROWS
    JR C, @TPB_V31Y_OK
    LD A, TTX_ROWS - 1
@TPB_V31Y_OK:
    LD (TTX_CUR_Y), A
    JP UPDATE_CURSOR_SPRITE

; Secuencia Viewdata/Prestel: ESC (1Bh) + 40h..5Fh -> 80h..9Fh
@TPB_VD_ESC:
    XOR A
    LD (TERM_STATE), A
    LD A, B
    AND 7Fh
    CP 40h
    RET C
    CP 60h
    RET NC
    AND 1Fh
    OR 80h                      ; Código Teletext 80h..9Fh
    JP TTX_PUT_CELL

; Consumo de 9 bytes de VDU 23 (soporta VDU 23, 1, on/off para ON/OFF)
@TPB_VDU23_DATA:
    LD HL, VDU23_IDX
    LD A, (HL)
    INC (HL)
    OR A
    JR NZ, @TPB_V23_1
    LD A, B
    LD (TERM_ARG0), A           ; subcomando
    RET
@TPB_V23_1:
    CP 1
    JR NZ, @TPB_V23_CHK
    LD A, (TERM_ARG0)
    CP 1                        ; VDU 23, 1, n = cursor ON/OFF
    JR NZ, @TPB_V23_CHK
    LD A, B
    OR A
    JR Z, @TPB_V23_COFF
    LD A, 1
@TPB_V23_COFF:
    LD (TTX_CUR_ON), A
@TPB_V23_CHK:
    LD A, (VDU23_IDX)
    CP 9
    RET C
    XOR A
    LD (TERM_STATE), A
    JP UPDATE_CURSOR_SPRITE

; 3. Estado normal: despachar controles o escribir carácter en celda
@TPB_NORMAL:
    ; Si modo Viewdata activo, normalizar bit 7 salvo 80h..9Fh
    LD A, (TTX_FLAGS)
    BIT 2, A
    JR Z, @TPB_CHK_CTRL
    LD A, B
    CP 80h
    JR C, @TPB_CHK_CTRL
    CP 0A0h
    JR C, @TPB_PUT_DIRECT       ; 80h..9Fh = atributo BBC directo
    AND 7Fh                     ; A0h..FFh -> 20h..7Fh (paridad Viewdata)
    LD B, A

@TPB_CHK_CTRL:
    LD A, B
    CP 20h
    JR C, @TPB_IS_CTRL
    CP 7Fh
    JR NZ, @TPB_NOT_7F
    ; En Viewdata (bit 2 = 1), 7Fh es bloque mosaico sólido (6 sixels), NO DEL
    LD A, (TTX_FLAGS)
    BIT 2, A
    LD A, B                     ; Restaurar A = 7Fh sin alterar flags
    JR NZ, @TPB_PUT_DIRECT
    JR @TPB_DEL
@TPB_NOT_7F:
    CP 80h
    JR C, @TPB_PUT_DIRECT       ; 20h..7Eh imprimible
    CP 0A0h
    JR C, @TPB_PUT_DIRECT       ; 80h..9Fh código Teletext
    ; >= A0h en modo BBC: recortar a 7 bits
    AND 7Fh
    CP 20h
    RET C
@TPB_PUT_DIRECT:
    JP TTX_PUT_CELL

@TPB_DEL:
    ; Borrado hacia atrás (BS + espacio + BS) solo en modo BBC terminal
    CALL CUR_STEP_LEFT
    LD A, (TTX_CUR_Y)
    CALL CALC_ROW_PTR
    LD A, (TTX_CUR_X)
    LD E, A
    LD D, 0
    ADD HL, DE
    LD (HL), 20h
    LD A, (TTX_CUR_Y)
    CALL MARK_ROW_DIRTY
    JP TTX_MAYBE_FLUSH

@TPB_IS_CTRL:
    CP 08h                      ; BS / Cursor Izq
    JR Z, @TPB_BS
    CP 09h                      ; HT / Cursor Der
    JR Z, @TPB_HT
    CP 0Ah                      ; LF / Cursor Abajo
    JR Z, @TPB_LF
    CP 0Bh                      ; VT / Cursor Arriba
    JR Z, @TPB_VT
    CP 0Ch                      ; FF / CLS
    JP Z, DO_CLS
    CP 0Dh                      ; CR
    JR Z, @TPB_CR
    CP 11h                      ; DC1 (Viewdata Cursor ON)
    JR Z, @TPB_VD_CON
    CP 14h                      ; DC4 (Viewdata Cursor OFF)
    JR Z, @TPB_VD_COFF
    CP 17h                      ; VDU 23
    JR Z, @TPB_START_V23
    CP 1Bh                      ; ESC (Viewdata)
    JR Z, @TPB_START_ESC
    CP 1Eh                      ; RS / Home (VDU 30)
    JR Z, @TPB_HOME
    CP 1Fh                      ; US / VDU 31, x, y
    JR Z, @TPB_START_V31
    RET                         ; Otros controles (00..07, etc.): ignorar

@TPB_BS:
    CALL CUR_STEP_LEFT
    JP UPDATE_CURSOR_SPRITE

@TPB_HT:
    CALL CUR_STEP_RIGHT
    JP TTX_MAYBE_FLUSH

@TPB_LF:
    CALL CUR_STEP_DOWN
    JP TTX_MAYBE_FLUSH

@TPB_VT:
    LD A, (TTX_CUR_Y)
    OR A
    JR Z, @TPB_VT_TOP
    DEC A
    LD (TTX_CUR_Y), A
    JP UPDATE_CURSOR_SPRITE
@TPB_VT_TOP:
    ; En Viewdata (24 filas), subir desde fila 0 envuelve a fila 23
    LD A, (TTX_FLAGS)
    BIT 2, A
    RET Z
    LD A, TTX_ROWS - 2
    LD (TTX_CUR_Y), A
    JP UPDATE_CURSOR_SPRITE

@TPB_CR:
    XOR A
    LD (TTX_CUR_X), A
    JP UPDATE_CURSOR_SPRITE

@TPB_VD_CON:
    LD A, (TTX_FLAGS)
    BIT 2, A
    RET Z
    LD A, 1
    LD (TTX_CUR_ON), A
    JP UPDATE_CURSOR_SPRITE

@TPB_VD_COFF:
    LD A, (TTX_FLAGS)
    BIT 2, A
    RET Z
    XOR A
    LD (TTX_CUR_ON), A
    JP UPDATE_CURSOR_SPRITE

@TPB_START_V23:
    LD A, (TTX_FLAGS)
    BIT 2, A
    RET NZ                      ; En Viewdata, 17h no es VDU 23
    XOR A
    LD (VDU23_IDX), A
    LD A, 6
    LD (TERM_STATE), A
    RET

@TPB_START_ESC:
    LD A, (TTX_FLAGS)
    BIT 2, A
    RET Z
    LD A, 3
    LD (TERM_STATE), A
    RET

@TPB_HOME:
    XOR A
    LD (TTX_CUR_X), A
    LD (TTX_CUR_Y), A
    JP UPDATE_CURSOR_SPRITE

@TPB_START_V31:
    LD A, (TTX_FLAGS)
    BIT 2, A
    RET NZ                      ; En Viewdata no existe VDU 31
    LD A, 1
    LD (TERM_STATE), A
    RET

; Escribe byte A en la posición del cursor, marca fila sucia y avanza cursor
TTX_PUT_CELL:
    PUSH AF
    LD A, (TTX_CUR_Y)
    CALL CALC_ROW_PTR
    LD A, (TTX_CUR_X)
    LD E, A
    LD D, 0
    ADD HL, DE
    POP AF
    LD (HL), A
    LD A, (TTX_CUR_Y)
    CALL MARK_ROW_DIRTY
    CALL CUR_STEP_RIGHT
    JP TTX_MAYBE_FLUSH

TTX_MAYBE_FLUSH:
    LD A, (TTX_FLAGS)
    BIT 0, A                    ; ¿auto-flush activo?
    JR Z, @TMF_NO
    CALL DO_FLUSH
@TMF_NO:
    JP UPDATE_CURSOR_SPRITE

CUR_STEP_LEFT:
    LD A, (TTX_CUR_X)
    OR A
    JR Z, @CSL_WRAP
    DEC A
    LD (TTX_CUR_X), A
    RET
@CSL_WRAP:
    LD A, (TTX_CUR_Y)
    OR A
    JR Z, @CSL_TOP
    DEC A
    LD (TTX_CUR_Y), A
    LD A, TTX_COLS - 1
    LD (TTX_CUR_X), A
    RET
@CSL_TOP:
    LD A, (TTX_FLAGS)
    BIT 2, A
    RET Z
    LD A, TTX_ROWS - 2          ; En Viewdata (24 filas), (0,0) -> (39,23)
    LD (TTX_CUR_Y), A
    LD A, TTX_COLS - 1
    LD (TTX_CUR_X), A
    RET

CUR_STEP_RIGHT:
    LD A, (TTX_CUR_X)
    INC A
    CP TTX_COLS
    JR C, @CSR_OK
    XOR A
    LD (TTX_CUR_X), A
    JP CUR_STEP_DOWN
@CSR_OK:
    LD (TTX_CUR_X), A
    RET

CUR_STEP_DOWN:
    LD A, (TTX_CUR_Y)
    INC A
    LD B, A
    LD A, (TTX_FLAGS)
    BIT 2, A
    JR NZ, @CSD_VIEWDATA
    LD A, B
    CP TTX_ROWS                 ; BBC MODE 7: 25 filas (0..24) con scroll
    JR C, @CSD_OK
    LD A, TTX_ROWS - 1
    LD (TTX_CUR_Y), A
    JP DO_SCROLL_UP
@CSD_VIEWDATA:
    LD A, B
    CP TTX_ROWS - 1             ; Viewdata/Prestel: 24 filas (0..23) con wrap
    JR C, @CSD_OK
    XOR A
@CSD_OK:
    LD (TTX_CUR_Y), A
    RET

; Scroll vertical hacia arriba (1 fila): usa HMMM si filas 0..23 estaban limpias
DO_SCROLL_UP:
    ; Desplazar TTX_BUF 960 bytes
    LD HL, TTX_BUF + TTX_COLS
    LD DE, TTX_BUF
    LD BC, 960
    LDIR
    ; Borrar última fila (24)
    LD HL, TTX_BUF + 960
    LD DE, TTX_BUF + 961
    LD BC, TTX_COLS - 1
    LD (HL), 20h
    LDIR

    ; Comprobar si alguna fila 0..23 estaba pendiente de dibujar
    LD HL, DIRTY_ROWS
    LD B, 24
    XOR A
@DSU_CHK:
    OR (HL)
    INC HL
    DJNZ @DSU_CHK
    OR A
    JR NZ, @DSU_ALL_DIRTY

    ; Scroll rápido hardware por HMMM en Página 0 y Página 1
    XOR A
    CALL VDP_SCROLL_PAGE
    LD A, 1
    CALL VDP_SCROLL_PAGE
    CALL VDP_WAIT_CE
    ; Desplazar ROW_HAS_FL 24 bytes
    LD HL, ROW_HAS_FL + 1
    LD DE, ROW_HAS_FL
    LD BC, 24
    LDIR
    XOR A
    LD (ROW_HAS_FL + 24), A
    LD A, 1
    LD (DIRTY_ROWS + 24), A
    RET

@DSU_ALL_DIRTY:
    JP MARK_ALL_DIRTY

; =============================================================================
; GESTIÓN DE FILAS SUCIAS Y PUNTEROS DE FILA
; =============================================================================

; Entrada: A = row (0..24) -> Salida: HL = TTX_BUF + row * 40
CALC_ROW_PTR:
    LD L, A
    LD H, 0
    ADD HL, HL                  ; *2
    ADD HL, HL                  ; *4
    ADD HL, HL                  ; *8
    LD D, H
    LD E, L                     ; DE = row * 8
    ADD HL, HL                  ; *16
    ADD HL, HL                  ; *32
    ADD HL, DE                  ; *40
    LD DE, TTX_BUF
    ADD HL, DE
    RET

; Marca fila A como sucia (y fila A+1 por posible acoplamiento Double Height)
MARK_ROW_DIRTY:
    PUSH HL
    LD L, A
    LD H, 0
    LD DE, DIRTY_ROWS
    ADD HL, DE
    LD (HL), 1
    CP TTX_ROWS - 1
    JR NC, @MRD_END
    INC HL
    LD (HL), 1
@MRD_END:
    POP HL
    RET

MARK_ALL_DIRTY:
    LD HL, DIRTY_ROWS
    LD DE, DIRTY_ROWS + 1
    LD BC, TTX_ROWS - 1
    LD (HL), 1
    LDIR
    RET

; =============================================================================
; RENDERIZADOR DE PANTALLA: DO_FLUSH
; 1) Recalcula mapa Double Height (ROW_IS_BOT[0..24])
; 2) Para cada fila sucia: RESOLVE_ROW -> DRAW_ROW_CACHE (Pág 0 y Pág 1)
; =============================================================================
DO_FLUSH:
    ; Paso 1: calcular ROW_IS_BOT[0..24] en cascada (fidelidad SAA5050)
    LD HL, TTX_BUF
    LD DE, ROW_IS_BOT
    LD B, TTX_ROWS
    LD C, 0                     ; C = prev_was_dh_top
@DF_DH_LP:
    LD A, C
    OR A
    JR Z, @DF_DH_NORM
    ; Esta fila es mitad inferior de la anterior: ignorar sus propios bytes
    LD A, 1
    LD (DE), A
    LD C, 0
    PUSH DE
    LD DE, TTX_COLS
    ADD HL, DE
    POP DE
    JR @DF_DH_NX

@DF_DH_NORM:
    XOR A
    LD (DE), A
    ; Buscar código 0Dh (8Dh) en los 40 bytes de esta fila
    PUSH BC
    LD B, TTX_COLS
    LD C, 0
@DF_SCAN_DH:
    LD A, (HL)
    AND 7Fh
    CP 0Dh                      ; Double Height?
    JR NZ, @DF_SCAN_NX
    LD C, 1
@DF_SCAN_NX:
    INC HL
    DJNZ @DF_SCAN_DH
    LD A, C
    POP BC
    LD C, A

@DF_DH_NX:
    INC DE
    DJNZ @DF_DH_LP

    ; Paso 2: recorrer las 25 filas y renderizar solo las sucias
    XOR A
@DF_ROW_LP:
    LD (CUR_ROW_Y), A
    LD L, A
    LD H, 0
    LD DE, DIRTY_ROWS
    ADD HL, DE
    LD A, (HL)
    OR A
    JR Z, @DF_ROW_NEXT
    LD (HL), 0                  ; limpiar dirty

    LD A, (CUR_ROW_Y)
    CALL RESOLVE_ROW
    CALL DRAW_ROW_CACHE

@DF_ROW_NEXT:
    LD A, (CUR_ROW_Y)
    INC A
    CP TTX_ROWS
    JR C, @DF_ROW_LP
    RET

; =============================================================================
; MÁQUINA DE ESTADOS SERIAL TELETEXT LEVEL 1 / VIEWDATA (RESOLVE_ROW)
; Entrada: A = row (0..24)
; Salida:  ROW_CACHE (40 x 3 bytes) + actualiza ROW_HAS_FL[row]
;   Byte 0: 00h..5Fh = índice glifo alfa; 80h..FFh = mosaico (b6=sep, b5..0=sixels)
;   Byte 1: (BG << 4) | FG
;   Byte 2: b0=FLASH, b1=DOUBLE_H, b2=BOTTOM_HALF
; =============================================================================
RESOLVE_ROW:
    LD (RS_ROW), A
    LD L, A
    LD H, 0
    LD DE, ROW_IS_BOT
    ADD HL, DE
    LD A, (HL)
    LD (RS_IS_BOT), A

    ; Si es mitad inferior, leemos los bytes de la fila (row - 1)
    LD A, (RS_ROW)
    LD B, A
    LD A, (RS_IS_BOT)
    OR A
    LD A, B
    JR Z, @RS_PTR
    DEC A
@RS_PTR:
    CALL CALC_ROW_PTR           ; HL = origen 40 bytes en TTX_BUF

    ; Reinicio obligatorio SAA5050 al inicio de cada fila
    LD A, 7
    LD (RS_FG), A               ; FG = blanco (7)
    XOR A
    LD (RS_BG), A               ; BG = negro (0)
    LD (RS_GRAPH), A            ; Alpha
    LD (RS_FLASH), A            ; Steady
    LD (RS_DH), A               ; Normal height
    LD (RS_SEP), A              ; Contiguous
    LD (RS_CONCEAL), A          ; Visible
    LD (RS_HOLD), A             ; Release graphics
    LD (RS_HELD_SEP), A
    LD (RS_ROW_FL), A           ; Flag si esta fila contiene algún FLASH
    LD A, 20h
    LD (RS_HELD_CH), A          ; Held char = espacio

    LD IX, ROW_CACHE
    LD B, TTX_COLS

@RS_COL_LP:
    PUSH BC
    LD A, (HL)
    INC HL
    AND 7Fh                     ; SAA5050 es de 7 bits (D0..D6)
    CP 20h
    JP NC, @RS_PRINTABLE

    ; --- CÓDIGO DE CONTROL TELETEXT (00h..1Fh) ---
    LD C, A                     ; C = código control

    ; 1) Reglas SET-AT (afectan a ESTA misma celda antes de dibujarla)
    CP 09h                      ; 89h Steady
    JR NZ, @RS_SA1
    XOR A
    LD (RS_FLASH), A
    JR @RS_SA_DONE
@RS_SA1:
    CP 0Ch                      ; 8Ch Normal Height
    JR NZ, @RS_SA2
    LD A, (RS_DH)
    OR A
    JR Z, @RS_SA_DONE
    XOR A
    LD (RS_DH), A
    LD (RS_HELD_SEP), A
    LD A, 20h
    LD (RS_HELD_CH), A
    JR @RS_SA_DONE
@RS_SA2:
    CP 18h                      ; 98h Conceal
    JR NZ, @RS_SA3
    LD A, 1
    LD (RS_CONCEAL), A
    JR @RS_SA_DONE
@RS_SA3:
    CP 19h                      ; 99h Contiguous Graphics
    JR NZ, @RS_SA4
    XOR A
    LD (RS_SEP), A
    JR @RS_SA_DONE
@RS_SA4:
    CP 1Ah                      ; 9Ah Separated Graphics
    JR NZ, @RS_SA5
    LD A, 1
    LD (RS_SEP), A
    JR @RS_SA_DONE
@RS_SA5:
    CP 1Ch                      ; 9Ch Black Background
    JR NZ, @RS_SA6
    XOR A
    LD (RS_BG), A
    JR @RS_SA_DONE
@RS_SA6:
    CP 1Dh                      ; 9Dh New Background (BG = FG)
    JR NZ, @RS_SA7
    LD A, (RS_FG)
    LD (RS_BG), A
    JR @RS_SA_DONE
@RS_SA7:
    CP 1Eh                      ; 9Eh Hold Graphics
    JR NZ, @RS_SA_DONE
    LD A, 1
    LD (RS_HOLD), A

@RS_SA_DONE:
    ; 2) Emitir celda del código de control (espacio o HELD_CH si Hold activo)
    LD A, (RS_GRAPH)
    OR A
    JR Z, @RS_CTRL_SPC
    LD A, (RS_HOLD)
    OR A
    JR Z, @RS_CTRL_SPC
    ; Mostrar HELD_CH con HELD_SEP
    LD A, (RS_HELD_CH)
    LD D, A
    LD A, (RS_HELD_SEP)
    LD E, A
    CALL RS_EMIT_MOSAIC_DE
    JR @RS_SET_AFTER

@RS_CTRL_SPC:
    CALL RS_EMIT_BLANK

@RS_SET_AFTER:
    ; 3) Reglas SET-AFTER (afectan a partir de col + 1)
    LD A, C
    CP 08h
    JR C, @RS_ALPHA_COL         ; 00h..07h Alpha Black..White (incl. Viewdata ESC @)
    JR Z, @RS_SET_FLASH         ; 08h Flash
    CP 0Dh
    JR Z, @RS_SET_DH            ; 0Dh Double Height
    CP 10h
    JP C, @RS_NEXT_COL          ; 0Eh..0Fh reservados
    CP 18h
    JR C, @RS_GRAPH_COL         ; 10h..17h Graphics Black..White (incl. Viewdata ESC P)
    CP 1Fh
    JP NZ, @RS_NEXT_COL
    ; 1Fh Release Graphics
    XOR A
    LD (RS_HOLD), A
    LD (RS_HELD_SEP), A
    LD A, 20h
    LD (RS_HELD_CH), A
    JR @RS_NEXT_COL

@RS_ALPHA_COL:
    LD D, A
    LD A, (RS_GRAPH)
    OR A
    JR Z, @RS_AC_SAME
    XOR A
    LD (RS_GRAPH), A
    LD (RS_HELD_SEP), A
    LD A, 20h
    LD (RS_HELD_CH), A
@RS_AC_SAME:
    LD A, D
    LD (RS_FG), A
    XOR A
    LD (RS_CONCEAL), A
    JR @RS_NEXT_COL

@RS_SET_FLASH:
    LD A, 1
    LD (RS_FLASH), A
    JR @RS_NEXT_COL

@RS_SET_DH:
    LD A, (RS_DH)
    OR A
    JR NZ, @RS_NEXT_COL
    LD A, 1
    LD (RS_DH), A
    XOR A
    LD (RS_HELD_SEP), A
    LD A, 20h
    LD (RS_HELD_CH), A
    JR @RS_NEXT_COL

@RS_GRAPH_COL:
    AND 07h
    LD D, A
    LD A, (RS_GRAPH)
    OR A
    JR NZ, @RS_GC_SAME
    LD A, 1
    LD (RS_GRAPH), A
    XOR A
    LD (RS_HELD_SEP), A
    LD A, 20h
    LD (RS_HELD_CH), A
@RS_GC_SAME:
    LD A, D
    LD (RS_FG), A
    XOR A
    LD (RS_CONCEAL), A
    JR @RS_NEXT_COL

    ; --- CARÁCTER IMPRIMIBLE / MOSAICO (20h..7Fh) ---
@RS_PRINTABLE:
    LD D, A                     ; D = char (20h..7Fh)
    LD A, (RS_GRAPH)
    OR A
    JR Z, @RS_IS_ALPHA
    ; En Graphics: solo bit 5 = 1 (20h..3Fh, 60h..7Fh) es mosaico;
    ; 40h..5Fh son Blast-Through Alphanumerics y NO sobrescriben HELD_CH
    BIT 5, D
    JR Z, @RS_IS_ALPHA

    ; Es mosaico: actualizar HELD_CH y HELD_SEP
    LD A, D
    LD (RS_HELD_CH), A
    LD A, (RS_SEP)
    LD (RS_HELD_SEP), A
    LD E, A
    CALL RS_EMIT_MOSAIC_DE
    JR @RS_NEXT_COL

@RS_IS_ALPHA:
    LD A, D
    SUB 20h                     ; 00h..5Fh (bit 7 = 0)
    CALL RS_EMIT_CODE_A

@RS_NEXT_COL:
    INC IX
    INC IX
    INC IX
    POP BC
    DEC B
    JP NZ, @RS_COL_LP

    ; Guardar si la fila tuvo celdas parpadeantes en ROW_HAS_FL[row]
    LD A, (RS_ROW)
    LD L, A
    LD H, 0
    LD DE, ROW_HAS_FL
    ADD HL, DE
    LD A, (RS_ROW_FL)
    LD (HL), A
    RET

; Helper: convierte D (20h..3Fh/60h..7Fh) y E (sep 0/1) -> código mosaico en A
RS_EMIT_MOSAIC_DE:
    LD A, D
    AND 1Fh                     ; bits 4..0 = TL, TR, ML, MR, BL
    BIT 6, D                    ; bit 6 = BR -> bit 5
    JR Z, @REM_NO_BR
    OR 20h
@REM_NO_BR:
    BIT 0, E                    ; separated?
    JR Z, @REM_CONT
    OR 40h
@REM_CONT:
    OR 80h                      ; bit 7 = 1 (mosaico)
    JR RS_EMIT_CODE_A

; Helper: emite espacio en blanco con el BG actual
RS_EMIT_BLANK:
    XOR A
    LD (IX + 0), A              ; espacio (0)
    LD A, (RS_BG)
    RLCA
    RLCA
    RLCA
    RLCA
    LD (IX + 1), A              ; (BG << 4) | 0
    LD (IX + 2), 0
    RET

; Helper: escribe entrada en (IX+0..+2) aplicando Conceal y Double Height bottom
; Entrada: A = byte 0 (00h..5Fh alfa o 80h..FFh mosaico)
RS_EMIT_CODE_A:
    LD C, A                     ; guarda code
    ; Si Conceal activo y Reveal desactivado -> espacio en blanco
    LD A, (RS_CONCEAL)
    OR A
    JR Z, @REC_NO_CONC
    LD A, (TTX_REVEAL_FL)
    OR A
    JR Z, RS_EMIT_BLANK

@REC_NO_CONC:
    ; Si estamos en fila mitad inferior y esta celda NO es Double Height -> blanco
    LD A, (RS_IS_BOT)
    OR A
    JR Z, @REC_BUILD
    LD A, (RS_DH)
    OR A
    JR Z, RS_EMIT_BLANK

@REC_BUILD:
    LD (IX + 0), C              ; Byte 0 = code
    LD A, (RS_BG)
    RLCA
    RLCA
    RLCA
    RLCA
    LD E, A
    LD A, (RS_FG)
    OR E
    LD (IX + 1), A              ; Byte 1 = (BG << 4) | FG

    ; Byte 2: b0=FLASH, b1=DOUBLE_H, b2=BOTTOM_HALF
    XOR A
    LD E, A
    LD A, (RS_FLASH)
    OR A
    JR Z, @REC_F_DH
    SET 0, E
    LD A, 1
    LD (RS_ROW_FL), A           ; marcar fila con FLASH
@REC_F_DH:
    LD A, (RS_DH)
    OR A
    JR Z, @REC_F_ST
    SET 1, E
    LD A, (RS_IS_BOT)
    OR A
    JR Z, @REC_F_ST
    SET 2, E
@REC_F_ST:
    LD (IX + 2), E
    RET

; =============================================================================
; EMISOR DE SCANLINES SCREEN 7 (DRAW_ROW_CACHE)
; Dibuja los 8 scanlines de CUR_ROW_Y en Página 0 y Página 1
; =============================================================================
DRAW_ROW_CACHE:
    CALL VDP_WAIT_CE
    XOR A
    CALL DRAW_ROW_ON_PAGE       ; Página 0 (Flash ON / Campo Par)
    LD A, 1
    JP DRAW_ROW_ON_PAGE         ; Página 1 (Flash OFF / Campo Impar)

; Entrada: A = página (0 o 1)
DRAW_ROW_ON_PAGE:
    LD (CUR_PAGE), A
    XOR A
@DROP_SCAN_LP:
    LD (CUR_SCAN), A

    ; Y_vram = CUR_ROW_Y * 8 + TTX_Y_TOP + CUR_SCAN
    LD A, (CUR_ROW_Y)
    ADD A, A
    ADD A, A
    ADD A, A
    ADD A, TTX_Y_TOP
    LD HL, CUR_SCAN
    ADD A, (HL)
    LD H, A
    LD L, TTX_X_BYTE0           ; X_byte = 8 (16 px)
    LD A, (CUR_PAGE)
    CALL VDP_SET_WR_SC7_DI      ; entra en DI para ráfaga de 240 bytes

    LD IX, ROW_CACHE
    LD A, TTX_COLS
    LD (CUR_COL_CNT), A

@DROP_COL_LP:
    ; Calcular C00 = (BG<<4)|BG y C11 = (FG<<4)|FG
    LD A, (IX + 1)
    LD B, A                     ; B = (BG<<4)|FG
    AND 0Fh
    LD D, A                     ; D = FG
    RLCA
    RLCA
    RLCA
    RLCA
    OR D
    LD (CUR_C11), A             ; C11 = (FG<<4)|FG

    LD A, B
    AND 0F0h
    LD E, A                     ; E = BG<<4
    RRCA
    RRCA
    RRCA
    RRCA
    OR E
    LD (CUR_C00), A             ; C00 = (BG<<4)|BG

    ; Comprobar ocultación por FLASH
    LD A, (IX + 2)              ; flags
    BIT 0, A
    JR Z, @DROP_NO_FL
    LD A, (TTX_MODE)
    OR A
    JR NZ, @DROP_FL_IL
    ; Progresivo: ocultar en Página 1
    LD A, (CUR_PAGE)
    OR A
    JR NZ, @DROP_EMIT_BLANK
    JR @DROP_NO_FL
@DROP_FL_IL:
    ; Entrelazado: ocultar si TTX_FLASH_PH != 0
    LD A, (TTX_FLASH_PH)
    OR A
    JR NZ, @DROP_EMIT_BLANK

@DROP_NO_FL:
    LD A, (IX + 0)
    OR A                        ; ¿espacio (0)?
    JR Z, @DROP_EMIT_BLANK
    BIT 7, A
    JP NZ, @DROP_MOSAIC

    ; --- ALFANUMÉRICO (code 01h..5Fh) ---
    CALL GET_GLYPH_PTR          ; HL = puntero a 8 bytes del glifo
    CALL CALC_EFF_ROW           ; A = eff_r (0..7)
    LD E, A
    LD D, 0
    ADD HL, DE
    LD B, (HL)                  ; B = C (fila actual 5 bits)

    LD A, (TTX_MODE)
    OR A
    JR NZ, @DROP_ALPHA_IL

    ; Progresivo: emitir 5 bytes (C11/C00) + 1 byte C00 (espaciado)
    LD A, B
    RLCA
    RLCA
    RLCA                        ; bit 4 -> bit 7
    LD B, 5
    LD C, VDP_DATA
    LD HL, (CUR_C00)            ; L = C00, H = C11
@DROP_AP_LP:
    RLCA
    JR C, @DROP_AP_FG
    OUT (C), L                  ; C00
    JR @DROP_AP_NX
@DROP_AP_FG:
    OUT (C), H                  ; C11
    NOP
    NOP
@DROP_AP_NX:
    DJNZ @DROP_AP_LP
    NOP
    NOP
    NOP
    NOP
    OUT (C), L                  ; 6º byte (espaciado 2 px BG)
    JP @DROP_COL_NEXT

; Espacio en blanco rápido: 6 bytes de C00
@DROP_EMIT_BLANK:
    LD A, (CUR_C00)
    LD B, 6
    LD C, VDP_DATA
@DROP_BLK_LP:
    OUT (C), A
    NOP
    NOP
    NOP
    DJNZ @DROP_BLK_LP
    JP @DROP_COL_NEXT

    ; --- ALFANUMÉRICO ENTRELAZADO CON REDONDEO DIAGONAL SAA5050 ---
@DROP_ALPHA_IL:
    ; HL apunta a glyph[eff_r], E = eff_r (0..7), B = C = glyph[eff_r]
    ; Determinar fila vecina N en C:
    LD A, (IX + 2)
    BIT 1, A                    ; ¿Double Height?
    JR NZ, @DROP_IL_DH

    ; Altura normal: Page 0 redondea con eff_r-1, Page 1 con eff_r+1
    LD A, (CUR_PAGE)
    OR A
    JR NZ, @DROP_IL_NEXT_R
@DROP_IL_PREV_R:
    LD A, E
    OR A
    LD C, 0
    JR Z, @DROP_IL_ROUND
    DEC HL
    LD C, (HL)
    JR @DROP_IL_ROUND

@DROP_IL_NEXT_R:
    LD A, E
    CP 7
    LD C, 0
    JR NC, @DROP_IL_ROUND
    INC HL
    LD C, (HL)
    JR @DROP_IL_ROUND

@DROP_IL_DH:
    ; Doble altura: 4 líneas entrelazadas por fila de glifo
    LD A, (CUR_SCAN)
    AND 01h
    LD D, A
    LD A, (CUR_PAGE)
    OR D                        ; ambos 0 -> línea superior de las 4
    JR Z, @DROP_IL_PREV_R
    LD A, (CUR_PAGE)
    AND D                       ; ambos 1 -> línea inferior de las 4
    JR NZ, @DROP_IL_NEXT_R
    LD C, B                     ; líneas centrales: sin redondeo

@DROP_IL_ROUND:
    CALL SAA5050_ROUND          ; B=C, C=N -> D=L_bits, E=R_bits (bits 4..0)

    ; Preparar mini-paleta de 4 combinaciones [C00, C01, C10, C11]
    LD A, (CUR_C00)
    LD (TTX_PAL_4 + 0), A
    LD A, (CUR_C11)
    LD (TTX_PAL_4 + 3), A
    LD A, (IX + 1)              ; (BG<<4)|FG = C01
    LD (TTX_PAL_4 + 1), A
    RLCA
    RLCA
    RLCA
    RLCA                        ; (FG<<4)|BG = C10
    LD (TTX_PAL_4 + 2), A

    ; Alinear bits 4..0 de D y E a los bits 7..3
    SLA D
    SLA D
    SLA D
    SLA E
    SLA E
    SLA E

    LD B, 5
@DROP_IL_OUT:
    XOR A
    SLA D                       ; bit izq -> Carry
    RLA                         ; A = L
    SLA E                       ; bit der -> Carry
    RLA                         ; A = (L << 1) | R (0..3)
    LD HL, TTX_PAL_4
    ADD A, L
    LD L, A
    JR NC, @DROP_IL_NC
    INC H
@DROP_IL_NC:
    LD A, (HL)
    OUT (VDP_DATA), A           ; >35 T-states entre iteraciones -> 100% seguro
    DJNZ @DROP_IL_OUT

    NOP
    NOP
    NOP
    LD A, (CUR_C00)
    OUT (VDP_DATA), A           ; 6º byte (espaciado 2 px BG)
    JP @DROP_COL_NEXT

    ; --- GRÁFICO MOSAICO 6-SIXEL (contiguo / separado) ---
@DROP_MOSAIC:
    CALL CALC_EFF_ROW           ; A = eff_r (0..7)
    LD E, A                     ; E = eff_r
    LD D, (IX + 0)              ; D = 80h | (sep<<6) | sixels(5..0)

    ; Seleccionar par de sixels (Top 0..2, Mid 3..5, Bot 6..7) y detectar hueco sep
    LD A, E
    CP 3
    JR C, @MOS_TOP
    CP 6
    JR C, @MOS_MID
    ; Bottom (6..7): bits 4 (BL) y 5 (BR), hueco en eff_r = 7
    LD A, D
    RRCA
    RRCA
    RRCA
    RRCA
    AND 03h                     ; bits 1..0 = BR, BL
    LD B, A
    LD A, E
    CP 7
    JR @MOS_CHK_GAP

@MOS_TOP:
    LD A, D
    AND 03h                     ; bits 1..0 = TR, TL
    LD B, A
    LD A, E
    CP 2
    JR @MOS_CHK_GAP

@MOS_MID:
    LD A, D
    RRCA
    RRCA
    AND 03h                     ; bits 1..0 = MR, ML
    LD B, A
    LD A, E
    CP 5

@MOS_CHK_GAP:
    ; Z=1 si estamos en la fila de separación vertical
    JR NZ, @MOS_DRAW
    BIT 6, D                    ; ¿mosaico separado?
    JR Z, @MOS_DRAW
    ; En modo entrelazado, el hueco horizontal es solo en Página 1 (1 línea)
    LD A, (TTX_MODE)
    OR A
    JR Z, @MOS_GAP_YES
    LD A, (CUR_PAGE)
    OR A
    JR Z, @MOS_DRAW
@MOS_GAP_YES:
    LD B, 0                     ; ambos sixels apagados en la línea de hueco

@MOS_DRAW:
    ; B bit 0 = sixel izq, B bit 1 = sixel der; D bit 6 = separado
    PUSH BC
    BIT 0, B
    CALL MOS_EMIT_HALF
    POP BC
    BIT 1, B
    CALL MOS_EMIT_HALF

@DROP_COL_NEXT:
    INC IX
    INC IX
    INC IX
    LD HL, CUR_COL_CNT
    DEC (HL)
    JP NZ, @DROP_COL_LP

    EI                          ; Permitir H.TIMI entre scanlines
    LD A, (CUR_SCAN)
    INC A
    CP 8
    JP C, @DROP_SCAN_LP
    RET

; Emite 3 bytes (6 px) de medio mosaico según flag Z (Z=1 apagado, Z=0 encendido)
; D bit 6 = separado
MOS_EMIT_HALF:
    LD C, VDP_DATA
    JR Z, @MEH_OFF
    BIT 6, D
    JR NZ, @MEH_SEP
    ; Contiguo encendido: [C11, C11, C11]
    LD A, (CUR_C11)
    OUT (C), A
    NOP
    NOP
    NOP
    NOP
    NOP
    OUT (C), A
    NOP
    NOP
    NOP
    NOP
    NOP
    OUT (C), A
    RET
@MEH_OFF:
    ; Apagado: [C00, C00, C00]
    LD A, (CUR_C00)
    OUT (C), A
    NOP
    NOP
    NOP
    NOP
    NOP
    OUT (C), A
    NOP
    NOP
    NOP
    NOP
    NOP
    OUT (C), A
    RET
@MEH_SEP:
    ; Separado encendido: [C01, C11, C10] (1 px BG + 4 px FG + 1 px BG)
    LD A, (IX + 1)              ; C01 = (BG<<4)|FG
    OUT (C), A
    LD E, A
    LD A, (CUR_C11)
    NOP
    NOP
    NOP
    OUT (C), A
    LD A, E
    RLCA
    RLCA
    RLCA
    RLCA                        ; C10 = (FG<<4)|BG
    OUT (C), A
    RET

; Calcula fila efectiva eff_r (0..7) según CUR_SCAN y flags Double Height en (IX+2)
CALC_EFF_ROW:
    LD A, (IX + 2)
    BIT 1, A                    ; ¿DOUBLE_H?
    JR Z, @CER_NORM
    LD A, (CUR_SCAN)
    SRL A                       ; 0..3
    BIT 2, (IX + 2)             ; ¿BOTTOM_HALF?
    RET Z
    ADD A, 4                    ; 4..7
    RET
@CER_NORM:
    LD A, (CUR_SCAN)
    RET

; =============================================================================
; REDONDEO DIAGONAL SAA5050 EN PARALELO (5 bits -> pares L/R)
; Entrada: B = C (fila actual, bits 4..0), C = N (fila adyacente)
; Salida:  D = C | L_add, E = C | R_add
; =============================================================================
SAA5050_ROUND:
    LD A, B
    CPL
    AND C
    AND 1Fh
    LD H, A                     ; H = mask = (~C) & N

    LD A, C
    CPL
    AND 1Fh
    AND B                       ; A = C & (~N)
    LD L, A

    ; L_add = mask & ((C & ~N) >> 1)
    SRL A
    AND H
    OR B
    LD D, A

    ; R_add = mask & ((C & ~N) << 1)
    LD A, L
    SLA A
    AND H
    OR B
    LD E, A
    RET

; =============================================================================
; RESOLUCIÓN DE PUNTERO DE GLIFO (UK BBC Micro / ES ETS 300 706)
; Entrada: A = índice (00h..5Fh = char - 20h)
; Salida:  HL = dirección de los 8 bytes del glifo
; =============================================================================
GET_GLYPH_PTR:
    LD B, A                     ; guarda índice
    LD A, (TTX_CHARSET)
    OR A
    JR Z, @GGP_UK

    ; Buscar B en tabla de 13 códigos españoles (ES_CODE_TAB)
    LD HL, ES_CODE_TAB
    LD C, 13
    LD E, 0
@GGP_ES_LP:
    LD A, (HL)
    CP B
    JR Z, @GGP_ES_HIT
    INC HL
    INC E
    DEC C
    JR NZ, @GGP_ES_LP

@GGP_UK:
    LD L, B
    LD H, 0
    ADD HL, HL
    ADD HL, HL
    ADD HL, HL
    LD DE, FONT_UK
    ADD HL, DE
    RET

@GGP_ES_HIT:
    LD L, E
    LD H, 0
    ADD HL, HL
    ADD HL, HL
    ADD HL, HL
    LD DE, FONT_ES
    ADD HL, DE
    RET

; =============================================================================
; TABLAS ESTÁTICAS: PALETA, CURSOR, FUENTE SAA5050 UK (96x8) Y PARCHE ES (13x8)
; =============================================================================

; Paleta Teletexto V9938 (2 bytes/color: (R<<4)|B, G) - 0..7 y espejo 8..15
TTX_PALETTE:
    DEFB 00h, 00h               ; 0: Negro
    DEFB 70h, 00h               ; 1: Rojo
    DEFB 00h, 07h               ; 2: Verde
    DEFB 70h, 07h               ; 3: Amarillo
    DEFB 07h, 00h               ; 4: Azul
    DEFB 77h, 00h               ; 5: Magenta
    DEFB 07h, 07h               ; 6: Cian
    DEFB 77h, 07h               ; 7: Blanco
    DEFB 00h, 00h               ; 8: Negro
    DEFB 70h, 00h               ; 9: Rojo
    DEFB 00h, 07h               ; 10: Verde
    DEFB 70h, 07h               ; 11: Amarillo
    DEFB 07h, 00h               ; 12: Azul
    DEFB 77h, 00h               ; 13: Magenta
    DEFB 07h, 07h               ; 14: Cian
    DEFB 77h, 07h               ; 15: Blanco (sprite cursor)

; Patrones 8x8 del cursor sprite (6 px = 12 px SCREEN 7 = FCh)
CUR_PATTERNS:
    DEFB 00h,00h,00h,00h,00h,00h,0FCh,0FCh  ; Estilo 0: subrayado
    DEFB 0FCh,0FCh,0FCh,0FCh,0FCh,0FCh,0FCh,0FCh ; Estilo 1: bloque

; Índices (char - 20h) sustituidos en ETS 300 706 Español (Opción 5)
ES_CODE_TAB:
    DEFB 03h,04h,20h,3Bh,3Ch,3Dh,3Eh,3Fh,40h,5Bh,5Ch,5Dh,5Eh

; Fuente 5x8 SAA5050 UK BBC Micro (bits 4..0 = izq..der, 96 glifos 20h..7Fh)
FONT_UK:
    DEFB 00h,00h,00h,00h,00h,00h,00h,00h ; 20h ' '
    DEFB 04h,04h,04h,04h,04h,00h,04h,00h ; 21h '!'
    DEFB 0Ah,0Ah,0Ah,00h,00h,00h,00h,00h ; 22h '"'
    DEFB 06h,09h,08h,1Ch,08h,08h,1Fh,00h ; 23h '£' (UK BBC MODE 7)
    DEFB 04h,0Fh,14h,0Eh,05h,1Eh,04h,00h ; 24h '$'
    DEFB 18h,19h,02h,04h,08h,13h,03h,00h ; 25h '%'
    DEFB 0Ch,12h,14h,08h,15h,12h,0Dh,00h ; 26h '&'
    DEFB 04h,04h,08h,00h,00h,00h,00h,00h ; 27h '''
    DEFB 02h,04h,08h,08h,08h,04h,02h,00h ; 28h '('
    DEFB 08h,04h,02h,02h,02h,04h,08h,00h ; 29h ')'
    DEFB 00h,04h,15h,0Eh,15h,04h,00h,00h ; 2Ah '*'
    DEFB 00h,04h,04h,1Fh,04h,04h,00h,00h ; 2Bh '+'
    DEFB 00h,00h,00h,00h,00h,04h,04h,08h ; 2Ch ','
    DEFB 00h,00h,00h,1Fh,00h,00h,00h,00h ; 2Dh '-'
    DEFB 00h,00h,00h,00h,00h,0Ch,0Ch,00h ; 2Eh '.'
    DEFB 00h,01h,02h,04h,08h,10h,00h,00h ; 2Fh '/'
    DEFB 0Eh,11h,13h,15h,19h,11h,0Eh,00h ; 30h '0'
    DEFB 04h,0Ch,04h,04h,04h,04h,0Eh,00h ; 31h '1'
    DEFB 0Eh,11h,01h,02h,04h,08h,1Fh,00h ; 32h '2'
    DEFB 0Eh,11h,01h,06h,01h,11h,0Eh,00h ; 33h '3'
    DEFB 02h,06h,0Ah,12h,1Fh,02h,02h,00h ; 34h '4'
    DEFB 1Fh,10h,1Eh,01h,01h,11h,0Eh,00h ; 35h '5'
    DEFB 06h,08h,10h,1Eh,11h,11h,0Eh,00h ; 36h '6'
    DEFB 1Fh,01h,02h,04h,08h,08h,08h,00h ; 37h '7'
    DEFB 0Eh,11h,11h,0Eh,11h,11h,0Eh,00h ; 38h '8'
    DEFB 0Eh,11h,11h,0Fh,01h,02h,0Ch,00h ; 39h '9'
    DEFB 00h,04h,04h,00h,04h,04h,00h,00h ; 3Ah ':'
    DEFB 00h,04h,04h,00h,04h,04h,08h,00h ; 3Bh ';'
    DEFB 02h,04h,08h,10h,08h,04h,02h,00h ; 3Ch '<'
    DEFB 00h,00h,1Fh,00h,1Fh,00h,00h,00h ; 3Dh '='
    DEFB 08h,04h,02h,01h,02h,04h,08h,00h ; 3Eh '>'
    DEFB 0Eh,11h,01h,02h,04h,00h,04h,00h ; 3Fh '?'
    DEFB 0Eh,11h,17h,15h,17h,10h,0Eh,00h ; 40h '@'
    DEFB 0Eh,11h,11h,1Fh,11h,11h,11h,00h ; 41h 'A'
    DEFB 1Eh,11h,11h,1Eh,11h,11h,1Eh,00h ; 42h 'B'
    DEFB 0Eh,11h,10h,10h,10h,11h,0Eh,00h ; 43h 'C'
    DEFB 1Ch,12h,11h,11h,11h,12h,1Ch,00h ; 44h 'D'
    DEFB 1Fh,10h,10h,1Eh,10h,10h,1Fh,00h ; 45h 'E'
    DEFB 1Fh,10h,10h,1Eh,10h,10h,10h,00h ; 46h 'F'
    DEFB 0Eh,11h,10h,17h,11h,11h,0Fh,00h ; 47h 'G'
    DEFB 11h,11h,11h,1Fh,11h,11h,11h,00h ; 48h 'H'
    DEFB 0Eh,04h,04h,04h,04h,04h,0Eh,00h ; 49h 'I'
    DEFB 07h,02h,02h,02h,02h,12h,0Ch,00h ; 4Ah 'J'
    DEFB 11h,12h,14h,18h,14h,12h,11h,00h ; 4Bh 'K'
    DEFB 10h,10h,10h,10h,10h,10h,1Fh,00h ; 4Ch 'L'
    DEFB 11h,1Bh,15h,15h,11h,11h,11h,00h ; 4Dh 'M'
    DEFB 11h,19h,15h,13h,11h,11h,11h,00h ; 4Eh 'N'
    DEFB 0Eh,11h,11h,11h,11h,11h,0Eh,00h ; 4Fh 'O'
    DEFB 1Eh,11h,11h,1Eh,10h,10h,10h,00h ; 50h 'P'
    DEFB 0Eh,11h,11h,11h,15h,12h,0Dh,00h ; 51h 'Q'
    DEFB 1Eh,11h,11h,1Eh,14h,12h,11h,00h ; 52h 'R'
    DEFB 0Eh,11h,10h,0Eh,01h,11h,0Eh,00h ; 53h 'S'
    DEFB 1Fh,04h,04h,04h,04h,04h,04h,00h ; 54h 'T'
    DEFB 11h,11h,11h,11h,11h,11h,0Eh,00h ; 55h 'U'
    DEFB 11h,11h,11h,11h,11h,0Ah,04h,00h ; 56h 'V'
    DEFB 11h,11h,11h,15h,15h,1Bh,11h,00h ; 57h 'W'
    DEFB 11h,11h,0Ah,04h,0Ah,11h,11h,00h ; 58h 'X'
    DEFB 11h,11h,0Ah,04h,04h,04h,04h,00h ; 59h 'Y'
    DEFB 1Fh,01h,02h,04h,08h,10h,1Fh,00h ; 5Ah 'Z'
    DEFB 00h,04h,08h,1Fh,08h,04h,00h,00h ; 5Bh '←' (UK BBC)
    DEFB 10h,11h,12h,04h,0Bh,02h,07h,00h ; 5Ch '½' (UK BBC)
    DEFB 00h,04h,02h,1Fh,02h,04h,00h,00h ; 5Dh '→' (UK BBC)
    DEFB 04h,0Eh,15h,04h,04h,04h,00h,00h ; 5Eh '↑' (UK BBC)
    DEFB 0Ah,0Ah,1Fh,0Ah,1Fh,0Ah,0Ah,00h ; 5Fh '#' (UK BBC)
    DEFB 00h,00h,00h,1Fh,00h,00h,00h,00h ; 60h '—' (UK BBC)
    DEFB 00h,00h,0Eh,01h,0Fh,11h,0Fh,00h ; 61h 'a'
    DEFB 10h,10h,1Eh,11h,11h,11h,1Eh,00h ; 62h 'b'
    DEFB 00h,00h,0Eh,11h,10h,11h,0Eh,00h ; 63h 'c'
    DEFB 01h,01h,0Fh,11h,11h,11h,0Fh,00h ; 64h 'd'
    DEFB 00h,00h,0Eh,11h,1Fh,10h,0Eh,00h ; 65h 'e'
    DEFB 06h,08h,1Ch,08h,08h,08h,08h,00h ; 66h 'f'
    DEFB 00h,00h,0Fh,11h,11h,0Fh,01h,0Eh ; 67h 'g'
    DEFB 10h,10h,1Eh,11h,11h,11h,11h,00h ; 68h 'h'
    DEFB 04h,00h,0Ch,04h,04h,04h,0Eh,00h ; 69h 'i'
    DEFB 02h,00h,06h,02h,02h,02h,12h,0Ch ; 6Ah 'j'
    DEFB 10h,10h,12h,14h,18h,14h,12h,00h ; 6Bh 'k'
    DEFB 0Ch,04h,04h,04h,04h,04h,0Eh,00h ; 6Ch 'l'
    DEFB 00h,00h,1Ah,15h,15h,15h,15h,00h ; 6Dh 'm'
    DEFB 00h,00h,1Eh,11h,11h,11h,11h,00h ; 6Eh 'n'
    DEFB 00h,00h,0Eh,11h,11h,11h,0Eh,00h ; 6Fh 'o'
    DEFB 00h,00h,1Eh,11h,11h,1Eh,10h,10h ; 70h 'p'
    DEFB 00h,00h,0Fh,11h,11h,0Fh,01h,01h ; 71h 'q'
    DEFB 00h,00h,16h,19h,10h,10h,10h,00h ; 72h 'r'
    DEFB 00h,00h,0Fh,10h,0Eh,01h,1Eh,00h ; 73h 's'
    DEFB 08h,08h,1Ch,08h,08h,09h,06h,00h ; 74h 't'
    DEFB 00h,00h,11h,11h,11h,13h,0Dh,00h ; 75h 'u'
    DEFB 00h,00h,11h,11h,11h,0Ah,04h,00h ; 76h 'v'
    DEFB 00h,00h,11h,11h,15h,15h,0Ah,00h ; 77h 'w'
    DEFB 00h,00h,11h,0Ah,04h,0Ah,11h,00h ; 78h 'x'
    DEFB 00h,00h,11h,11h,11h,0Fh,01h,0Eh ; 79h 'y'
    DEFB 00h,00h,1Fh,02h,04h,08h,1Fh,00h ; 7Ah 'z'
    DEFB 10h,11h,12h,04h,0Ah,0Fh,02h,00h ; 7Bh '¼' (UK BBC)
    DEFB 0Ah,0Ah,0Ah,0Ah,0Ah,0Ah,0Ah,00h ; 7Ch '‖' (UK BBC)
    DEFB 18h,05h,1Ah,04h,0Ah,0Fh,02h,00h ; 7Dh '¾' (UK BBC)
    DEFB 00h,04h,00h,1Fh,00h,04h,00h,00h ; 7Eh '÷' (UK BBC)
    DEFB 1Fh,1Fh,1Fh,1Fh,1Fh,1Fh,1Fh,1Fh ; 7Fh '█' (Bloque sólido)

; Parche de 13 glifos ETS 300 706 Español / Catalán (Opción 5)
FONT_ES:
    DEFB 00h,00h,0Eh,10h,10h,0Eh,04h,0Ch ; 23h 'ç'
    DEFB 04h,0Fh,14h,0Eh,05h,1Eh,04h,00h ; 24h '$'
    DEFB 04h,00h,04h,04h,04h,04h,04h,00h ; 40h '¡'
    DEFB 02h,04h,0Eh,01h,0Fh,11h,0Fh,00h ; 5Bh 'á'
    DEFB 02h,04h,0Eh,11h,1Fh,10h,0Eh,00h ; 5Ch 'é'
    DEFB 02h,04h,0Ch,04h,04h,04h,0Eh,00h ; 5Dh 'í'
    DEFB 02h,04h,0Eh,11h,11h,11h,0Eh,00h ; 5Eh 'ó'
    DEFB 02h,04h,11h,11h,11h,13h,0Dh,00h ; 5Fh 'ú'
    DEFB 04h,00h,04h,08h,10h,11h,0Eh,00h ; 60h '¿'
    DEFB 0Ah,00h,11h,11h,11h,13h,0Dh,00h ; 7Bh 'ü'
    DEFB 0Dh,12h,1Eh,11h,11h,11h,11h,00h ; 7Ch 'ñ'
    DEFB 08h,04h,0Eh,11h,1Fh,10h,0Eh,00h ; 7Dh 'è'
    DEFB 08h,04h,0Eh,01h,0Fh,11h,0Fh,00h ; 7Eh 'à'

; =============================================================================
; VARIABLES Y BUFFERS RESIDENTES EN PAGE 1
; =============================================================================
TTX_MODE:       DEFB 0          ; 0 = 512x212 prog, 1 = 512x424i rounded
TTX_CHARSET:    DEFB 0          ; 0 = UK BBC, 1 = ES ETS 300 706
TTX_FLAGS:      DEFB 1          ; b0=autoflush, b1=ES, b2=Viewdata, b3=IAC, b4=1:1
TTX_REVEAL_FL:  DEFB 0          ; 0 = oculto, 1 = revelado
TTX_FLASH_PH:   DEFB 0          ; 0 = ON, 1 = OFF
TTX_CUR_X:      DEFB 0          ; 0..39
TTX_CUR_Y:      DEFB 0          ; 0..24
TTX_CUR_ON:     DEFB 1          ; 0/1
TTX_CUR_STYLE:  DEFB 0          ; 0 = subrayado, 1 = bloque
TERM_STATE:     DEFB 0          ; 0=norm, 1/2=VDU31, 3=ESC, 4/5=IAC, 6=VDU23
TERM_ARG0:      DEFB 0
VDU23_IDX:      DEFB 0
FLASH_LAST_JF:  DEFW 0

; Variables temporales del renderizador
CUR_ROW_Y:      DEFB 0
CUR_PAGE:       DEFB 0
CUR_SCAN:       DEFB 0
CUR_COL_CNT:    DEFB 0
CUR_C00:        DEFB 0          ; DEBEN ser contiguos (LD HL, (CUR_C00))
CUR_C11:        DEFB 0
TTX_PAL_4:      DEFS 4

; Estado de RESOLVE_ROW
RS_ROW:         DEFB 0
RS_IS_BOT:      DEFB 0
RS_FG:          DEFB 7
RS_BG:          DEFB 0
RS_GRAPH:       DEFB 0
RS_FLASH:       DEFB 0
RS_DH:          DEFB 0
RS_SEP:         DEFB 0
RS_CONCEAL:     DEFB 0
RS_HOLD:        DEFB 0
RS_HELD_CH:     DEFB 20h
RS_HELD_SEP:    DEFB 0
RS_ROW_FL:      DEFB 0

; Estado de I/O disco MSX-DOS 2
DK_HANDLE:      DEFB 0
DK_ERR:         DEFB 0
DK_SKIP:        DEFW 0
DK_PTR:         DEFW 0
DK_REM:         DEFW 0
DK_TOTAL:       DEFW 0

; Comando VDP (R#32..R#46)
VDP_CMD_BUF:    DEFS 15

; Tablas de estado por fila (4 x 25 = 100 bytes contiguos)
DIRTY_ROWS:     DEFS TTX_ROWS
ROW_IS_BOT:     DEFS TTX_ROWS
ROW_HAS_FL:     DEFS TTX_ROWS
ROW_SPARE:      DEFS TTX_ROWS

; Caché de resolución de fila (40 x 3 = 120 bytes)
ROW_CACHE:      DEFS TTX_COLS * 3

; Framebuffer Teletexto canónico 40 x 25 (1000 bytes)
TTX_BUF:        DEFS TTX_COLS * TTX_ROWS

END_OF_DEVICE_HANDLER: