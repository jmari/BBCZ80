; ==============================================================================
; TITULO:   RUTINAS DE DIBUJO Y PRIMITIVAS VDP PARA MSX2
; AUTOR:    COPYRIGHT (C) J.MARI
; VERSION:  2.8 (Modos 5/6/7/8: ACPAGE/DPPAGE, fuente propia 6x8/8x8 80 col, clipping)
; NOTAS:    Parche para BBC BASIC Z80 sobre MSX-DOS 2
;           Basado en Acorn Computers Z80 Tube Version (C) R.T.Russell
; ==============================================================================

; --- Símbolos públicos: Área de parámetros VDP y figuras ---
    PUBLIC  START_X
    PUBLIC  START_Y
    PUBLIC  END_X
    PUBLIC  END_Y
    PUBLIC  MAJ
    PUBLIC  MIN
    PUBLIC  COLOR
    PUBLIC  LINE_FLAGS
    PUBLIC  LOG_OP
    PUBLIC  VDP_CMD
    PUBLIC  P0_X
    PUBLIC  P0_Y
    PUBLIC  P1_X
    PUBLIC  P1_Y
    PUBLIC  P2_X
    PUBLIC  P2_Y
    PUBLIC  ELP_CX
    PUBLIC  ELP_CY
    PUBLIC  ELP_RX
    PUBLIC  ELP_RY

; --- Símbolos públicos: Variables de Viewport, Origen y Paleta ---
    PUBLIC  VDU_GVOX
    PUBLIC  VDU_GVOY
    PUBLIC  VDU_GVXW
    PUBLIC  VDU_GVXH
    PUBLIC  VDU_GVEX
    PUBLIC  VDU_GVEY
    PUBLIC  VDU_ORG_X
    PUBLIC  VDU_ORG_Y
    PUBLIC  VDU_TVOX
    PUBLIC  VDU_TVOY
    PUBLIC  VDU_TVEX
    PUBLIC  VDU_TVEY
    PUBLIC  VDU_TVXW
    PUBLIC  VDU_TVXH
    PUBLIC  PALETTE

; --- Símbolos públicos: Primitivas de dibujo y control VDP ---
    PUBLIC  VDP_EXEC_GENERIC_CMD
    PUBLIC  VDP_PLOT_POINT
    PUBLIC  VDP_READ_POINT
    PUBLIC  VDP_DRAW_LINE
    PUBLIC  VDP_DRAW_STYLED_LINE
    PUBLIC  VDP_RESET_DOT_PATTERN
    PUBLIC  VDP_SET_DOT_PATTERN
    PUBLIC  VDP_FILL_RECT
    PUBLIC  VDP_OUTLINE_RECT
    PUBLIC  VDP_FILL_TRIANGLE
    PUBLIC  VDP_OUTLINE_TRIANGLE
    PUBLIC  VDP_FILL_HLINE
    PUBLIC  VDP_FLOOD_FILL
    PUBLIC  VDP_CLEAR_VIEWPORT
    PUBLIC  VDP_CLEAR_TEXT_WIN
    PUBLIC  VDP_SCROLL_TEXT_WIN
    PUBLIC  VDP_CLEAR_CHAR_CELL
    PUBLIC  VDP_INIT_CURSOR
    PUBLIC  VDP_SET_CURSOR_POS
    PUBLIC  VDP_HIDE_CURSOR
    PUBLIC  VDP_SET_CURSOR_COLOR
    PUBLIC  VDP_SPR_SELECT
    PUBLIC  VDP_SPR_MODE
    PUBLIC  VDP_SPR_SET_PAT
    PUBLIC  VDP_SPR_SHOW
    PUBLIC  VDP_SPR_HIDE
    PUBLIC  VDP_SPR_MOVE_ABS
    PUBLIC  VDP_SPR_MOVE_REL
    PUBLIC  VDP_SPR_LOAD_PAT
    PUBLIC  VDP_SPR_LOAD_COL
    PUBLIC  VDP_TILE_INIT
    PUBLIC  VDP_TILE_CLEAR
    PUBLIC  VDP_TILE_PUT
    PUBLIC  VDP_TILE_DEF_PAT
    PUBLIC  VDP_TILE_DEF_COL
    PUBLIC  VDP_SCROLL_RESET
    PUBLIC  VDP_BTILE_INIT
    PUBLIC  VDP_BTILE_DEF_1BPP
    PUBLIC  VDP_BTILE_DEF_COL
    PUBLIC  VDP_BTILE_DISPATCH
    PUBLIC  VDP_BTILE_PUT8
    PUBLIC  VDP_RESET_UDGS
    PUBLIC  VDP_DEFINE_UDG
    PUBLIC  VDP_GET_CHAR_WIDTH
    PUBLIC  VDP_DRAW_CHAR_V4
    PUBLIC  VDP_DRAW_CHAR_V5
    PUBLIC  VDP_OUTLINE_ELLIPSE
    PUBLIC  VDP_FILL_ELLIPSE
    PUBLIC  VDP_COPY_BLOCK
    PUBLIC  RESET_DEFAULT_PALETTE
    PUBLIC  VDP_DRAW_ARC
    PUBLIC  VDP_FILL_SEGMENT
    PUBLIC  VDP_FILL_SECTOR
    PUBLIC  SET_PALETTE_ENTRY
    PUBLIC  SET_TEXT_COLORS
    PUBLIC  FIND_PHYSICAL_COLOR
    PUBLIC  FIND_LOGICAL_COLOR
    PUBLIC  READ_VDP_STATUS
    PUBLIC  WAIT_VDP_READY
    PUBLIC  VDP_CHK_IN_VP
    

; --- Símbolos públicos: Escalado, cursor, pantalla y utilidades ---
    PUBLIC  SCALE_TEXT_POS
    PUBLIC  SCALE_GRAPHIC_POS
    PUBLIC  PCSR
    PUBLIC  VSCROLL
    PUBLIC  CLS
    PUBLIC  CPL_HL
    PUBLIC  CMP_SIGNED_HL_DE
    PUBLIC  MUL_U16_U16
    PUBLIC  ISQRT_U32

; --- Símbolos externos ---
    ; Nota: Se mantienen en minúsculas por sensibilidad de mayúsculas en luttables.asm
    EXTERN  lut_scale_256
    EXTERN  lut_scale_212

; ==============================================================================
; CONSTANTES DE PUERTOS Y COMANDOS DEL VDP (V9938 / V9958)
; ==============================================================================
RG8SAV              EQU 0FFE7H      ; Copia en RAM del registro VDP R#8
VDP_DATA_PORT       EQU 98H
VDP_CTRL_PORT       EQU 99H
VDP_PALETTE_PORT    EQU 9AH
VDP_INDR_PORT       EQU 9BH

VDP_CMD_POINT       EQU 01000000B   ; 40H - Leer color de un píxel
VDP_CMD_PSET        EQU 01010000B   ; 50H - Dibujar un píxel con operación lógica
VDP_CMD_SRCH        EQU 01100000B   ; 60H - Buscar píxel de borde horizontalmente
VDP_CMD_LINE        EQU 01110000B   ; 70H - Dibujar línea con operación lógica
VDP_CMD_LMMV        EQU 10000000B   ; 80H - Relleno rectangular con operación lógica
VDP_CMD_LMMM        EQU 10010000B   ; 90H - Copia VRAM a VRAM con operación lógica
VDP_CMD_LMMC        EQU 10110000B   ; B0H - Copia CPU a VRAM píxel a píxel
VDP_CMD_HMMM        EQU 11010000B   ; D0H - Copia rápida VRAM a VRAM (opaca)
VDP_CMD_HMMC        EQU 11110000B   ; F0H - Copia rápida CPU a VRAM (empaquetada)
VDP_LOGOP_TIMP      EQU 08H         ; Operación lógica transparente (omite color 0)

; ==============================================================================
; VARIABLES Y RUTINAS DE LA BIOS MSX
; ==============================================================================
LINL40              EQU 0F3AEH      ; Ancho actual en modo texto de 40/80 columnas
RG1SAV              EQU 0F3E0H      ; Copia en RAM del registro VDP R#1
RG2SAV              EQU 0F3E1H      ; Copia en RAM del registro VDP R#2 (Pag. visible)
RG5SAV              EQU 0F3E4H      ; Copia en RAM del registro VDP R#5
RG6SAV              EQU 0F3E5H      ; Copia en RAM del registro VDP R#6
RG11SAV             EQU 0FFEAH      ; Copia en RAM del registro VDP R#11
RG23SAV             EQU 0FFF6H      ; Copia en RAM del registro VDP R#23 (Scroll Y)
RG25SAV             EQU 0FFFAH      ; Copia en RAM del registro VDP R#25 (MSX2+)
RG26SAV             EQU 0FFFBH      ; Copia en RAM del registro VDP R#26 (Scroll X)
RG27SAV             EQU 0FFFCH      ; Copia en RAM del registro VDP R#27 (Scroll X fino)
FORCLR              EQU 0F3E9H      ; Color de primer plano
BAKCLR              EQU 0F3EAH      ; Color de fondo
BDRCLR              EQU 0F3EBH      ; Color del borde
DPPAGE              EQU 0FAF5H      ; Página visible (BIOS MSX2)
ACPAGE              EQU 0FAF6H      ; Página activa / de trabajo (BIOS MSX2)
SCRMOD              EQU 0FCAFH      ; Modo de pantalla actual
MAXROW              EQU 0FCB0H      ; Máximo de filas en modo texto
MAXCOL              EQU 0FCB1H      ; Máximo de columnas en modo texto
GXPOSH              EQU 0FCB3H      ; Posición X previa del cursor gráfico (2 bytes)
GYPOSH              EQU 0FCB5H      ; Posición Y previa del cursor gráfico (2 bytes)
CSRXTP              EQU 0FCB5H      ; Posición X del cursor de texto
CSRYTP              EQU 0FCB6H      ; Posición Y del cursor de texto
GRPACX              EQU 0FCB7H      ; Acumulador gráfico X (2 bytes)
GRPACY              EQU 0FCB9H      ; Acumulador gráfico Y (2 bytes)
CGPNT               EQU 0F91FH      ; Slot (1B) + dir (2B) de la fuente ROM
PATBAS              EQU 0F926H      ; Base de tabla de patrones de sprites (VRAM)
ATRBAS              EQU 0F928H      ; Base de tabla de atributos de sprites (VRAM)
EXPTBL              EQU 0FCC1H      ; Slot de la ROM BIOS principal

RDSLT               EQU 000CH       ; Leer byte de slot (A = slot, HL = dir) -> A
CALSLT              EQU 001CH       ; Llamada inter-slot (IX = dir, IY = slot)
CLS_BIOS            EQU 00C3H       ; Borrado de pantalla por BIOS
FILVRM              EQU 0056H       ; Rellenar VRAM (HL=dir, BC=len, A=dato)
LDIRVM              EQU 005CH       ; Copiar ROM/RAM->VRAM (HL=src, DE=dst, BC=len)
POSIT               EQU 00C6H       ; Posicionar cursor de texto (H = X, L = Y)

; ==============================================================================
; ZONA DE VARIABLES EN RAM (VIEWPORTS, ORIGEN, PALETA Y COMANDOS VDP)
; ==============================================================================

; --- Variables del Viewport gráfico (límites de clipping en pantalla) ---
VDU_GVOX:           DEFW 0000H      ; Límite mínimo X del viewport gráfico
VDU_GVOY:           DEFW 0000H      ; Límite mínimo Y del viewport gráfico
VDU_GVXW:           DEFW 0000H      ; Ancho físico de pantalla en píxeles (256/512)
VDU_GVXH:           DEFW 0000H      ; Alto físico de pantalla en píxeles (192/212)
VDU_GVEX:           DEFW 0000H      ; Límite máximo X del viewport gráfico
VDU_GVEY:           DEFW 0000H      ; Límite máximo Y del viewport gráfico

; --- Origen gráfico desplazable por VDU 29 (ORIGIN x, y) en píxeles escalados ---
VDU_ORG_X:          DEFW 0000H      ; Desplazamiento X del origen (crece a derecha)
VDU_ORG_Y:          DEFW 0000H      ; Desplazamiento Y del origen (crece hacia arriba)

; --- Variables del Viewport de texto ---
VDU_TVOX:           DEFB 00H        ; Columna izquierda del viewport de texto
VDU_TVOY:           DEFB 00H        ; Fila superior del viewport de texto
VDU_TVEX:           DEFB 1FH        ; Columna derecha del viewport de texto
VDU_TVEY:           DEFB 19H        ; Fila inferior del viewport de texto
VDU_TVXW:           DEFB 20H        ; Máximo de columnas del modo actual (32/40/80)
VDU_TVXH:           DEFB 1AH        ; Máximo de filas del modo actual (24/26)

; --- Copia de la paleta en RAM (Byte 0: LLLLGGGG, Byte 1: 0RRR0BBB) ---
PALETTE:
    DEFB 00000000B, 00000000B   ;  0: Transparente / Negro (0,0,0)
    DEFB 00010000B, 00000000B   ;  1: Negro                (0,0,0)
    DEFB 00100110B, 00010001B   ;  2: Verde medio          (1,6,1)
    DEFB 00110111B, 00110011B   ;  3: Verde claro          (3,7,3)
    DEFB 01000001B, 00010111B   ;  4: Azul oscuro          (1,1,7)
    DEFB 01010011B, 00100111B   ;  5: Azul claro           (2,3,7)
    DEFB 01100001B, 01010001B   ;  6: Rojo oscuro          (5,1,1)
    DEFB 01110110B, 00100111B   ;  7: Cian                 (2,6,7)
    DEFB 10000001B, 01110001B   ;  8: Rojo medio           (7,1,1)
    DEFB 10010011B, 01110011B   ;  9: Rojo claro           (7,3,3)
    DEFB 10100110B, 01100001B   ; 10: Amarillo oscuro      (6,6,1)
    DEFB 10110110B, 01100100B   ; 11: Amarillo claro       (6,6,4)
    DEFB 11000100B, 00010001B   ; 12: Verde oscuro         (1,4,1)
    DEFB 11010010B, 01100101B   ; 13: Magenta              (6,2,5)
    DEFB 11100101B, 01010101B   ; 14: Gris                 (5,5,5)
    DEFB 11110111B, 01110111B   ; 15: Blanco               (7,7,7)


; --- Copia inmutable de la paleta por defecto (usada por VDU 20) ---
DEFAULT_PALETTE:
    DEFB 00000000B, 00000000B   ;  0: Transparente / Negro (0,0,0)
    DEFB 00010000B, 00000000B   ;  1: Negro                (0,0,0)
    DEFB 00100110B, 00010001B   ;  2: Verde medio          (1,6,1)
    DEFB 00110111B, 00110011B   ;  3: Verde claro          (3,7,3)
    DEFB 01000001B, 00010111B   ;  4: Azul oscuro          (1,1,7)
    DEFB 01010011B, 00100111B   ;  5: Azul claro           (2,3,7)
    DEFB 01100001B, 01010001B   ;  6: Rojo oscuro          (5,1,1)
    DEFB 01110110B, 00100111B   ;  7: Cian                 (2,6,7)
    DEFB 10000001B, 01110001B   ;  8: Rojo medio           (7,1,1)
    DEFB 10010011B, 01110011B   ;  9: Rojo claro           (7,3,3)
    DEFB 10100110B, 01100001B   ; 10: Amarillo oscuro      (6,6,1)
    DEFB 10110110B, 01100100B   ; 11: Amarillo claro       (6,6,4)
    DEFB 11000100B, 00010001B   ; 12: Verde oscuro         (1,4,1)
    DEFB 11010010B, 01100101B   ; 13: Magenta              (6,2,5)
    DEFB 11100101B, 01010101B   ; 14: Gris                 (5,5,5)
    DEFB 11110111B, 01110111B   ; 15: Blanco               (7,7,7)



; --- Variables de Sprites Hardware MSX2 (Sprites 0..30; Sprite 31 = Cursor) ---
SPR_ACTIVE:         DEFB 00H        ; Sprite seleccionado actualmente (0..30)
SPR_CUR_PAT:        DEFB 00H        ; Patrón activo para VDU 23, 28 (0..254)
SPR_COL_ROW:        DEFB 00H        ; Offset de fila de color (0 u 8) para VDU 23, 29
TILE_LAST_COD:      DEFB 32         ; Ultimo tile definido por VDU 23 (para VDU 23,30)
SPR_VRAM_A16:       DEFB 00H        ; Bit 2 de R#14 (00h o 04h para sprites en P1 S7/S8)
BTILE_LAST_PAT:     DEFS 8          ; Copia del ultimo patron 1bpp (para VDU 23,30 y 31,5)
BTILE_TMP_CMD:      DEFB 00H        ; Comando VDP temporal (HMMM/LMMM/LMMC/HMMC)
BTILE_TMP_ID:       DEFB 00H        ; Indice de tile temporal
BTILE_TMP_SZ:       DEFB 00H        ; 0 = 8x8, 1 = 16x16
BTILE_TMP_BPT:      DEFW 0000H      ; Bytes por tile empaquetado
BTILE_TMP_COL:      DEFB 00H        ; Color de relleno en scroll blitter
BTILE_TMP_PX:       DEFW 0000H      ; Desplazamiento en pixeles para scroll blitter
SPR_X:              DEFS 31         ; Posición X en rejilla sprite (0..255)
SPR_Y:              DEFS 31         ; Posición Y en pantalla (0..211)
SPR_PAT:            DEFS 31         ; Número de patrón asignado (0..254)
SPR_VIS:            DEFS 31         ; Visibilidad (0 = oculto, 1 = visible)

; --- Tabla de caracteres redefinibles UDG (VDU 23, 224..255) ---
UDG_DEFINED:        DEFS 4          ; Máscara de 32 bits (1 = UDG definido)
UDG_BITMAPS:        DEFS 256        ; 32 caracteres x 8 bytes por patrón
UDG_CUR_X:          DEFW 0
UDG_CUR_Y:          DEFW 0
CHAR_WIDTH:         DEFB 8          ; Ancho de glifo activo (6 en S6/S7, 8 en S5/S8)
CHAR_GLYPH_BUF      EQU BTILE_PXBUF + 64 ; Buffer 8 bytes para glifo 1bpp desde ROM


; --- Variables y pila en RAM para Flood Fill (PLOT 128..143) ---
FF_STACK_SIZE       EQU 256         ; 64 semillas x 4 bytes (X, Y)
BTILE_PXBUF:
FF_STACK:           DEFS FF_STACK_SIZE
FF_STACK_END:
FF_SP:              DEFW 0          ; Puntero actual en FF_STACK
FF_MODE:            DEFB 0          ; 0 = hasta no-fondo (128..135), 1 = hasta FG (136..143)
FF_REF_COLOR:       DEFB 0          ; Color de referencia para SRCH / comparación
FF_X:               DEFW 0          ; Semilla X actual
FF_Y:               DEFW 0          ; Semilla Y actual
FF_XL:              DEFW 0          ; Límite izquierdo del tramo actual
FF_XR:              DEFW 0          ; Límite derecho del tramo actual
FF_SCAN_Y:          DEFW 0          ; Fila vecina en escaneo (Y-1 o Y+1)
FF_CUR_X:           DEFW 0          ; X actual durante escaneo de fila vecina
FF_IN_SPAN:         DEFB 0          ; 1 si estamos dentro de un tramo rellenable

; --- Variables internas de copia de bloque (VDP_COPY_BLOCK / LMMM) ---
BLK_SX:             DEFW 0
BLK_SY:             DEFW 0
BLK_DX:             DEFW 0
BLK_DY:             DEFW 0
BLK_NX:             DEFW 0
BLK_NY:             DEFW 0
BLK_ARG:            DEFB 0

; --- Bloque de trabajo para comandos VDP ---
START_X:            DEFW 50
START_Y:            DEFW 50
END_X:              DEFW 200
END_Y:              DEFW 150
MAJ:                DEFW 150
MIN:                DEFW 100
COLOR:              DEFB 0
LINE_FLAGS:         DEFB 0
LOG_OP:             DEFB 0
VDP_CMD:            DEFB 0

; --- Posición actual de desplazamiento vertical por hardware ---
SCROLL_Y_POS:       DEFB 00H

; --- Vértices de trabajo para triángulos y rectángulos ---
P0_X:               DEFW 0
P0_Y:               DEFW 0
P1_X:               DEFW 0
P1_Y:               DEFW 0
P2_X:               DEFW 0
P2_Y:               DEFW 0


; --- Variables de líneas punteadas (VDU 23, 6) y Bresenham (PLOT 8..63) ---
DOT_PATTERN:        DEFB 0AAH, 0AAH, 0AAH, 0AAH, 0AAH, 0AAH, 0AAH, 0AAH
DOT_INDEX:          DEFB 00H        ; Posición actual en el patrón (0..63)
LINE_STYLE:         DEFB 00H        ; Bits 3=sin fin, 4=punteada, 5=sin inicio
BR_X:               DEFW 0
BR_Y:               DEFW 0
BR_DX:              DEFW 0
BR_NEG_DY:          DEFW 0
BR_SX:              DEFW 0
BR_SY:              DEFW 0
BR_ERR:             DEFW 0
BR_E2:              DEFW 0
BR_IS_FIRST:        DEFB 0

; --- Variables internas de recorte de líneas (Cohen-Sutherland) ---
CLIP_X0:            DEFW 0
CLIP_Y0:            DEFW 0
CLIP_X1:            DEFW 0
CLIP_Y1:            DEFW 0
CLIP_NEW_X:         DEFW 0
CLIP_NEW_Y:         DEFW 0
CLIP_CODE0:         DEFB 0
CLIP_CODE1:         DEFB 0
CLIP_COUT:          DEFB 0
MUL_SIGN:           DEFB 0


; --- Parámetros y variables internas del motor de elipses (Zingl 32 bits) ---
ELP_CX:             DEFW 0
ELP_CY:             DEFW 0
ELP_RX:             DEFW 0
ELP_RY:             DEFW 0
ELP_X:              DEFW 0
ELP_Y:              DEFW 0
ELP_FILL_MODE:      DEFB 0
ELP_STEP_FLAGS:     DEFB 0
ELP_A2:             DEFS 4
ELP_B2:             DEFS 4
ELP_2A2:            DEFS 4
ELP_2B2:            DEFS 4
ELP_DX:             DEFS 4
ELP_DY:             DEFS 4
ELP_ERR:            DEFS 4
ELP_E2:             DEFS 4
ELP_TMP32:          DEFS 4
SQRT_REM:           DEFS 4
SQRT_RES:           DEFW 0


; --- Variables internas para arcos, segmentos y sectores (PLOT 160..183) ---
ARC_SX:             DEFW 0      ; Vector inicio X (normalizado, lógico)
ARC_SY:             DEFW 0      ; Vector inicio Y (lógico, crece hacia arriba)
ARC_EX:             DEFW 0      ; Vector fin X (normalizado, lógico)
ARC_EY:             DEFW 0      ; Vector fin Y (lógico, crece hacia arriba)
ARC_CDX:            DEFW 0      ; Vector cuerda X = E'.x - S.x (segmentos)
ARC_CDY:            DEFW 0      ; Vector cuerda Y = E'.y - S.y (segmentos)
ARC_R:              DEFW 0      ; Radio del círculo (en unidades Y)
ARC_R2:             DEFS 4      ; R * R (32 bits)
ARC_V:              DEFW 0      ; Coordenada Y lógica actual (-R..+R)
ARC_W:              DEFW 0      ; Semiancho horizontal del círculo en ARC_V
ARC_U:              DEFW 0      ; Coordenada X lógica candidata
ARC_REFLEX:         DEFB 0      ; 0 = arco <= 180, 1 = arco > 180, 2 = 360 completo
ARC_MODE:           DEFB 0      ; 0 = arco hueco, 1 = segmento, 2 = sector
ARC_L1:             DEFW 0      ; Intervalo 1 izquierda
ARC_R1:             DEFW 0      ; Intervalo 1 derecha
ARC_L2:             DEFW 0      ; Intervalo 2 izquierda
ARC_R2_INT:         DEFW 0      ; Intervalo 2 derecha
ARC_V1_OK:          DEFB 0      ; 1 si intervalo 1 es válido
ARC_V2_OK:          DEFB 0      ; 1 si intervalo 2 es válido
ARC_C1:             DEFS 4      ; Temporal 32 bits para producto vectorial
ARC_C2:             DEFS 4      ; Temporal 32 bits para producto vectorial

; --- Variables internas de rasterizado de triángulos ---
SCAN_Y0:            DEFW 0

; Estructura de rastreo de bordes Bresenham (12 bytes por borde):
;   +0: Current_X (DEFW) - Coordenada X actual
;   +2: Abs_DX    (DEFW) - Incremento de error |DX|
;   +4: Error_Acc (DEFW) - Acumulador de error actual
;   +6: DY        (DEFW) - Altura del tramo (Delta Y)
;   +8: Reservado (DEFW)
;  +10: Sign_X    (DEFW) - Dirección del paso en X (+1 o -1)
EDGE_LONG:          DEFS 12
EDGE_ACTIVE:        DEFS 12


; ==============================================================================
; UTILIDADES MATEMATICAS DE 16 Y 32 BITS
; ==============================================================================

; ------------------------------------------------------------------------------
; CPL_HL: Calcula el complemento a 2 de HL (HL = -HL)
; Destruye: AF
; ------------------------------------------------------------------------------
CPL_HL:
    LD      A, L
    CPL
    LD      L, A
    LD      A, H
    CPL
    LD      H, A
    INC     HL
    RET

; ------------------------------------------------------------------------------
; CPL_DE: Calcula el complemento a 2 de DE (DE = -DE)
; Destruye: AF
; ------------------------------------------------------------------------------
CPL_DE:
    LD      A, E
    CPL
    LD      E, A
    LD      A, D
    CPL
    LD      D, A
    INC     DE
    RET

; ------------------------------------------------------------------------------
; CMP_SIGNED_HL_DE: Compara HL con DE en complemento a 2 (16 bits con signo)
; Salida:   Carry = 1 si HL < DE
;           Carry = 0 si HL >= DE
;           Zero  = 1 si HL == DE
; Preserva: HL, DE, BC
; ------------------------------------------------------------------------------
CMP_SIGNED_HL_DE:
    PUSH    HL
    PUSH    DE
    LD      A, H
    XOR     80H
    LD      H, A
    LD      A, D
    XOR     80H
    LD      D, A
    OR      A                   ; Limpiar Carry antes de restar
    SBC     HL, DE
    POP     DE
    POP     HL
    RET

; ------------------------------------------------------------------------------
; MUL_U16_U16: Multiplicación sin signo de 16 x 16 -> 32 bits
; Entrada:  DE = multiplicador, BC = multiplicando
; Salida:   HL:DE = producto de 32 bits (HL = parte alta, DE = parte baja)
; Destruye: AF
; ------------------------------------------------------------------------------
MUL_U16_U16:
    LD      HL, 0
    LD      A, 16
@LOOP:
    BIT     0, E
    JR      Z, @NO_ADD
    ADD     HL, BC              ; Carry recibe el bit 16 de la suma
    JR      @SHIFT
@NO_ADD:
    OR      A                   ; Limpiar Carry antes de desplazar (preserva A)
@SHIFT:
    RR      H
    RR      L
    RR      D
    RR      E
    DEC     A
    JR      NZ, @LOOP
    RET

; ------------------------------------------------------------------------------
; DIV_U32_U16: División sin signo de 32 / 16 -> 16 bits
; Entrada:  HL:DE = dividendo de 32 bits, BC = divisor de 16 bits (BC > 0)
; Salida:   DE = cociente de 16 bits, HL = resto de 16 bits
; Destruye: AF
; ------------------------------------------------------------------------------
DIV_U32_U16:
    LD      A, 16
@LOOP:
    SLA     E
    RL      D
    RL      L
    RL      H
    JR      C, @SUB_FORCE       ; Si hubo acarreo en H, 1:HL >= BC siempre
    OR      A
    SBC     HL, BC
    JR      NC, @SET_BIT
    ADD     HL, BC              ; Restaurar resto si HL < BC
    JR      @NEXT_BIT
@SUB_FORCE:
    OR      A
    SBC     HL, BC
@SET_BIT:
    INC     E                   ; Activar bit 0 del cociente (SLA dejó bit 0 = 0)
@NEXT_BIT:
    DEC     A
    JR      NZ, @LOOP
    RET

; ------------------------------------------------------------------------------
; MUL_DIV_SIGNED: Calcula HL = (DE * HL) / BC con signo en aritmética de 32 bits
; Entrada:  DE = factor A, HL = factor B, BC = divisor C (BC != 0)
; Salida:   HL = resultado con signo truncado hacia cero
; Destruye: AF, BC, DE
; ------------------------------------------------------------------------------
MUL_DIV_SIGNED:
    XOR     A
    LD      (MUL_SIGN), A

    ; Normalizar signo de DE
    BIT     7, D
    JR      Z, @DE_POS
    CALL    CPL_DE
    LD      A, (MUL_SIGN)
    XOR     1
    LD      (MUL_SIGN), A
@DE_POS:
    ; Normalizar signo de HL
    BIT     7, H
    JR      Z, @HL_POS
    CALL    CPL_HL
    LD      A, (MUL_SIGN)
    XOR     1
    LD      (MUL_SIGN), A
@HL_POS:
    ; Normalizar signo de BC
    BIT     7, B
    JR      Z, @BC_POS
    PUSH    HL
    LD      H, B
    LD      L, C
    CALL    CPL_HL
    LD      B, H
    LD      C, L
    POP     HL
    LD      A, (MUL_SIGN)
    XOR     1
    LD      (MUL_SIGN), A
@BC_POS:
    PUSH    BC                  ; Guardar divisor |BC|
    LD      B, H
    LD      C, L                ; BC = |HL|
    CALL    MUL_U16_U16         ; HL:DE = |DE| * |HL|
    POP     BC                  ; Recuperar divisor |BC|
    CALL    DIV_U32_U16         ; DE = cociente, HL = resto
    EX      DE, HL              ; HL = cociente absoluto

    LD      A, (MUL_SIGN)
    OR      A
    RET     Z
    JP      CPL_HL              ; Negar resultado si el signo final es negativo


; ==============================================================================
; CONTROL DE REGISTROS, ESTADO Y PALETA DEL VDP
; ==============================================================================

; ------------------------------------------------------------------------------
; WAIT_VDP_READY: Espera a que el VDP termine el comando en curso (bit CE en S#2)
; Destruye: AF
; ------------------------------------------------------------------------------
WAIT_VDP_READY:
    LD      A, 2
    DI
    OUT     (VDP_CTRL_PORT), A  ; Seleccionar registro de estado S#2
    LD      A, 128 + 15
    OUT     (VDP_CTRL_PORT), A
    IN      A, (VDP_CTRL_PORT)
    RRA                         ; Bit 0 (CE) pasa al flag Carry
    LD      A, 0                ; Restaurar S#0 para las interrupciones de BIOS
    OUT     (VDP_CTRL_PORT), A
    LD      A, 128 + 15
    EI
    OUT     (VDP_CTRL_PORT), A
    JP      C, WAIT_VDP_READY
    RET

; ------------------------------------------------------------------------------
; READ_VDP_STATUS: Lee el registro de estado del VDP indicado en A
; Entrada:  A = Número de registro de estado (S#0..S#9)
; Salida:   A = Valor leído (deja S#0 restaurado al salir)
; Destruye: AF, AF'
; ------------------------------------------------------------------------------
READ_VDP_STATUS:
    DI
    OUT     (VDP_CTRL_PORT), A
    LD      A, 128 + 15
    OUT     (VDP_CTRL_PORT), A
    IN      A, (VDP_CTRL_PORT)
    EX      AF, AF'
    XOR     A                   ; Restaurar S#0 por defecto
    OUT     (VDP_CTRL_PORT), A
    LD      A, 128 + 15
    EI
    OUT     (VDP_CTRL_PORT), A
    EX      AF, AF'
    RET

; ------------------------------------------------------------------------------
; WRITE_VDP_REG: Escribe un valor en un registro del VDP
; Entrada:  L = Valor a escribir, H = Registro + 80H
; Destruye: AF
; ------------------------------------------------------------------------------
WRITE_VDP_REG:
    LD      A, L
    DI
    OUT     (VDP_CTRL_PORT), A
    LD      A, H
    OUT     (VDP_CTRL_PORT), A
    EI
    RET

; ------------------------------------------------------------------------------
; SET_TEXT_COLORS: Actualiza R#7 del VDP (colores de texto/borde)
; Entrada:  A = (Foreground << 4) | Background
; Destruye: AF
; ------------------------------------------------------------------------------
SET_TEXT_COLORS:
    DI
    OUT     (VDP_CTRL_PORT), A
    LD      A, 128 + 7
    EI
    OUT     (VDP_CTRL_PORT), A
    RET

; ------------------------------------------------------------------------------
; SET_PALETTE_ENTRY: Programa un registro físico de paleta del VDP desde PALETTE
; Entrada:  A = Color físico (R#16), E = Indice en la tabla PALETTE
; Destruye: AF, BC, DE, IX
; ------------------------------------------------------------------------------
SET_PALETTE_ENTRY:
    DI
    OUT     (VDP_CTRL_PORT), A
    LD      A, 128 + 16
    OUT     (VDP_CTRL_PORT), A  ; R#16 := Número de color físico
    LD      C, VDP_PALETTE_PORT
    SLA     E
    LD      D, 0
    LD      IX, PALETTE
    ADD     IX, DE
    LD      A, (IX+1)
    OUT     (C), A              ; Enviar componentes Rojo y Azul (0RRR0BBB)
    LD      A, (IX+0)
    AND     00001111B
    EI
    OUT     (C), A              ; Enviar componente Verde (00000GGG)
    RET

; ------------------------------------------------------------------------------
; FIND_LOGICAL_COLOR: Busca el color lógico asociado a un color físico
; Entrada:  A = Color físico (0..15)
; Salida:   A = Color lógico (0..15)
; Destruye: AF, B, E, HL
; ------------------------------------------------------------------------------
FIND_LOGICAL_COLOR:
    LD      B, 15
    RLA
    RLA
    RLA
    RLA
    AND     11110000B
    LD      E, A
    LD      HL, PALETTE
@LOOP:
    LD      A, (HL)
    AND     11110000B
    CP      E
    JR      Z, @EXIT_LOOP
    INC     HL
    INC     HL
    DJNZ    @LOOP
@EXIT_LOOP:
    LD      A, 15
    SUB     B
    RET

; ------------------------------------------------------------------------------
; FIND_PHYSICAL_COLOR: Obtiene el color físico asociado a un color lógico
; Entrada:  A = Color lógico (0..15)
; Salida:   A = Color físico (0..15)
; Preserva: BC, DE, HL
; ------------------------------------------------------------------------------
FIND_PHYSICAL_COLOR:
    PUSH    HL
    AND     0FH                 ; Asegurar rango 0..15
    ADD     A, A                ; Multiplicar índice por 2 (2 bytes por entrada)
    LD      HL, PALETTE
    ADD     A, L
    LD      L, A
    ADC     A, H
    SUB     L
    LD      H, A
    LD      A, (HL)
    RRA
    RRA
    RRA
    RRA
    AND     0FH
    POP     HL
    RET


; ==============================================================================
; PRIMITIVAS DE DIBUJO EN BAJO NIVEL (VDP)
; ==============================================================================

; ------------------------------------------------------------------------------
; VDP_EXEC_GENERIC_CMD: Ejecuta comandos VDP parametrizados (LINE, LMMV, SRCH)
; Entrada:  Variables START_X, START_Y, END_X, END_Y, COLOR, LOG_OP y VDP_CMD
; Destruye: AF, BC, DE, HL
; ------------------------------------------------------------------------------
VDP_SET_R17:
    DI
    OUT     (VDP_CTRL_PORT), A
    LD      A, 128 + 17
    OUT     (VDP_CTRL_PORT), A
    RET

; ------------------------------------------------------------------------------
; VDP_GET_ACT_PAGE: Devuelve en A la página de trabajo ACPAGE enmascarada al modo
;   SCREEN 5/6 -> 0..3 (AND 03H) | SCREEN 7/8 -> 0..1 (AND 01H)
; Preserva: BC, DE, HL, IX, IY
; ------------------------------------------------------------------------------
VDP_GET_ACT_PAGE:
    LD      A, (SCRMOD)
    CP      7
    LD      A, (ACPAGE)         ; LD no altera flags -> Carry sigue de CP 7
    JR      C, @GP_56
    AND     01H                 ; SCREEN 7/8: 2 páginas (0..1)
    RET
@GP_56:
    AND     03H                 ; SCREEN 5/6: 4 páginas (0..3)
    RET

VDP_OUT_Y_DE:
    OUT     (C), E              ; Y bajo
    CALL    VDP_GET_ACT_PAGE
    ADD     A, D
    OUT     (C), A              ; Y alto + ACPAGE (enmascarado al modo)
    RET

; ------------------------------------------------------------------------------
; VDP_CHK_IN_VP: Comprueba si (DE = X, HL = Y) está dentro del viewport gráfico
; Salida:   Carry = 0 si dentro, Carry = 1 si fuera
; Destruye: AF, DE, HL
; ------------------------------------------------------------------------------
VDP_CHK_IN_VP:
    PUSH    HL
    EX      DE, HL              ; HL = X
    LD      DE, (VDU_GVOX)
    CALL    CMP_SIGNED_HL_DE
    JR      C, @VP_OUT
    EX      DE, HL              ; DE = X
    LD      HL, (VDU_GVEX)
    CALL    CMP_SIGNED_HL_DE
    JR      C, @VP_OUT
    POP     HL                  ; HL = Y
    LD      DE, (VDU_GVOY)
    CALL    CMP_SIGNED_HL_DE
    RET     C
    EX      DE, HL              ; DE = Y
    LD      HL, (VDU_GVEY)
    JP      CMP_SIGNED_HL_DE    ; Carry = 1 si VDU_GVEY < Y
@VP_OUT:
    POP     HL
    SCF
    RET

VDP_EXEC_GENERIC_CMD:
    XOR     A
    LD      (LINE_FLAGS), A     ; Reiniciar flags de dirección/eje (R#45)

    ; 1. Calcular |DX| y flag DIX (bit 2: 1 = izquierda, 0 = derecha)
    LD      HL, (START_X)
    LD      DE, (END_X)
    OR      A
    SBC     HL, DE
    BIT     7, H
    JR      Z, @DX_LEFT
    CALL    CPL_HL              ; HL = |DX| (destruye A)
    XOR     A                   ; START_X < END_X -> derecha (DIX = 0)
    JR      @DX_READY
@DX_LEFT:
    LD      A, 00000100B        ; START_X >= END_X -> izquierda (DIX = 1)
@DX_READY:
    LD      (LINE_FLAGS), A
    LD      (MAJ), HL

    ; 2. Calcular |DY| y flag DIY (bit 3: 1 = arriba, 0 = abajo)
    LD      HL, (START_Y)
    LD      DE, (END_Y)
    OR      A
    SBC     HL, DE
    BIT     7, H
    JR      NZ, @DY_DOWN
    LD      A, (LINE_FLAGS)
    SET     3, A                ; START_Y >= END_Y -> arriba (DIY = 1)
    LD      (LINE_FLAGS), A
    JR      @DY_READY
@DY_DOWN:
    CALL    CPL_HL              ; START_Y < END_Y -> abajo (DIY = 0), HL = |DY|
@DY_READY:
    LD      (MIN), HL

    ; 3. Seleccionar comportamiento según el comando VDP
    LD      A, (VDP_CMD)
    CP      VDP_CMD_SRCH
    JR      Z, @EXEC_SEARCH
    CP      VDP_CMD_LINE
    JR      Z, @SETUP_LINE_AXES

    ; En comandos de bloque (LMMV), [START..END] es inclusivo: NX=|DX|+1, NY=|DY|+1
    LD      HL, (MAJ)
    INC     HL
    LD      (MAJ), HL
    LD      HL, (MIN)
    INC     HL
    LD      (MIN), HL
    JR      @SEND_DRAW_REGS

@SETUP_LINE_AXES:
    ; Solo en LINE: R#40 debe ser el eje mayor y R#42 el eje menor
    LD      HL, (MAJ)
    LD      DE, (MIN)
    OR      A
    SBC     HL, DE
    BIT     7, H
    JR      Z, @SEND_DRAW_REGS  ; Si |DX| >= |DY|, el orden actual es correcto
    LD      A, (LINE_FLAGS)
    SET     0, A                ; Activar bit MAJ (eje mayor = Y)
    LD      (LINE_FLAGS), A
    LD      HL, (MAJ)
    LD      (MAJ), DE
    LD      (MIN), HL

@SEND_DRAW_REGS:
    CALL    WAIT_VDP_READY
    LD      A, 36
    CALL    VDP_SET_R17         ; DI + R#17 := 36 (autoincremento desde DX)
    LD      C, VDP_INDR_PORT
    LD      HL, (START_X)
    LD      DE, (START_Y)
    OUT     (C), L              ; R#36: DX bajo
    OUT     (C), H              ; R#37: DX alto
    CALL    VDP_OUT_Y_DE        ; R#38..R#39: DY + ACPAGE
    LD      HL, (MAJ)
    LD      DE, (MIN)
    OUT     (C), L              ; R#40: MAJ / NX bajo
    OUT     (C), H              ; R#41: MAJ / NX alto
    OUT     (C), E              ; R#42: MIN / NY bajo
    OUT     (C), D              ; R#43: MIN / NY alto
    LD      A, (COLOR)
    OUT     (C), A              ; R#44: Color
    LD      A, (LINE_FLAGS)
    OUT     (C), A              ; R#45: Argumentos (DIX, DIY, MAJ)
    LD      A, (LOG_OP)
    LD      B, A
    LD      A, (VDP_CMD)
    OR      B
    OUT     (C), A              ; R#46: Comando + Operación lógica
    EI
    RET

@EXEC_SEARCH:
    CALL    WAIT_VDP_READY
    LD      A, (LINE_FLAGS)
    SET     1, A                ; Bit EQ = 1 (detener al encontrar color distinto)
    LD      (LINE_FLAGS), A
    LD      A, 32
    CALL    VDP_SET_R17         ; DI + R#17 := 32 (SX, SY)
    LD      C, VDP_INDR_PORT
    LD      HL, (START_X)
    LD      DE, (START_Y)
    OUT     (C), L              ; R#32: SX bajo
    OUT     (C), H              ; R#33: SX alto
    CALL    VDP_OUT_Y_DE
    LD      A, 44
    CALL    VDP_SET_R17         ; R#17 := 44 (CLR, ARG, CMD)
    LD      A, (COLOR)
    OUT     (C), A              ; R#44: Color de referencia
    LD      A, (LINE_FLAGS)
    OUT     (C), A              ; R#45: Dirección y condición EQ
    LD      A, (LOG_OP)
    LD      B, A
    LD      A, (VDP_CMD)
    OR      B
    OUT     (C), A              ; R#46: Comando SRCH
    EI
    RET

; ------------------------------------------------------------------------------
; VDP_PLOT_POINT: Dibuja un píxel en (END_X, END_Y) recortado al viewport activo
; Destruye: AF, BC, DE, HL
; ------------------------------------------------------------------------------
VDP_PLOT_POINT:
    LD      DE, (END_X)
    LD      HL, (END_Y)
    CALL    VDP_CHK_IN_VP
    RET     C
    LD      HL, (END_X)
    LD      DE, (END_Y)
VDP_PSET_HL_DE:
    CALL    WAIT_VDP_READY
    LD      A, 36
    CALL    VDP_SET_R17
    LD      C, VDP_INDR_PORT
    OUT     (C), L              ; R#36: DX bajo
    OUT     (C), H              ; R#37: DX alto
    CALL    VDP_OUT_Y_DE        ; R#38..R#39: DY + ACPAGE
    LD      A, (COLOR)
    OUT     (VDP_CTRL_PORT), A
    LD      A, 128 + 44
    OUT     (VDP_CTRL_PORT), A  ; R#44 := Color
    LD      A, (LOG_OP)
    OR      VDP_CMD_PSET
    OUT     (VDP_CTRL_PORT), A
    LD      A, 128 + 46
    OUT     (VDP_CTRL_PORT), A  ; R#46 := PSET + LOG_OP
    EI
    RET

; ------------------------------------------------------------------------------
; VDP_CLEAR_VIEWPORT: Rellena exactamente el viewport activo [GVOX..GVEX, GVOY..GVEY]
; con COLOR y LOG_OP usando LMMV inclusivo (usado por VDU 16 / CLG).
; Destruye: AF, BC, DE, HL
; ------------------------------------------------------------------------------
VDP_CLEAR_VIEWPORT:
    CALL    WAIT_VDP_READY
    LD      A, 36
    CALL    VDP_SET_R17         ; DI + R#17 := 36

    LD      C, VDP_INDR_PORT
    LD      HL, (VDU_GVOX)
    LD      DE, (VDU_GVOY)
    OUT     (C), L              ; R#36: DX bajo
    OUT     (C), H              ; R#37: DX alto
    CALL    VDP_OUT_Y_DE        ; R#38..R#39: DY + ACPAGE

    ; NX = VDU_GVEX - VDU_GVOX + 1
    LD      HL, (VDU_GVEX)
    LD      DE, (VDU_GVOX)
    OR      A
    SBC     HL, DE
    INC     HL
    OUT     (C), L              ; R#40: NX bajo
    OUT     (C), H              ; R#41: NX alto

    ; NY = VDU_GVEY - VDU_GVOY + 1
    LD      HL, (VDU_GVEY)
    LD      DE, (VDU_GVOY)
    OR      A
    SBC     HL, DE
    INC     HL
    OUT     (C), L              ; R#42: NY bajo
    OUT     (C), H              ; R#43: NY alto

    LD      A, (COLOR)
    OUT     (C), A              ; R#44: Color
    XOR     A
    OUT     (C), A              ; R#45: ARG = 0 (derecha y abajo)
    LD      A, (LOG_OP)
    OR      VDP_CMD_LMMV
    OUT     (C), A              ; R#46: LMMV + LOG_OP
    EI
    RET

; ------------------------------------------------------------------------------
; VDP_READ_POINT: Obtiene el color del píxel situado en (END_X, END_Y)
; Salida:   A = Color devuelto por el VDP (S#7) o 0FFH (-1) si fuera de viewport
; Destruye: AF, AF', C, DE, HL
; ------------------------------------------------------------------------------
VDP_READ_POINT:
    LD      DE, (END_X)
    LD      HL, (END_Y)
    CALL    VDP_CHK_IN_VP
    JR      NC, @RP_IN_VP
    LD      A, 0FFH             ; -1: fuera del viewport gráfico
    RET
@RP_IN_VP:
    CALL    WAIT_VDP_READY
    LD      A, 32
    CALL    VDP_SET_R17         ; DI + R#17 := 32 (SX, SY)
    LD      C, VDP_INDR_PORT
    LD      HL, (END_X)
    LD      DE, (END_Y)
    OUT     (C), L              ; R#32: SX bajo
    OUT     (C), H              ; R#33: SX alto
    CALL    VDP_OUT_Y_DE        ; R#34..R#35: SY + ACPAGE
    LD      A, VDP_CMD_POINT
    OUT     (VDP_CTRL_PORT), A
    LD      A, 128 + 46
    OUT     (VDP_CTRL_PORT), A  ; R#46 := POINT
    EI
    CALL    WAIT_VDP_READY
    LD      A, 7
    JP      READ_VDP_STATUS



; ==============================================================================
; PRIMITIVAS VDP PARA VIEWPORT DE TEXTO EN MODOS GRAFICOS (VDU 12 / 28 / SCROLL)
; ==============================================================================

; ------------------------------------------------------------------------------
; CALC_COL_TO_PX: Convierte columna en A a píxeles X en HL (x6 en modo 6/7, x8 resto)
; Entrada:  A = columna (0..80)
; Salida:   HL = píxeles X
; Destruye: AF, DE, HL
; ------------------------------------------------------------------------------
CALC_COL_TO_PX:
    LD      L, A
    LD      H, 0
    LD      A, (SCRMOD)
    CP      6
    JR      Z, @MUL6
    CP      7
    JR      Z, @MUL6
    ADD     HL, HL              ; * 2
    ADD     HL, HL              ; * 4
    ADD     HL, HL              ; * 8
    RET
@MUL6:
    ADD     HL, HL              ; * 2
    LD      D, H
    LD      E, L
    ADD     HL, HL              ; * 4
    ADD     HL, DE              ; * 6
    RET

CALC_ROW_TO_PX:
    LD      L, A
    LD      H, 0
    ADD     HL, HL              ; * 2
    ADD     HL, HL              ; * 4
    ADD     HL, HL              ; * 8
    RET

; ------------------------------------------------------------------------------
; VDP_RAW_LMMV: Relleno rectangular directo sin clipping de viewport gráfico
; Entrada:  BLK_DX, BLK_DY, BLK_NX, BLK_NY, A = Color (operación IMP = 0)
; ------------------------------------------------------------------------------
VDP_RAW_LMMV:
    PUSH    AF
    CALL    WAIT_VDP_READY
    LD      A, 36
    CALL    VDP_SET_R17
    LD      A, (BLK_DY + 1)
    PUSH    AF
    OR      A
    JR      NZ, @RL_YOK
    CALL    VDP_GET_ACT_PAGE
    LD      (BLK_DY + 1), A
@RL_YOK:
    LD      HL, BLK_DX
    LD      BC, 8 * 256 + VDP_INDR_PORT
    OTIR                        ; R#36..R#43: DX, DY, NX, NY
    POP     AF
    LD      (BLK_DY + 1), A
    POP     AF
    OUT     (C), A              ; R#44: Color
    XOR     A
    OUT     (C), A              ; R#45: ARG = 0
    LD      A, VDP_CMD_LMMV     ; R#46: LMMV + IMP
    OUT     (C), A
    EI
    RET

; ------------------------------------------------------------------------------
; VDP_GET_CHAR_WIDTH: Devuelve en A el ancho de carácter (6 en S6/S7, 8 resto)
; Preserva: BC, DE, HL
; ------------------------------------------------------------------------------
VDP_GET_CHAR_WIDTH:
    LD      A, (SCRMOD)
    CP      6
    JR      Z, @GCW_6
    CP      7
    JR      Z, @GCW_6
    LD      A, 8
    RET
@GCW_6:
    LD      A, 6
    RET

; ------------------------------------------------------------------------------
; VDP_CLEAR_CHAR_CELL: Limpia una celda de carácter (6x8 en S6/S7, 8x8 resto)
; Entrada:  DE = X en píxeles, HL = Y en píxeles
; ------------------------------------------------------------------------------
VDP_CLEAR_CHAR_CELL:
    LD      (BLK_DX), DE
    LD      (BLK_DY), HL
    CALL    VDP_GET_CHAR_WIDTH
    LD      L, A
    LD      H, 0
    LD      (BLK_NX), HL
    LD      HL, 8
    LD      (BLK_NY), HL
    LD      A, (BAKCLR)
    JP      VDP_RAW_LMMV

; ------------------------------------------------------------------------------
; VDP_CLEAR_TEXT_WIN: Borra el rectángulo del viewport de texto con BAKCLR
; ------------------------------------------------------------------------------
; Helper compartido: fija BLK_DX = BLK_SX = VDU_TVOX*8 y BLK_NX = ancho_win*8
CALC_TW_X_SPAN:
    LD      A, (VDU_TVOX)
    CALL    CALC_COL_TO_PX
    LD      (BLK_DX), HL
    LD      (BLK_SX), HL
    LD      A, (VDU_TVEX)
    LD      HL, VDU_TVOX
    SUB     (HL)
    INC     A
    CALL    CALC_COL_TO_PX
    LD      (BLK_NX), HL
    RET

VDP_CLEAR_TEXT_WIN:
    ; Pantalla completa (sin VDU 28 parcial): borrar VDU_GVXW x VDU_GVXH
    ; (incluye los 4 px inferiores en modos de 212 líneas)
    LD      A, (VDU_TVOX)
    LD      HL, VDU_TVOY
    OR      (HL)
    JR      NZ, @CTW_WIN
    LD      A, (VDU_TVEX)
    INC     A
    LD      HL, VDU_TVXW
    CP      (HL)
    JR      NZ, @CTW_WIN
    LD      A, (VDU_TVEY)
    INC     A
    LD      HL, VDU_TVXH
    CP      (HL)
    JR      NZ, @CTW_WIN
    LD      HL, 0
    LD      (BLK_DX), HL
    LD      (BLK_DY), HL
    LD      HL, (VDU_GVXW)
    LD      (BLK_NX), HL
    LD      HL, (VDU_GVXH)
    LD      (BLK_NY), HL
    JR      @CTW_GO

@CTW_WIN:
    CALL    CALC_TW_X_SPAN
    LD      A, (VDU_TVOY)
    CALL    CALC_ROW_TO_PX
    LD      (BLK_DY), HL
    LD      A, (VDU_TVEY)
    LD      HL, VDU_TVOY
    SUB     (HL)
    INC     A
    CALL    CALC_ROW_TO_PX
    LD      (BLK_NY), HL

@CTW_GO:
    LD      A, (BAKCLR)
    JP      VDP_RAW_LMMV

; ------------------------------------------------------------------------------
; VDP_SCROLL_TEXT_WIN: Desplaza el viewport de texto 8 px hacia arriba con HMMM
; (o LMMM si no está alineado a 4 px en S6) y limpia la última fila con BAKCLR.
; ------------------------------------------------------------------------------
VDP_SCROLL_TEXT_WIN:
    CALL    CALC_TW_X_SPAN
    LD      A, (VDU_TVEY)
    LD      HL, VDU_TVOY
    SUB     (HL)
    JR      Z, @CLEAR_LAST_ROW
    CALL    CALC_ROW_TO_PX
    LD      (BLK_NY), HL
    LD      A, (VDU_TVOY)
    CALL    CALC_ROW_TO_PX
    LD      (BLK_DY), HL
    LD      DE, 8
    ADD     HL, DE
    LD      (BLK_SY), HL

    ; HMMM si está alineado a byte (S5/S7/S8 siempre, S6 si mult. 4)
    XOR     A
    LD      (BLK_ARG), A
    LD      A, (BLK_DX)
    LD      HL, BLK_NX
    OR      (HL)
    CALL    BTILE_PICK_ALIGN_CMD
    CALL    VDP_RAW_VRAM_BLIT

@CLEAR_LAST_ROW:
    LD      A, (VDU_TVEY)
    CALL    CALC_ROW_TO_PX
    LD      (BLK_DY), HL
    LD      HL, 8
    LD      (BLK_NY), HL
    LD      A, (BAKCLR)
    JP      VDP_RAW_LMMV


; ==============================================================================
; CURSOR DE TEXTO POR SPRITE HARDWARE V9938 (MODOS GRAFICOS SCREEN 4..8)
; ==============================================================================

; ------------------------------------------------------------------------------
; VDP_SET_VRAM_WR: Configura el puntero de escritura VRAM del V9938 (16 bits)
; Entrada:  HL = Dirección VRAM (0000H..FFFFH, banco A16 = 0)
; Nota:     Llama con interrupciones deshabilitadas (DI).
; Destruye: AF
; ------------------------------------------------------------------------------
VDP_SET_VRAM_WR:
    LD      A, H
    RLCA
    RLCA
    AND     03H                 ; Bits 14..15
    PUSH    HL
    LD      HL, SPR_VRAM_A16
    OR      (HL)                ; Anadir A16 (00h o 04h para Page 1 en S7/S8)
    POP     HL
    OUT     (VDP_CTRL_PORT), A
    LD      A, 128 + 14
    OUT     (VDP_CTRL_PORT), A
    LD      A, L
    OUT     (VDP_CTRL_PORT), A
    LD      A, H
    AND     3FH
    OR      40H                 ; Bit 6 = 1 (escritura VRAM)
    OUT     (VDP_CTRL_PORT), A
    RET

; ------------------------------------------------------------------------------
; VDP_INIT_CURSOR: Carga el patrón 255 del cursor subrayado (8x2 o 6x2) en VRAM,
; inicializa los 32 sprites en SAT a Y = 212 (ocultos sin cortar Sprite 31) y
; programa el color inicial del Sprite 31 (cursor).
; ------------------------------------------------------------------------------
VDP_INIT_CURSOR:
    LD      A, (SCRMOD)
    CP      4
    RET     C                   ; Solo modos MSX2 con Sprite Mode 2 (4..8)

    ; Reiniciar tablas de estado de sprites 0..30 en RAM
    XOR     A
    LD      (SPR_ACTIVE), A
    LD      (SPR_CUR_PAT), A
    LD      (SPR_COL_ROW), A
    LD      HL, SPR_X
    LD      DE, SPR_X + 1
    LD      BC, 31 * 4 - 1
    LD      (HL), A
    LDIR

    CALL    WAIT_VDP_READY

    ; 1. Inicializar los 32 sprites en SAT con Y = 212 (ocultos, sin usar 216)
    LD      HL, (ATRBAS)
    DI
    CALL    VDP_SET_VRAM_WR
    LD      B, 32
@INIT_SAT:
    LD      A, 212
    OUT     (VDP_DATA_PORT), A  ; Y = 212 (fuera de pantalla)
    XOR     A
    OUT     (VDP_DATA_PORT), A  ; X = 0
    LD      A, 255
    OUT     (VDP_DATA_PORT), A  ; Patrón 255
    XOR     A
    OUT     (VDP_DATA_PORT), A  ; Reservado
    DJNZ    @INIT_SAT
    EI

    ; 2. Escribir patrón 255 en PATBAS + 255*8 (07F8H)
    LD      HL, (PATBAS)
    LD      DE, 07F8H
    ADD     HL, DE
    DI
    CALL    VDP_SET_VRAM_WR
    LD      B, 6
    XOR     A
@PAT_ZERO:
    OUT     (VDP_DATA_PORT), A  ; 6 filas superiores vacías (cursor subrayado)
    DJNZ    @PAT_ZERO
    ; En modos 6 y 7 (512 px), 1 px de sprite = 2 px pantalla -> 3 px = 6 px (0E0H)
    LD      A, (SCRMOD)
    CP      6
    JR      Z, @PAT_W6
    CP      7
    JR      Z, @PAT_W6
    LD      A, 0FFH             ; 8 píxeles de ancho en 256 px
    JR      @PAT_WRITE
@PAT_W6:
    LD      A, 0E0H             ; 3 píxeles de sprite = 6 píxeles en 512 px
@PAT_WRITE:
    OUT     (VDP_DATA_PORT), A  ; Fila 6
    OUT     (VDP_DATA_PORT), A  ; Fila 7
    EI

    ; 3. Programar color inicial del Sprite 31 (cursor)
    CALL    VDP_SET_CURSOR_COLOR

    ; 4. Ocultar cursor inicialmente
    JP      VDP_HIDE_CURSOR

; ------------------------------------------------------------------------------
; VDP_SET_CURSOR_COLOR: Actualiza la tabla de color del Sprite 31 con FORCLR
; ------------------------------------------------------------------------------
VDP_SET_CURSOR_COLOR:
    LD      A, (SCRMOD)
    CP      4
    RET     C
    CALL    WAIT_VDP_READY
    ; Color del cursor: FORCLR (en SCREEN 8 usar blanco 0FH de la paleta sprite)
    LD      A, (SCRMOD)
    CP      8
    JR      Z, @COL_M8
    LD      A, (FORCLR)
    AND     0FH
    JR      @WRITE_SCT
@COL_M8:
    LD      A, 0FH
@WRITE_SCT:
    LD      C, A
    LD      HL, (ATRBAS)
    LD      DE, 0010H
    OR      A
    SBC     HL, DE              ; SCT Sprite 31 = ATRBAS - 0200H + 31*16 = ATRBAS - 10H
    DI
    CALL    VDP_SET_VRAM_WR
    LD      B, 8
    LD      A, C
@SCT_LOOP:
    OUT     (VDP_DATA_PORT), A
    DJNZ    @SCT_LOOP
    EI
    RET

; ------------------------------------------------------------------------------
; VDP_SET_CURSOR_POS: Posiciona el Sprite 31 en la celda de texto (E = col, L = fila)
; Entrada:  E = Columna (0..79), L = Fila (0..25)
; ------------------------------------------------------------------------------
VDP_SET_CURSOR_POS:
    LD      A, (SCRMOD)
    CP      4
    RET     C

    ; Calcular Y_px = fila * 8 - 1 (V9938 dibuja el sprite en Y + 1)
    LD      A, L
    ADD     A, A
    ADD     A, A
    ADD     A, A
    DEC     A                   ; Y = fila * 8 - 1 (0FFH si fila == 0)
    LD      D, A                ; D = Y para SAT

    ; Calcular X_px para rejilla de sprites (0..255):
    ;   Modos 4, 5, 8 (256 px): X = col * 8
    ;   Modos 6, 7 (512 px):    X = col * 3 (6 px pantalla / 2 = 3 px sprite)
    LD      A, (SCRMOD)
    CP      6
    JR      Z, @X_MUL3
    CP      7
    JR      Z, @X_MUL3
    LD      A, E
    ADD     A, A
    ADD     A, A
    ADD     A, A                ; col * 8
    JR      CURSOR_WRITE_SAT
@X_MUL3:
    LD      A, E
    ADD     A, A                ; col * 2
    ADD     A, E                ; col * 3 (0..79 -> 0..237)
CURSOR_WRITE_SAT:
    LD      E, A                ; E = X para SAT
    CALL    WAIT_VDP_READY
    LD      HL, (ATRBAS)
    LD      BC, 007CH           ; Sprite 31 = 31 * 4 = 7CH
    ADD     HL, BC
    DI
    CALL    VDP_SET_VRAM_WR
    LD      A, D
    OUT     (VDP_DATA_PORT), A  ; Byte 0: Y
    LD      A, E
    OUT     (VDP_DATA_PORT), A  ; Byte 1: X
    LD      A, 255
    OUT     (VDP_DATA_PORT), A  ; Byte 2: Patrón 255
    XOR     A
    OUT     (VDP_DATA_PORT), A  ; Byte 3: Reservado
    EI
    RET

; ------------------------------------------------------------------------------
; VDP_HIDE_CURSOR: Oculta el Sprite 31 colocándolo fuera de pantalla (Y = 212)
; ------------------------------------------------------------------------------
VDP_HIDE_CURSOR:
    LD      A, (SCRMOD)
    CP      4
    RET     C
    LD      DE, 212 * 256 + 0   ; D = 212 (oculto), E = 0
    JR      CURSOR_WRITE_SAT

; ==============================================================================
; MOTOR DE SPRITES HARDWARE MSX2 (VDU 23, 27 / 28 / 29 - ESTILO ACORN/BBC)
; ==============================================================================

; ------------------------------------------------------------------------------
; VDP_SPR_SELECT: Selecciona el sprite activo (0..30) y reinicia SPR_COL_ROW
; Entrada:  A = Número de sprite (0..30)
; ------------------------------------------------------------------------------
VDP_SPR_SELECT:
    CP      31
    RET     NC                  ; Sprite 31 reservado al cursor de texto
    LD      (SPR_ACTIVE), A
    XOR     A
    LD      (SPR_COL_ROW), A
    RET

; ------------------------------------------------------------------------------
; VDP_SPR_MODE: Configura tamaño y zoom de sprites en VDP R#1 (y RG1SAV)
; Entrada:  A = modo (0=8x8, 1=8x8 zoom, 2=16x16, 3=16x16 zoom)
; ------------------------------------------------------------------------------
VDP_SPR_MODE:
    AND     03H
    LD      B, A
    LD      A, (RG1SAV)
    AND     0FCH                ; Limpiar bits SI (bit 1) y MAG (bit 0)
    OR      B
    LD      (RG1SAV), A
    LD      L, A
    LD      H, 128 + 1          ; VDP R#1
    JP      WRITE_VDP_REG

; ------------------------------------------------------------------------------
; VDP_SPR_SET_PAT: Asigna patrón (0..254) al sprite activo y a SPR_CUR_PAT
; Entrada:  A = número de patrón (0..254; 255 reservado al cursor)
; ------------------------------------------------------------------------------
VDP_SPR_SET_PAT:
    CP      255
    RET     Z
    LD      (SPR_CUR_PAT), A
    LD      C, A
    LD      A, (SPR_ACTIVE)
    LD      E, A
    LD      D, 0
    LD      HL, SPR_PAT
    ADD     HL, DE
    LD      (HL), C
    JP      SPR_SYNC_SAT

; ------------------------------------------------------------------------------
; VDP_SPR_SHOW / VDP_SPR_HIDE: Muestra u oculta el sprite activo
; ------------------------------------------------------------------------------
VDP_SPR_SHOW:
    LD      C, 1
    JR      SPR_SET_VIS
VDP_SPR_HIDE:
    LD      C, 0
SPR_SET_VIS:
    LD      A, (SPR_ACTIVE)
    LD      E, A
    LD      D, 0
    LD      HL, SPR_VIS
    ADD     HL, DE
    LD      (HL), C
    JP      SPR_SYNC_SAT

; ------------------------------------------------------------------------------
; VDP_SPR_MOVE_ABS: Mueve el sprite activo a (DE = X pantalla, HL = Y pantalla)
; ------------------------------------------------------------------------------
VDP_SPR_MOVE_ABS:
    ; En modos de 512 px (bit 1 de VDU_GVXW+1 == 1), X sprite = X pantalla / 2
    LD      A, (VDU_GVXW + 1)
    BIT     1, A
    JR      Z, @ABS_X_OK
    SRA     D
    RR      E
@ABS_X_OK:
    LD      B, E                ; B = X sprite (0..255)
    LD      C, L                ; C = Y sprite (0..211)
    LD      A, (SPR_ACTIVE)
    LD      E, A
    LD      D, 0
    LD      HL, SPR_X
    ADD     HL, DE
    LD      (HL), B
    LD      HL, SPR_Y
    ADD     HL, DE
    LD      (HL), C
    JP      SPR_SYNC_SAT

; ------------------------------------------------------------------------------
; VDP_SPR_MOVE_REL: Desplaza el sprite activo en (DE = dx, HL = dy pantalla)
; ------------------------------------------------------------------------------
VDP_SPR_MOVE_REL:
    LD      A, (VDU_GVXW + 1)
    BIT     1, A
    JR      Z, @REL_X_OK
    SRA     D
    RR      E
@REL_X_OK:
    LD      B, E                ; B = dx (con signo, 8 bits)
    LD      C, L                ; C = dy (con signo, 8 bits)
    LD      A, (SPR_ACTIVE)
    LD      E, A
    LD      D, 0
    LD      HL, SPR_X
    ADD     HL, DE
    LD      A, (HL)
    ADD     A, B
    LD      (HL), A
    LD      HL, SPR_Y
    ADD     HL, DE
    LD      A, (HL)
    ADD     A, C
    LD      (HL), A
    JP      SPR_SYNC_SAT

; ------------------------------------------------------------------------------
; SPR_SYNC_SAT: Sincroniza la entrada en SAT VRAM del sprite activo (0..30)
; ------------------------------------------------------------------------------
SPR_SYNC_SAT:
    LD      A, (SCRMOD)
    CP      4
    RET     C

    LD      A, (SPR_ACTIVE)
    LD      E, A
    LD      D, 0

    ; Comprobar visibilidad
    LD      HL, SPR_VIS
    ADD     HL, DE
    LD      A, (HL)
    OR      A
    JR      NZ, @IS_VIS
    LD      B, 212              ; Oculto (Y = 212)
    JR      @LOAD_XP
@IS_VIS:
    LD      HL, SPR_Y
    ADD     HL, DE
    LD      A, (HL)
    DEC     A                   ; V9938 dibuja el sprite en Y + 1
    LD      B, A                ; B = Y - 1
@LOAD_XP:
    LD      HL, SPR_X
    ADD     HL, DE
    LD      C, (HL)             ; C = X
    LD      HL, SPR_PAT
    ADD     HL, DE
    LD      A, (HL)             ; A = Patrón
    PUSH    AF

    ; Dirección SAT = ATRBAS + SPR_ACTIVE * 4
    LD      L, E
    LD      H, 0
    ADD     HL, HL
    ADD     HL, HL
    LD      DE, (ATRBAS)
    ADD     HL, DE

    CALL    WAIT_VDP_READY
    DI
    CALL    VDP_SET_VRAM_WR
    LD      A, B
    OUT     (VDP_DATA_PORT), A  ; Byte 0: Y
    LD      A, C
    OUT     (VDP_DATA_PORT), A  ; Byte 1: X
    POP     AF
    OUT     (VDP_DATA_PORT), A  ; Byte 2: Patrón
    XOR     A
    OUT     (VDP_DATA_PORT), A  ; Byte 3: Reservado
    EI
    RET

; ------------------------------------------------------------------------------
; VDP_SPR_LOAD_PAT: Carga 8 bytes de patrón en PATBAS + SPR_CUR_PAT * 8
; y auto-incrementa SPR_CUR_PAT (4 llamadas = 1 sprite 16x16).
; Entrada:  HL = puntero a VDU_ARGV + 7 (b1..b8 en orden inverso)
; ------------------------------------------------------------------------------
VDP_SPR_LOAD_PAT:
    LD      A, (SCRMOD)
    CP      4
    RET     C
    PUSH    HL                  ; Guardar puntero a b1
    LD      A, (SPR_CUR_PAT)
    LD      L, A
    LD      H, 0
    ADD     HL, HL              ; * 2
    ADD     HL, HL              ; * 4
    ADD     HL, HL              ; * 8
    LD      DE, (PATBAS)
    ADD     HL, DE
    CALL    WAIT_VDP_READY
    DI
    CALL    VDP_SET_VRAM_WR
    POP     HL
    LD      B, 8
@PAT_LP:
    LD      A, (HL)
    OUT     (VDP_DATA_PORT), A
    DEC     HL
    DJNZ    @PAT_LP
    EI
    ; Auto-incrementar patrón activo (0..254)
    LD      A, (SPR_CUR_PAT)
    INC     A
    CP      255
    JR      C, @PAT_OK
    XOR     A
@PAT_OK:
    LD      (SPR_CUR_PAT), A
    RET

; ------------------------------------------------------------------------------
; VDP_SPR_LOAD_COL: Carga 8 bytes de color en la tabla de color del sprite activo
; (ATRBAS - 0200H + SPR_ACTIVE * 16 + SPR_COL_ROW) y alterna SPR_COL_ROW (0/8).
; Entrada:  HL = puntero a VDU_ARGV + 7 (c0..c7 en orden inverso)
; ------------------------------------------------------------------------------
VDP_SPR_LOAD_COL:
    LD      A, (SCRMOD)
    CP      4
    RET     C
    PUSH    HL                  ; Guardar puntero a c0
    LD      A, (SPR_ACTIVE)
    LD      L, A
    LD      H, 0
    ADD     HL, HL              ; * 2
    ADD     HL, HL              ; * 4
    ADD     HL, HL              ; * 8
    ADD     HL, HL              ; * 16
    LD      A, (SPR_COL_ROW)
    LD      E, A
    LD      D, 0
    ADD     HL, DE
    LD      DE, (ATRBAS)
    ADD     HL, DE
    LD      DE, 0200H
    OR      A
    SBC     HL, DE              ; SCT = ATRBAS - 0200H + offset
    CALL    WAIT_VDP_READY
    DI
    CALL    VDP_SET_VRAM_WR
    POP     HL
    LD      B, 8
@COL_LP:
    LD      A, (HL)
    OUT     (VDP_DATA_PORT), A
    DEC     HL
    DJNZ    @COL_LP
    EI
    ; Alternar fila de color (0 <-> 8) para soportar 16x16 en 2 llamadas
    LD      A, (SPR_COL_ROW)
    XOR     08H
    LD      (SPR_COL_ROW), A
    RET



; ==============================================================================
; MOTOR DE TILES NATIVOS PARA SCREEN 2 Y SCREEN 4 (NAME TABLE 1800H + 3 BANCOS)
; ==============================================================================

; ------------------------------------------------------------------------------
; VDP_TILE_INIT: Inicializa SCREEN 2/4 cargando la fuente ROM en los 3 bancos
; de patrones (0000h, 0800h, 1000h), rellenando los 3 bancos de color (2000h)
; con FORCLR/BAKCLR y limpiando la Name Table (1800h) con espacios.
; ------------------------------------------------------------------------------
VDP_TILE_INIT:
    CALL    VDP_TILE_CLEAR

    ; 1. Copiar fuente ROM (CGPNT+1, 2048 bytes) a los 3 bancos (0000h, 0800h, 1000h)
    LD      DE, 0000H
    LD      B, 3
@TI_FONT_LP:
    PUSH    BC
    PUSH    DE
    LD      HL, (CGPNT + 1)     ; Dirección de la fuente en ROM BIOS (Página 0)
    LD      BC, 0800H           ; 256 caracteres x 8 bytes = 2048 bytes
    LD      IX, LDIRVM
    LD      IY, (EXPTBL - 1)
    CALL    CALSLT
    POP     HL
    LD      DE, 0800H
    ADD     HL, DE
    EX      DE, HL              ; Siguiente banco (+2048 bytes)
    POP     BC
    DJNZ    @TI_FONT_LP

    ; 2. Rellenar los 3 bancos de color (2000h..37FFh, 6144 bytes) con FORCLR/BAKCLR
    LD      A, (FORCLR)
    RLCA
    RLCA
    RLCA
    RLCA
    AND     0F0H
    LD      E, A
    LD      A, (BAKCLR)
    AND     0FH
    OR      E                   ; A = (FORCLR << 4) | BAKCLR
    LD      HL, 2000H
    LD      BC, 1800H           ; 3 * 2048 = 6144 bytes
    LD      IX, FILVRM
    LD      IY, (EXPTBL - 1)
    JP      CALSLT

; ------------------------------------------------------------------------------
; VDP_TILE_CLEAR: Limpia la Name Table (1800h, 768 bytes = 32x24) con espacios
; ------------------------------------------------------------------------------
VDP_TILE_CLEAR:
    CALL    WAIT_VDP_READY
    LD      HL, 1800H
    DI
    CALL    VDP_SET_VRAM_WR
    LD      BC, 768
@TC_LP:
    LD      A, ' '
    OUT     (VDP_DATA_PORT), A
    DEC     BC
    LD      A, B
    OR      C
    JR      NZ, @TC_LP
    EI
    RET

; ------------------------------------------------------------------------------
; VDP_TILE_PUT: Escribe el tile A en Name Table (1800h + L*32 + E)
; Entrada:  A = codigo de tile/caracter, E = col (0..31), L = fila (0..23)
; ------------------------------------------------------------------------------
VDP_TILE_PUT:
    PUSH    AF
    LD      H, 0
    ADD     HL, HL              ; * 2
    ADD     HL, HL              ; * 4
    ADD     HL, HL              ; * 8
    ADD     HL, HL              ; * 16
    ADD     HL, HL              ; * 32
    LD      D, 0
    ADD     HL, DE
    LD      DE, 1800H
    ADD     HL, DE              ; HL = 1800h + fila*32 + col
    CALL    WAIT_VDP_READY
    DI
    CALL    VDP_SET_VRAM_WR
    POP     AF
    OUT     (VDP_DATA_PORT), A
    EI
    RET

; ------------------------------------------------------------------------------
; VDP_TILE_DEF_PAT: Define patron 8x8 de tile A (32..255) en 3 bancos (0000h)
; Entrada:  A = codigo de tile, HL = puntero a VDU_ARGV + 7 (b1..b8 inverso)
; ------------------------------------------------------------------------------
VDP_TILE_DEF_PAT:
    LD      (TILE_LAST_COD), A
    LD      DE, 0000H
    JR      TILE_WRITE_3BANKS

; ------------------------------------------------------------------------------
; VDP_TILE_DEF_COL: Define 8 colores por fila del ultimo tile en 3 bancos (2000h)
; Entrada:  HL = puntero a VDU_ARGV + 7 (c0..c7 inverso)
; ------------------------------------------------------------------------------
VDP_TILE_DEF_COL:
    LD      A, (TILE_LAST_COD)
    LD      DE, 2000H

; Helper: escribe 8 bytes desde HL (orden inverso) en DE + A*8 en los 3 bancos
; Entrada: A = código de tile (32..255), DE = base VRAM (0000H patrones / 2000H color),
;          HL = puntero a VDU_ARGV + 7 (8 bytes en orden inverso)
TILE_WRITE_3BANKS:
    PUSH    HL                  ; Guardar puntero a VDU_ARGV + 7
    LD      L, A
    LD      H, 0
    ADD     HL, HL              ; * 2
    ADD     HL, HL              ; * 4
    ADD     HL, HL              ; * 8
    ADD     HL, DE              ; HL = dir VRAM banco 0 (DE + code*8)
    POP     DE                  ; DE = puntero a VDU_ARGV + 7

    LD      B, 3
@T3B_BANK:
    PUSH    BC                  ; Guardar contador de bancos
    PUSH    DE                  ; Guardar puntero a VDU_ARGV + 7
    PUSH    HL                  ; Guardar dir VRAM banco actual

    CALL    WAIT_VDP_READY
    DI
    CALL    VDP_SET_VRAM_WR
    LD      B, 8
@T3B_BYTE:
    LD      A, (DE)
    OUT     (VDP_DATA_PORT), A
    DEC     DE
    DJNZ    @T3B_BYTE
    EI

    POP     HL                  ; Recuperar dir VRAM banco actual
    LD      BC, 0800H
    ADD     HL, BC              ; Avanzar al siguiente banco (+2048 bytes)
    POP     DE                  ; Restaurar puntero a VDU_ARGV + 7
    POP     BC                  ; Restaurar contador de bancos
    DJNZ    @T3B_BANK
    RET


; ==============================================================================
; MOTOR COMPACTO DE TILES BITMAP Y SCROLL SUAVE PARA SCREEN 5, 6, 7 Y 8
;   - Reubica SAT/SCT/SPT al final de Page 1 (deja Y=0..255 libre para R#23)
;   - Atlas de 256 tiles 8x8 y metatiles 16x16 en Page 1 (Y=256..479)
;   - Scroll hardware (R#23 en MSX2/2+, R#25..27 en MSX2+) + blitter 4 dir.
; ==============================================================================

; Tabla de conversion de paleta MSX 16 colores -> SCREEN 8 (GGGRRRBB)
MSX16_TO_S8:
    DEFB    000H, 000H, 0C4H, 0EDH, 027H, 06BH, 034H, 0CBH
    DEFB    03CH, 07DH, 0D8H, 0DAH, 084H, 05AH, 0B6H, 0FFH

; Jump table de subcomandos VDU 23, 31, sub (0..6)
BTILE_CMD_TBL:
    DEFW    BTC_PUT8           ; 0: Estampar tile 8x8 en (col, row)
    DEFW    BTC_PUT16          ; 1: Estampar metatile 16x16 en (col, row)
    DEFW    VDP_BTILE_BLIT_FREE ; 2: Blit libre (x, y, w_mode, h)
    DEFW    BTC_SCROLL_HW      ; 3: Scroll hardware (dy, dx, msk)
    DEFW    BTC_LOAD_RAM       ; 4: Cargar tileset RAW desde RAM via HMMC
    DEFW    BTC_RECOLOR        ; 5: Recolorear 1bpp o rellenar solido (8-bit)
    DEFW    BTC_SCROLL_BLIT    ; 6: Scroll blitter 4 direcciones (MSX2)

; ------------------------------------------------------------------------------
; Helpers comunes: BTILE_IS_WIDE (Z si S6/S7), VDP_IS_V9958 (Z si MSX2+),
;                  VDP_WR_SAV (escribe A en (DE) y en registro VDP C)
; ------------------------------------------------------------------------------
BTILE_IS_WIDE:
    LD      A, (SCRMOD)
    CP      6
    RET     Z
    CP      7
    RET

VDP_IS_V9958:
    LD      A, 1
    CALL    READ_VDP_STATUS
    AND     3EH
    CP      04H                 ; V9958 ID = 00010b
    RET

; Escribe A en registro VDP C y en su copia BIOS (DE)
VDP_WR_SAV:
    LD      (DE), A
    LD      L, A
    LD      A, C
    OR      80H
    LD      H, A
    JP      WRITE_VDP_REG

; ------------------------------------------------------------------------------
; VDP_SCROLL_RESET: Reinicia SPR_VRAM_A16, R#23 y R#25..27 (si MSX2+)
; ------------------------------------------------------------------------------
VDP_SCROLL_RESET:
    XOR     A
    LD      (SPR_VRAM_A16), A
    LD      (ACPAGE), A
    LD      (DPPAGE), A
    LD      (SCROLL_Y_POS), A
    LD      DE, RG23SAV
    LD      C, 23
    CALL    VDP_WR_SAV
    CALL    VDP_IS_V9958
    RET     NZ
    LD      DE, RG25SAV
    LD      C, 25
@SR_25:
    XOR     A
    CALL    VDP_WR_SAV
    INC     DE
    INC     C
    LD      A, C
    CP      28
    JR      C, @SR_25
    RET

; ------------------------------------------------------------------------------
; VDP_BTILE_INIT: Reubica sprites al final de Page 1 y limpia P0(212..255) y P1
; ------------------------------------------------------------------------------
VDP_BTILE_INIT:
    LD      A, (SCRMOD)
    CP      5
    RET     C
    CALL    WAIT_VDP_READY
    ; Activar bit TP (bit 5) en R#8: color 0 opaco (usa paleta 0, no R#7)
    LD      A, (RG8SAV)
    SET     5, A
    LD      DE, RG8SAV
    LD      C, 8
    CALL    VDP_WR_SAV
    LD      A, (SCRMOD)
    CP      7
    JR      NC, @BI_S78
    ; SCREEN 5/6: SAT=F600h, SPT=F800h, A16=0, R#5=EFh, R#11=01h, R#6=1Fh
    XOR     A
    LD      HL, 0F600H
    LD      DE, 0F800H
    LD      BC, 0EF01H          ; B = R#5, C = R#11
    PUSH    AF
    LD      A, 1FH              ; R#6
    JR      @BI_APPLY
@BI_S78:
    ; SCREEN 7/8: SAT=1FA00h, SPT=1F000h, A16=4, R#5=F7h, R#11=03h, R#6=3Eh
    LD      A, 04H
    LD      HL, 0FA00H
    LD      DE, 0F000H
    LD      BC, 0F703H          ; B = R#5, C = R#11
    PUSH    AF
    LD      A, 3EH              ; R#6
@BI_APPLY:
    LD      (ATRBAS), HL
    LD      (PATBAS), DE
    LD      E, A                ; Guardar R#6 en E
    POP     AF
    LD      (SPR_VRAM_A16), A
    PUSH    DE                  ; Guardar R#6
    PUSH    BC                  ; Guardar R#11 en C
    LD      A, B
    LD      DE, RG5SAV
    LD      C, 5
    CALL    VDP_WR_SAV
    POP     BC
    LD      A, C
    LD      DE, RG11SAV
    LD      C, 11
    CALL    VDP_WR_SAV
    POP     DE                  ; E = R#6
    LD      A, E
    LD      DE, RG6SAV
    LD      C, 6
    CALL    VDP_WR_SAV

    ; Limpiar franja baja de Page 0 (Y=212..255) con BAKCLR
    LD      HL, 0
    LD      (BLK_DX), HL
    LD      HL, (VDU_GVXW)
    LD      (BLK_NX), HL
    LD      HL, 212
    LD      DE, 44
    LD      A, (BAKCLR)
    CALL    @BI_FILL_BAND
    ; Limpiar atlas base en Page 1 (Y=256..319) con color 0
    LD      HL, 256
    LD      DE, 64
    XOR     A
@BI_FILL_BAND:
    LD      (BLK_DY), HL
    LD      (BLK_NY), DE
    JP      VDP_RAW_LMMV

; ------------------------------------------------------------------------------
; VDP_BTILE_DISPATCH: Despachador compacto para VDU 23, 31, sub, p1..p7
; Entrada:  HL = VDU_ARGV + 7 (apunta a sub; p1..p7 en orden descendente)
; ------------------------------------------------------------------------------
VDP_BTILE_DISPATCH:
    LD      A, (SCRMOD)
    CP      5
    RET     C                   ; Solo SCREEN 5, 6, 7 y 8
    LD      A, (HL)             ; sub = 0..6, 8 (sub 7 se atiende en vduemu.asm)
    CP      8
    JP      Z, BTC_SET_PAGE
    CP      7
    RET     NC
    DEC     HL                  ; HL = VDU_ARGV + 6 (p1)
    PUSH    HL
    ADD     A, A
    LD      E, A
    LD      D, 0
    LD      HL, BTILE_CMD_TBL
    ADD     HL, DE
    LD      E, (HL)
    INC     HL
    LD      D, (HL)
    POP     HL                  ; HL = VDU_ARGV + 6
    EX      DE, HL              ; HL = handler, DE = VDU_ARGV + 6
    JP      (HL)

BTC_PUT8:
    XOR     A                   ; 0 = 8x8
    JR      BTC_PUT_GO
BTC_PUT16:
    LD      A, 1                ; 1 = 16x16
BTC_PUT_GO:
    LD      (BTILE_TMP_SZ), A
    EX      DE, HL              ; HL = VDU_ARGV + 6
    LD      A, (HL)             ; id
    DEC     HL
    LD      B, (HL)             ; col
    DEC     HL
    LD      C, (HL)             ; row
    DEC     HL
    LD      E, (HL)             ; mode (0=HMMM, 1=LMMM+TIMP)
    JP      BTILE_PUT_COMMON

BTC_SCROLL_HW:
    EX      DE, HL              ; HL = VDU_ARGV + 6
    LD      A, (HL)             ; dy
    DEC     HL
    LD      E, (HL)             ; dx_lo
    DEC     HL
    LD      D, (HL)             ; dx_hi
    DEC     HL
    LD      B, (HL)             ; msk
    JP      VDP_BTILE_SCROLL_HW

BTC_LOAD_RAM:
    EX      DE, HL              ; HL = VDU_ARGV + 6
    LD      A, (HL)             ; start_id
    DEC     HL
    LD      B, (HL)             ; count
    DEC     HL
    LD      E, (HL)             ; addr_lo
    DEC     HL
    LD      D, (HL)             ; addr_hi
    DEC     HL
    LD      C, (HL)             ; sz (0=8x8, 1=16x16)
    EX      DE, HL              ; HL = addr RAM fuente
    JP      VDP_BTILE_LOAD_RAM

BTC_RECOLOR:
    EX      DE, HL              ; HL = VDU_ARGV + 6
    LD      A, (HL)             ; id
    DEC     HL
    LD      B, (HL)             ; fg
    DEC     HL
    LD      C, (HL)             ; bg
    DEC     HL
    LD      E, (HL)             ; mode (0=1bpp, 1=solido)
    JP      VDP_BTILE_RECOLOR

BTC_SCROLL_BLIT:
    EX      DE, HL              ; HL = VDU_ARGV + 6
    LD      A, (HL)             ; dir (0..3)
    DEC     HL
    LD      B, (HL)             ; px
    DEC     HL
    LD      C, (HL)             ; fill_col
    JP      VDP_BTILE_SCROLL_BLIT

; Subcomando 8: VDU 23, 31, 8, active_page, disp_page, 0,0,0,0,0
;   S5/S6: 0..3 | S7/S8: 0..1 | 255 = sin cambios
BTC_SET_PAGE:
    LD      A, (SCRMOD)
    CP      7
    LD      B, 03H              ; SCREEN 5/6: páginas 0..3
    JR      C, @SP_MASK_OK
    LD      B, 01H              ; SCREEN 7/8: páginas 0..1
@SP_MASK_OK:
    DEC     HL                  ; p1 = active_page (VDU_ARGV + 6)
    LD      A, (HL)
    CP      0FFH
    JR      Z, @SP_DISP
    AND     B
    LD      (ACPAGE), A
@SP_DISP:
    DEC     HL                  ; p2 = disp_page (VDU_ARGV + 5)
    LD      A, (HL)
    CP      0FFH
    RET     Z
    AND     B
    LD      (DPPAGE), A
    RRCA
    RRCA
    RRCA                        ; (disp & mask) << 5
    OR      1FH                 ; Bits 4..0 = 11111b (SCREEN 5..8)
    LD      DE, RG2SAV
    LD      C, 2
    JP      VDP_WR_SAV

; ------------------------------------------------------------------------------
; BTILE_CALC_ATLAS: Calcula (BLK_SX, BLK_SY) en Page 1 para tile A (0..255)
; Entrada:  A = id, (BTILE_TMP_SZ) = 0 (8x8) o 1 (16x16)
; ------------------------------------------------------------------------------
BTILE_CALC_ATLAS_8:
    LD      D, A
    XOR     A
    LD      (BTILE_TMP_SZ), A
    LD      A, D
BTILE_CALC_ATLAS:
    LD      D, A                ; D = id
    CALL    BTILE_IS_WIDE
    LD      E, 5                ; Shift fila base: 5 (32/fila)
    JR      NZ, @CA_BASE_OK
    INC     E                   ; 64/fila en S6/S7 -> shift 6
@CA_BASE_OK:
    LD      A, (BTILE_TMP_SZ)
    OR      A
    JR      Z, @CA_SHIFT_OK
    DEC     E                   ; 16x16 tiene mitad de tiles por fila (-1 shift)
@CA_SHIFT_OK:
    ; Construir mascara de columna = (1 << E) - 1 y calcular fila = id >> E
    LD      B, E
    LD      A, 1
@CA_MKM:
    ADD     A, A
    DJNZ    @CA_MKM
    DEC     A                   ; A = mask (15, 31 o 63)
    AND     D
    LD      L, A
    LD      H, 0
    CALL    @CA_MUL_TILE        ; HL = col * (8 o 16)
    LD      (BLK_SX), HL

    LD      B, E
    LD      A, D
@CA_DIV:
    SRL     A
    DJNZ    @CA_DIV
    LD      L, A
    LD      H, 0
    CALL    @CA_MUL_TILE        ; HL = row * (8 o 16)
    INC     H                   ; +256 (Page 1)
    LD      (BLK_SY), HL
    RET

@CA_MUL_TILE:
    ADD     HL, HL              ; * 2
    ADD     HL, HL              ; * 4
    ADD     HL, HL              ; * 8
    LD      A, (BTILE_TMP_SZ)
    OR      A
    RET     Z
    ADD     HL, HL              ; * 16
    RET

; ------------------------------------------------------------------------------
; VDP_RAW_VRAM_BLIT: Lanza HMMM o LMMM usando OTIR sobre BLK_SX..BLK_NY
; Entrada:  A = comando (VDP_CMD_HMMM / VDP_CMD_LMMM / VDP_CMD_LMMM+TIMP)
; ------------------------------------------------------------------------------
VDP_RAW_VRAM_BLIT:
    LD      (BTILE_TMP_CMD), A
    CALL    WAIT_VDP_READY
    LD      A, 32
    CALL    VDP_SET_R17
    LD      HL, (BLK_SY + 1)    ; L = BLK_SY+1
    LD      A, (BLK_DY + 1)
    LD      H, A                ; H = BLK_DY+1
    PUSH    HL                  ; Guardar originales
    LD      A, L
    OR      A
    JR      NZ, @RB_SYOK
    CALL    VDP_GET_ACT_PAGE
    LD      (BLK_SY + 1), A
@RB_SYOK:
    LD      A, H
    OR      A
    JR      NZ, @RB_DYOK
    CALL    VDP_GET_ACT_PAGE
    LD      (BLK_DY + 1), A
@RB_DYOK:
    LD      HL, BLK_SX
    LD      BC, 12 * 256 + VDP_INDR_PORT
    OTIR                        ; R#32..R#43: SX, SY, DX, DY, NX, NY
    POP     HL
    LD      A, L
    LD      (BLK_SY + 1), A
    LD      A, H
    LD      (BLK_DY + 1), A
    XOR     A
    OUT     (C), A              ; R#44: CLR
    LD      A, (BLK_ARG)
    OUT     (C), A              ; R#45: ARG
    LD      A, (BTILE_TMP_CMD)
    OUT     (C), A              ; R#46: CMR
    EI
    RET

; ------------------------------------------------------------------------------
; VDP_STREAM_CMD: Envia bloque de RAM (HL, BC bytes) a VRAM via LMMC o HMMC
; ------------------------------------------------------------------------------
VDP_STREAM_CMD:
    LD      (BTILE_TMP_CMD), A
    PUSH    HL
    PUSH    BC
    CALL    WAIT_VDP_READY
    POP     BC
    POP     HL

    LD      A, 36
    CALL    VDP_SET_R17
    PUSH    HL                  ; Guardar ptr RAM fuente
    PUSH    BC                  ; Guardar total_bytes
    LD      HL, BLK_DX
    LD      BC, 8 * 256 + VDP_INDR_PORT
    OTIR                        ; R#36..R#43: DX, DY, NX, NY
    POP     BC
    POP     HL
    LD      A, (HL)             ; Primer byte -> R#44
    INC     HL
    OUT     (VDP_INDR_PORT), A
    XOR     A
    OUT     (VDP_INDR_PORT), A  ; R#45: ARG = 0
    LD      A, (BTILE_TMP_CMD)
    OUT     (VDP_INDR_PORT), A  ; R#46: LMMC / HMMC
    DEC     BC
    LD      A, B
    OR      C
    JR      Z, @STR_DONE

    LD      A, 128 + 44         ; R#17 = 44 sin autoincremento
    OUT     (VDP_CTRL_PORT), A
    LD      A, 128 + 17
    OUT     (VDP_CTRL_PORT), A
    LD      A, 2                ; R#15 = 2 (S#2)
    OUT     (VDP_CTRL_PORT), A
    LD      A, 128 + 15
    OUT     (VDP_CTRL_PORT), A
@STR_WAIT:
    IN      A, (VDP_CTRL_PORT)
    RRA                         ; CE -> Carry
    JR      NC, @STR_RESTORE
    RLA
    RLA                         ; TR -> Carry
    JR      NC, @STR_WAIT
    LD      A, (HL)
    INC     HL
    OUT     (VDP_INDR_PORT), A
    DEC     BC
    LD      A, B
    OR      C
    JR      NZ, @STR_WAIT
@STR_RESTORE:
    XOR     A
    OUT     (VDP_CTRL_PORT), A
    LD      A, 128 + 15         ; Restaurar R#15 = 0 (S#0 obligatorio para BIOS)
    OUT     (VDP_CTRL_PORT), A
@STR_DONE:
    EI
    RET

; ------------------------------------------------------------------------------
; VDP_BTILE_DEF_1BPP / VDP_BTILE_DEF_COL: Tiles 1bpp (compatibles con SCREEN 4)
; ------------------------------------------------------------------------------
VDP_BTILE_DEF_1BPP:
    LD      (TILE_LAST_COD), A
    LD      DE, BTILE_LAST_PAT
    LD      B, 8
@D1B_CPY:
    LD      A, (HL)
    LD      (DE), A
    DEC     HL
    INC     DE
    DJNZ    @D1B_CPY
    LD      A, (FORCLR)
    LD      B, A
    LD      A, (BAKCLR)
    LD      C, A
    LD      A, (TILE_LAST_COD)

; Expande BTILE_LAST_PAT con FG=B, BG=C a BTILE_PXBUF y sube al tile A en Page 1
BTILE_UPLOAD_1BPP_UNIFORM:
    PUSH    AF
    LD      HL, BTILE_LAST_PAT
    LD      DE, BTILE_PXBUF
    LD      A, 8
@U1B_ROW:
    PUSH    AF
    LD      A, (HL)
    INC     HL
    CALL    BTILE_EXPAND_ROW
    POP     AF
    DEC     A
    JR      NZ, @U1B_ROW
    POP     AF
BTILE_SEND_PXBUF:
    CALL    BTILE_CALC_ATLAS_8
    LD      HL, (BLK_SX)
    LD      (BLK_DX), HL
    LD      HL, (BLK_SY)
    LD      (BLK_DY), HL
    LD      HL, 8
    LD      (BLK_NX), HL
    LD      (BLK_NY), HL
    LD      HL, BTILE_PXBUF
    LD      BC, 64
    LD      A, VDP_CMD_LMMC
    JP      VDP_STREAM_CMD

; Helper: expande 8 bits de A en 8 bytes en (DE) usando FG=B, BG=C (preserva HL,B,C)
BTILE_EXPAND_ROW:
    PUSH    HL
    LD      H, A
    LD      L, 8
@ER_LP:
    RLC     H
    LD      A, B
    JR      C, @ER_PUT
    LD      A, C
@ER_PUT:
    LD      (DE), A
    INC     DE
    DEC     L
    JR      NZ, @ER_LP
    POP     HL
    RET

VDP_BTILE_DEF_COL:
    LD      DE, BTILE_PXBUF
    LD      IX, BTILE_LAST_PAT
    LD      A, 8
@DC_ROW:
    PUSH    AF
    LD      A, (HL)             ; c_i = (FG << 4) | BG
    DEC     HL
    LD      C, A
    AND     0FH
    CALL    BTILE_MAP_NIBBLE
    LD      B, A                ; BG mapeado
    LD      A, C
    RRCA
    RRCA
    RRCA
    RRCA
    AND     0FH
    CALL    BTILE_MAP_NIBBLE
    LD      C, B                ; C = BG
    LD      B, A                ; B = FG
    LD      A, (IX + 0)
    INC     IX
    CALL    BTILE_EXPAND_ROW
    POP     AF
    DEC     A
    JR      NZ, @DC_ROW
    LD      A, (TILE_LAST_COD)
    JP      BTILE_SEND_PXBUF

; Mapea nibble MSX (0..15) en A al formato de color del modo actual (S6/S5/S7/S8)
BTILE_MAP_NIBBLE:
    PUSH    HL
    PUSH    DE
    LD      E, A
    LD      A, (SCRMOD)
    CP      8
    JR      Z, @MN_S8
    CP      6
    LD      A, E
    JR      NZ, @MN_DONE
    AND     03H                 ; SCREEN 6: 2 bits
    JR      @MN_DONE
@MN_S8:
    LD      D, 0
    LD      HL, MSX16_TO_S8
    ADD     HL, DE
    LD      A, (HL)
@MN_DONE:
    POP     DE
    POP     HL
    RET

; ------------------------------------------------------------------------------
; VDP_BTILE_PUT8 / BTILE_PUT_COMMON: Estampa tile 8x8 o 16x16 en Page 0
; Entrada:  A = id, B = col, C = row, E = mode (0=HMMM, 1=LMMM+TIMP)
; ------------------------------------------------------------------------------
VDP_BTILE_PUT8:
    LD      D, A
    XOR     A
    LD      (BTILE_TMP_SZ), A
    LD      A, D
BTILE_PUT_COMMON:
    PUSH    BC
    PUSH    DE
    CALL    BTILE_CALC_ATLAS
    POP     DE
    POP     BC

    ; Calcular mascara X y multiplicar col/row por 8 o 16
    CALL    BTILE_IS_WIDE
    LD      A, 3FH              ; 64 cols en S6/S7
    JR      Z, @BP_MKX
    LD      A, 1FH              ; 32 cols en S5/S8
@BP_MKX:
    LD      D, A                ; D = mask_x (31 o 63)
    LD      A, (BTILE_TMP_SZ)
    OR      A
    JR      Z, @BP_S8
    SRL     D                   ; 16x16 -> mitad de cols (15 o 31)
    LD      A, 0FH              ; 16 filas
    JR      @BP_COORD
@BP_S8:
    LD      A, 1FH              ; 32 filas (256 px completos)
@BP_COORD:
    AND     C                   ; row & mask_y
    LD      L, A
    LD      H, 0
    CALL    @BP_MUL
    LD      (BLK_DY), HL

    LD      A, B
    AND     D                   ; col & mask_x
    LD      L, A
    LD      H, 0
    CALL    @BP_MUL
    LD      (BLK_DX), HL

    LD      HL, 8
    LD      A, (BTILE_TMP_SZ)
    OR      A
    JR      Z, @BP_DIM_OK
    ADD     HL, HL              ; 16
@BP_DIM_OK:
    LD      (BLK_NX), HL
    LD      (BLK_NY), HL
    XOR     A
    LD      (BLK_ARG), A
    LD      A, E
    OR      A
    LD      A, VDP_CMD_HMMM
    JR      Z, @BP_GO
    LD      A, VDP_CMD_LMMM + VDP_LOGOP_TIMP
@BP_GO:
    JP      VDP_RAW_VRAM_BLIT

@BP_MUL:
    ADD     HL, HL
    ADD     HL, HL
    ADD     HL, HL
    LD      A, (BTILE_TMP_SZ)
    OR      A
    RET     Z
    ADD     HL, HL
    RET

; ------------------------------------------------------------------------------
; VDP_BTILE_BLIT_FREE: Blit libre desde celda 8x8 id (Page 1) a (x, y, w_m, h)
; Entrada:  DE = VDU_ARGV + 6 (id, x_lo, x_hi, y_lo, y_hi, w_mode, h)
; ------------------------------------------------------------------------------
VDP_BTILE_BLIT_FREE:
    EX      DE, HL              ; HL = VDU_ARGV + 6
    LD      A, (HL)             ; id
    DEC     HL
    PUSH    HL
    CALL    BTILE_CALC_ATLAS_8
    POP     HL
    LD      E, (HL)             ; x_lo
    DEC     HL
    LD      D, (HL)             ; x_hi
    DEC     HL
    LD      (BLK_DX), DE
    LD      E, (HL)             ; y_lo
    DEC     HL
    LD      D, (HL)             ; y_hi
    DEC     HL
    LD      (BLK_DY), DE
    LD      B, (HL)             ; w_mode
    DEC     HL
    LD      C, (HL)             ; h
    LD      A, B
    AND     7FH
    JR      NZ, @BF_WOK
    LD      A, 8
@BF_WOK:
    LD      L, A
    LD      H, 0
    LD      (BLK_NX), HL
    LD      A, C
    OR      A
    JR      NZ, @BF_HOK
    LD      A, 8
@BF_HOK:
    LD      L, A
    LD      H, 0
    LD      (BLK_NY), HL
    XOR     A
    LD      (BLK_ARG), A
    BIT     7, B
    JR      Z, @BF_OPAQUE
    LD      A, VDP_CMD_LMMM + VDP_LOGOP_TIMP
    JP      VDP_RAW_VRAM_BLIT
@BF_OPAQUE:
    LD      A, (BLK_DX)
    LD      HL, BLK_NX
    OR      (HL)
    CALL    BTILE_PICK_ALIGN_CMD
    JP      VDP_RAW_VRAM_BLIT

; Elige HMMM si A cumple alineacion horizontal del modo, si no LMMM opaco
BTILE_PICK_ALIGN_CMD:
    LD      C, A
    LD      A, (SCRMOD)
    CP      8
    JR      Z, @PAC_H
    CP      6
    JR      Z, @PAC_4
    BIT     0, C
    JR      Z, @PAC_H
    LD      A, VDP_CMD_LMMM
    RET
@PAC_4:
    LD      A, C
    AND     03H
    JR      Z, @PAC_H
    LD      A, VDP_CMD_LMMM
    RET
@PAC_H:
    LD      A, VDP_CMD_HMMM
    RET

; ------------------------------------------------------------------------------
; VDP_BTILE_SCROLL_HW: Scroll suave hardware (R#23 MSX2/2+, R#25..27 MSX2+)
; Entrada:  A = dy, DE = dx, B = flags (bit0=MSK izq 8px, bit1=SP2 2 paginas)
; ------------------------------------------------------------------------------
VDP_BTILE_SCROLL_HW:
    LD      (SCROLL_Y_POS), A
    PUSH    BC
    PUSH    DE
    LD      DE, RG23SAV
    LD      C, 23
    CALL    VDP_WR_SAV
    CALL    VDP_IS_V9958
    POP     DE
    POP     BC
    RET     NZ
    ; R#27 = (-dx) & 7
    PUSH    BC
    PUSH    DE
    LD      A, E
    NEG
    AND     07H
    LD      DE, RG27SAV
    LD      C, 27
    CALL    VDP_WR_SAV
    POP     DE
    ; R#26 = ((dx + 7) >> 3) & 3Fh
    LD      HL, 7
    ADD     HL, DE
    SRL     H
    RR      L
    SRL     H
    RR      L
    SRL     H
    RR      L
    LD      A, L
    AND     3FH
    LD      DE, RG26SAV
    LD      C, 26
    CALL    VDP_WR_SAV
    ; R#25: bit 1 (MSK) = B.0, bit 0 (SP2) = B.1
    POP     BC
    XOR     A
    BIT     0, B
    JR      Z, @SH_M0
    SET     1, A
@SH_M0:
    BIT     1, B
    JR      Z, @SH_S0
    SET     0, A
@SH_S0:
    LD      DE, RG25SAV
    LD      C, 25
    JP      VDP_WR_SAV

; ------------------------------------------------------------------------------
; VDP_BTILE_LOAD_RAM: Sube N tiles RAW multicolor desde RAM (P0/P2/P3) a Page 1
; Entrada:  A = start_id, B = count (0=256), HL = addr RAM, C = sz (0=8x8,1=16x16)
; ------------------------------------------------------------------------------
VDP_BTILE_LOAD_RAM:
    LD      (BTILE_TMP_ID), A
    LD      A, C
    LD      (BTILE_TMP_SZ), A
    PUSH    BC
    PUSH    HL
    LD      A, (SCRMOD)
    LD      HL, 32              ; S5/S7: 32B por 8x8
    CP      6
    JR      NZ, @LR_C8
    LD      HL, 16              ; S6: 16B
    JR      @LR_SZ
@LR_C8:
    CP      8
    JR      NZ, @LR_SZ
    LD      HL, 64              ; S8: 64B
@LR_SZ:
    LD      A, C
    OR      A
    JR      Z, @LR_OK
    ADD     HL, HL
    ADD     HL, HL              ; 16x16 = x4 bytes
@LR_OK:
    LD      (BTILE_TMP_BPT), HL
    POP     HL
    POP     BC
@LR_LP:
    PUSH    BC
    PUSH    HL
    LD      A, (BTILE_TMP_ID)
    CALL    BTILE_CALC_ATLAS
    LD      HL, (BLK_SX)
    LD      (BLK_DX), HL
    LD      HL, (BLK_SY)
    LD      (BLK_DY), HL
    LD      HL, 8
    LD      A, (BTILE_TMP_SZ)
    OR      A
    JR      Z, @LR_DIM
    ADD     HL, HL
@LR_DIM:
    LD      (BLK_NX), HL
    LD      (BLK_NY), HL
    POP     HL
    LD      BC, (BTILE_TMP_BPT)
    LD      A, VDP_CMD_HMMC
    CALL    VDP_STREAM_CMD
    LD      A, (BTILE_TMP_ID)
    INC     A
    LD      (BTILE_TMP_ID), A
    POP     BC
    DJNZ    @LR_LP
    RET

; ------------------------------------------------------------------------------
; VDP_BTILE_RECOLOR: Recolorea ultimo 1bpp (E=0) o rellena solido (E=1) en Page 1
; ------------------------------------------------------------------------------
VDP_BTILE_RECOLOR:
    LD      D, E
    LD      E, A
    LD      A, D
    OR      A
    LD      A, E
    JP      Z, BTILE_UPLOAD_1BPP_UNIFORM
    PUSH    BC
    CALL    BTILE_CALC_ATLAS_8
    LD      HL, (BLK_SX)
    LD      (BLK_DX), HL
    LD      HL, (BLK_SY)
    LD      (BLK_DY), HL
    LD      HL, 8
    LD      (BLK_NX), HL
    LD      (BLK_NY), HL
    POP     BC
    LD      A, B
    JP      VDP_RAW_LMMV

; ------------------------------------------------------------------------------
; VDP_BTILE_SCROLL_BLIT: Scroll de pantalla completa en Page 0 por blitter VDP
; Entrada:  A = dir (0=Izq, 1=Der, 2=Arr, 3=Aba), B = px (1..64), C = fill_col
; ------------------------------------------------------------------------------
VDP_BTILE_SCROLL_BLIT:
    LD      D, A
    LD      A, B
    OR      A
    RET     Z
    LD      L, A
    LD      H, 0
    LD      (BTILE_TMP_PX), HL
    LD      A, C
    LD      (BTILE_TMP_COL), A

    ; Inicializacion comun: SX=SY=DX=DY=ARG=0, NX=W, NY=H
    LD      HL, 0
    LD      (BLK_SX), HL
    LD      (BLK_SY), HL
    LD      (BLK_DX), HL
    LD      (BLK_DY), HL
    XOR     A
    LD      (BLK_ARG), A
    LD      HL, (VDU_GVXW)
    LD      (BLK_NX), HL
    LD      HL, (VDU_GVXH)
    LD      (BLK_NY), HL

    LD      A, D
    CP      2
    JR      NC, @SB_VERT

    ; --- Horizontal (dir 0 = Izq, dir 1 = Der): NX = W - px ---
    LD      HL, (VDU_GVXW)
    LD      DE, (BTILE_TMP_PX)
    OR      A
    SBC     HL, DE
    RET     C
    RET     Z
    LD      (BLK_NX), HL
    OR      A
    JR      NZ, @SB_RIGHT
    ; Izquierda: SX = px, relleno en DX = W - px
    LD      (BLK_SX), DE
    PUSH    HL                  ; Guardar fill_DX = W - px
    JR      @SB_HGO
@SB_RIGHT:
    ; Derecha: DIX=1, SX = W-px-1, DX = W-1, relleno en DX = 0
    DEC     HL
    LD      (BLK_SX), HL
    LD      HL, (VDU_GVXW)
    DEC     HL
    LD      (BLK_DX), HL
    LD      A, 04H
    LD      (BLK_ARG), A
    LD      HL, 0
    PUSH    HL                  ; Guardar fill_DX = 0
@SB_HGO:
    LD      A, (BTILE_TMP_PX)
    CALL    BTILE_PICK_ALIGN_CMD
    CALL    VDP_RAW_VRAM_BLIT
    POP     HL                  ; fill_DX
    LD      (BLK_DX), HL
    LD      HL, (BTILE_TMP_PX)
    LD      (BLK_NX), HL
    LD      A, (BTILE_TMP_COL)
    JP      VDP_RAW_LMMV

@SB_VERT:
    ; --- Vertical (dir 2 = Arr, dir 3 = Aba): NY = H - px ---
    CP      4
    RET     NC
    LD      HL, (VDU_GVXH)
    LD      DE, (BTILE_TMP_PX)
    OR      A
    SBC     HL, DE
    RET     C
    RET     Z
    LD      (BLK_NY), HL
    CP      3
    JR      Z, @SB_DOWN
    ; Arriba: SY = px, relleno en DY = H - px
    LD      (BLK_SY), DE
    PUSH    HL                  ; Guardar fill_DY = H - px
    JR      @SB_VGO
@SB_DOWN:
    ; Abajo: DIY=1, SY = H-px-1, DY = H-1, relleno en DY = 0
    DEC     HL
    LD      (BLK_SY), HL
    LD      HL, (VDU_GVXH)
    DEC     HL
    LD      (BLK_DY), HL
    LD      A, 08H
    LD      (BLK_ARG), A
    LD      HL, 0
    PUSH    HL                  ; Guardar fill_DY = 0
@SB_VGO:
    LD      A, VDP_CMD_HMMM
    CALL    VDP_RAW_VRAM_BLIT
    POP     HL                  ; fill_DY
    LD      (BLK_DY), HL
    LD      HL, (BTILE_TMP_PX)
    LD      (BLK_NY), HL
    LD      A, (BTILE_TMP_COL)
    JP      VDP_RAW_LMMV

; ==============================================================================
; CARACTERES REDEFINIBLES UDG (VDU 23, 224..255, b1..b8)
; ==============================================================================

; ------------------------------------------------------------------------------
; VDP_RESET_UDGS: Limpia la máscara de UDGs definidos (llamado en VDU 22)
; ------------------------------------------------------------------------------
VDP_RESET_UDGS:
    XOR     A
    LD      HL, UDG_DEFINED
    LD      (HL), A
    INC     HL
    LD      (HL), A
    INC     HL
    LD      (HL), A
    INC     HL
    LD      (HL), A
    RET

; ------------------------------------------------------------------------------
; UDG_GET_BITMASK: Calcula puntero en UDG_DEFINED (HL) y máscara de bit (A)
; Entrada:  A = código de carácter (224..255)
; Salida:   HL = dirección del byte en UDG_DEFINED, A = bitmask (1 << (idx & 7))
; ------------------------------------------------------------------------------
UDG_GET_BITMASK:
    SUB     224                 ; A = 0..31
    LD      B, A
    AND     07H                 ; Bit 0..7
    INC     A
    LD      C, A
    LD      A, 80H
@SHIFT_MASK:
    RLCA
    DEC     C
    JR      NZ, @SHIFT_MASK     ; A = 1 << (idx & 7)
    PUSH    AF
    LD      A, B
    RRCA
    RRCA
    RRCA
    AND     03H                 ; Byte 0..3
    LD      E, A
    LD      D, 0
    LD      HL, UDG_DEFINED
    ADD     HL, DE
    POP     AF
    RET

; ------------------------------------------------------------------------------
; VDP_IS_UDG_DEFINED: Comprueba si el carácter A (224..255) tiene UDG definido
; Salida:   Zero = 0 (NZ) si está definido, Zero = 1 (Z) si no lo está
; ------------------------------------------------------------------------------
VDP_IS_UDG_DEFINED:
    CP      224
    JR      C, @NOT_DEF
    PUSH    DE
    CALL    UDG_GET_BITMASK
    AND     (HL)
    POP     DE
    RET
@NOT_DEF:
    XOR     A                   ; Z = 1 (no definido)
    RET

; ------------------------------------------------------------------------------
; VDP_DEFINE_UDG: Guarda un patrón 8x8 desde VDU_ARGV+7..VDU_ARGV+0
; Entrada:  A = código de carácter (224..255), HL = puntero a VDU_ARGV + 7 (b1)
; ------------------------------------------------------------------------------
VDP_DEFINE_UDG:
    PUSH    AF
    PUSH    HL
    CALL    UDG_GET_BITMASK
    OR      (HL)
    LD      (HL), A             ; Marcar UDG como definido
    POP     HL                  ; HL = puntero a b1 (VDU_ARGV + 7)
    POP     AF
    SUB     224                 ; A = 0..31
    LD      E, A
    LD      D, 0
    EX      DE, HL              ; HL = idx, DE = src (VDU_ARGV + 7)
    ADD     HL, HL              ; * 2
    ADD     HL, HL              ; * 4
    ADD     HL, HL              ; * 8
    LD      BC, UDG_BITMAPS
    ADD     HL, BC              ; HL = destino en UDG_BITMAPS
    LD      B, 8
@COPY_UDG:
    LD      A, (DE)
    LD      (HL), A
    INC     HL
    DEC     DE                  ; VDU_ARGV está en orden inverso (+7..+0)
    DJNZ    @COPY_UDG
    RET

; ------------------------------------------------------------------------------
; FETCH_CHAR_GLYPH: Obtiene puntero HL al glifo 1bpp (8 bytes) del carácter A.
;   - Si A (224..255) tiene UDG definido -> devuelve HL en UDG_BITMAPS
;   - Si no -> lee los 8 bytes de la fuente ROM (CGPNT) vía RDSLT a CHAR_GLYPH_BUF
; Destruye: AF, BC, DE, HL
; ------------------------------------------------------------------------------
FETCH_CHAR_GLYPH:
    PUSH    AF
    CALL    VDP_IS_UDG_DEFINED
    JR      Z, @FCG_ROM
    POP     AF
    SUB     224
    LD      L, A
    LD      H, 0
    ADD     HL, HL
    ADD     HL, HL
    ADD     HL, HL
    LD      DE, UDG_BITMAPS
    ADD     HL, DE
    RET
@FCG_ROM:
    POP     AF
    LD      L, A
    LD      H, 0
    ADD     HL, HL              ; * 2
    ADD     HL, HL              ; * 4
    ADD     HL, HL              ; * 8
    LD      DE, (CGPNT + 1)     ; Base de la fuente en ROM BIOS (Página 0)
    ADD     HL, DE
    LD      DE, CHAR_GLYPH_BUF
    LD      B, 8
@FCG_LP:
    PUSH    BC
    PUSH    DE
    PUSH    HL
    LD      A, (CGPNT)          ; Slot de la ROM de fuentes
    CALL    RDSLT               ; Lee (HL) de Página 0 ROM -> A (deja DI)
    POP     HL
    POP     DE
    POP     BC
    LD      (DE), A
    INC     HL
    INC     DE
    DJNZ    @FCG_LP
    EI
    LD      HL, CHAR_GLYPH_BUF
    RET

; ------------------------------------------------------------------------------
; VDP_DRAW_CHAR_V4: Renderiza carácter A en modo VDU 4 (opaco FORCLR/BAKCLR)
;   - SCREEN 6/7: 6x8 píxeles (80 col x 26 filas, 48 bytes vía LMMC)
;   - SCREEN 5/8: 8x8 píxeles (32 col x 26 filas, 64 bytes vía LMMC)
;   - Respeta ACPAGE y soporta ROM + UDGs sin llamar a BIOS GRPPRT.
; Entrada:  A = código (0..255), DE = X px, HL = Y px (0..200)
; ------------------------------------------------------------------------------
VDP_DRAW_CHAR_V4:
    LD      (BLK_DX), DE
    LD      E, L                ; E = Y bajo (0..200)
    PUSH    AF                  ; Guardar código de carácter
    CALL    VDP_GET_ACT_PAGE
    LD      D, A                ; D = ACPAGE enmascarado (0..3 en S5/6, 0..1 en S7/8)
    LD      (BLK_DY), DE
    CALL    VDP_GET_CHAR_WIDTH
    LD      (CHAR_WIDTH), A
    LD      L, A
    LD      H, 0
    LD      (BLK_NX), HL        ; NX = 6 u 8
    LD      HL, 8
    LD      (BLK_NY), HL        ; NY = 8
    POP     AF
    CALL    FETCH_CHAR_GLYPH    ; HL = puntero a 8 bytes del glifo 1bpp

    ; Expandir 8 filas x CHAR_WIDTH píxeles en BTILE_PXBUF (48 o 64 bytes)
    LD      A, (FORCLR)
    LD      B, A
    LD      A, (BAKCLR)
    LD      C, A
    LD      DE, BTILE_PXBUF
    LD      A, 8
@DC4_ROW:
    PUSH    AF
    LD      A, (HL)             ; Byte de la fila actual (bit 7 = izquierda)
    INC     HL
    PUSH    HL
    LD      H, A
    LD      A, (CHAR_WIDTH)
    LD      L, A
@DC4_COL:
    RLC     H                   ; Bit 7 -> Carry
    LD      A, B                ; FG
    JR      C, @DC4_PUT
    LD      A, C                ; BG
@DC4_PUT:
    LD      (DE), A
    INC     DE
    DEC     L
    JR      NZ, @DC4_COL
    POP     HL
    POP     AF
    DEC     A
    JR      NZ, @DC4_ROW

    ; Total bytes = CHAR_WIDTH * 8 (48 en S6/S7, 64 en S5/S8)
    LD      A, (CHAR_WIDTH)
    ADD     A, A
    ADD     A, A
    ADD     A, A
    LD      C, A
    LD      B, 0
    LD      HL, BTILE_PXBUF
    LD      A, VDP_CMD_LMMC
    JP      VDP_STREAM_CMD

; ------------------------------------------------------------------------------
; VDP_DRAW_CHAR_V5: Renderiza carácter A en modo VDU 5 (transparente, 6x8 u 8x8)
;   - Recorta píxel a píxel contra el viewport gráfico [GVOX..GVEX, GVOY..GVEY]
;   - Respeta COLOR, LOG_OP y ACPAGE (soporta ROM + UDGs).
; Entrada:  A = código (0..255), DE = X px (con signo), HL = Y px (con signo)
; ------------------------------------------------------------------------------
VDP_DRAW_CHAR_V5:
    LD      (UDG_CUR_X), DE
    LD      (UDG_CUR_Y), HL
    PUSH    AF
    CALL    VDP_GET_CHAR_WIDTH
    LD      (CHAR_WIDTH), A
    POP     AF
    CALL    FETCH_CHAR_GLYPH    ; HL = puntero a 8 bytes del glifo 1bpp

    LD      B, 8                ; 8 filas
@DC5_ROW:
    PUSH    BC
    LD      A, (HL)             ; Byte de la fila actual (bit 7 = izquierda)
    INC     HL
    PUSH    HL
    OR      A
    JR      Z, @DC5_NEXT        ; Fila vacía: saltar rápido

    LD      DE, (UDG_CUR_X)
    LD      HL, (UDG_CUR_Y)
    LD      C, A                ; C = patrón de bits de la fila
    LD      A, (CHAR_WIDTH)
    LD      B, A                ; B = 6 (S6/S7) u 8 (S5/S8) píxeles
@DC5_COL:
    RLC     C                   ; Bit 7 -> Carry
    JR      NC, @DC5_SKIP
    PUSH    BC
    PUSH    DE
    PUSH    HL
    LD      (END_X), DE
    LD      (END_Y), HL
    CALL    VDP_PLOT_POINT      ; PSET recortado al viewport + LOG_OP + ACPAGE
    POP     HL
    POP     DE
    POP     BC
@DC5_SKIP:
    INC     DE
    DJNZ    @DC5_COL

@DC5_NEXT:
    LD      HL, (UDG_CUR_Y)
    INC     HL
    LD      (UDG_CUR_Y), HL
    POP     HL
    POP     BC
    DJNZ    @DC5_ROW
    RET

; ==============================================================================
; RECORTE DE LINEAS CONTRA VIEWPORT (COHEN-SUTHERLAND 16 BITS CON SIGNO)
; ==============================================================================

; ------------------------------------------------------------------------------
; COMPUTE_OUTCODE: Calcula el código de región (4 bits) de un punto (DE, HL)
; Entrada:  DE = Coordenada X con signo, HL = Coordenada Y con signo
; Salida:   A = Código de región (Bit0=IZQ, Bit1=DER, Bit2=ARR, Bit3=ABA)
; Destruye: AF, B, DE, HL
; ------------------------------------------------------------------------------
COMPUTE_OUTCODE:
    LD      B, 0
    PUSH    HL                  ; Guardar Y
    EX      DE, HL              ; HL = X
    LD      DE, (VDU_GVOX)
    CALL    CMP_SIGNED_HL_DE    ; ¿X < VDU_GVOX?
    JR      NC, @CHK_RIGHT
    SET     0, B                ; Fuera por la izquierda
    JR      @CHK_Y
@CHK_RIGHT:
    EX      DE, HL              ; DE = X
    LD      HL, (VDU_GVEX)
    CALL    CMP_SIGNED_HL_DE    ; ¿VDU_GVEX < X? (X > VDU_GVEX)
    JR      NC, @CHK_Y
    SET     1, B                ; Fuera por la derecha
@CHK_Y:
    POP     HL                  ; HL = Y
    LD      DE, (VDU_GVOY)
    CALL    CMP_SIGNED_HL_DE    ; ¿Y < VDU_GVOY?
    JR      NC, @CHK_BOTTOM
    SET     2, B                ; Fuera por arriba
    JR      @DONE
@CHK_BOTTOM:
    EX      DE, HL              ; DE = Y
    LD      HL, (VDU_GVEY)
    CALL    CMP_SIGNED_HL_DE    ; ¿VDU_GVEY < Y? (Y > VDU_GVEY)
    JR      NC, @DONE
    SET     3, B                ; Fuera por abajo
@DONE:
    LD      A, B
    RET

; ------------------------------------------------------------------------------
; CLIP_LINE_CS: Recorta el segmento (CLIP_X0, CLIP_Y0)-(CLIP_X1, CLIP_Y1)
; Salida:   Carry = 0 -> Línea visible (extremos actualizados en CLIP_X0..Y1)
;           Carry = 1 -> Línea completamente fuera del viewport (no dibujar)
; ------------------------------------------------------------------------------
CLIP_LINE_CS:
    LD      DE, (CLIP_X0)
    LD      HL, (CLIP_Y0)
    CALL    COMPUTE_OUTCODE
    LD      (CLIP_CODE0), A

    LD      DE, (CLIP_X1)
    LD      HL, (CLIP_Y1)
    CALL    COMPUTE_OUTCODE
    LD      (CLIP_CODE1), A

@LOOP:
    LD      A, (CLIP_CODE0)
    LD      B, A
    LD      A, (CLIP_CODE1)
    LD      C, A

    OR      B                   ; ¿Ambos extremos dentro (CODE0 | CODE1 == 0)?
    JR      NZ, @CHECK_REJECT
    OR      A                   ; Carry = 0: aceptar segmento
    RET

@CHECK_REJECT:
    LD      A, B
    AND     C                   ; ¿Comparten región externa (CODE0 & CODE1 != 0)?
    JR      Z, @DO_CLIP
    SCF                         ; Carry = 1: rechazar segmento
    RET

@DO_CLIP:
    ; Seleccionar un extremo que esté fuera (prioridad a P0)
    LD      A, B
    OR      A
    JR      NZ, @USE_CODE0
    LD      A, C
@USE_CODE0:
    LD      (CLIP_COUT), A

    ; Probar bordes horizontales (abajo / arriba)
    BIT     3, A
    JR      Z, @TRY_TOP
    LD      HL, (VDU_GVEY)      ; Intersección con borde inferior
    JR      @CLIP_HORIZ_EDGE

@TRY_TOP:
    BIT     2, A
    JR      Z, @TRY_RIGHT
    LD      HL, (VDU_GVOY)      ; Intersección con borde superior

@CLIP_HORIZ_EDGE:
    ; NEW_Y = Y_EDGE, NEW_X = X0 + (DX * (Y_EDGE - Y0)) / DY
    LD      (CLIP_NEW_Y), HL
    LD      DE, (CLIP_Y0)
    OR      A
    SBC     HL, DE              ; HL = Y_EDGE - Y0
    PUSH    HL

    LD      HL, (CLIP_X1)
    LD      DE, (CLIP_X0)
    OR      A
    SBC     HL, DE
    EX      DE, HL              ; DE = DX = X1 - X0

    LD      HL, (CLIP_Y1)
    LD      BC, (CLIP_Y0)
    OR      A
    SBC     HL, BC
    LD      B, H
    LD      C, L                ; BC = DY = Y1 - Y0 (garantizado != 0)

    POP     HL                  ; HL = Y_EDGE - Y0
    CALL    MUL_DIV_SIGNED
    LD      DE, (CLIP_X0)
    ADD     HL, DE
    LD      (CLIP_NEW_X), HL
    JR      @UPDATE_ENDPOINT

@TRY_RIGHT:
    BIT     1, A
    JR      Z, @TRY_LEFT
    LD      HL, (VDU_GVEX)      ; Intersección con borde derecho
    JR      @CLIP_VERT_EDGE

@TRY_LEFT:
    LD      HL, (VDU_GVOX)      ; Intersección con borde izquierdo

@CLIP_VERT_EDGE:
    ; NEW_X = X_EDGE, NEW_Y = Y0 + (DY * (X_EDGE - X0)) / DX
    LD      (CLIP_NEW_X), HL
    LD      DE, (CLIP_X0)
    OR      A
    SBC     HL, DE              ; HL = X_EDGE - X0
    PUSH    HL

    LD      HL, (CLIP_Y1)
    LD      DE, (CLIP_Y0)
    OR      A
    SBC     HL, DE
    EX      DE, HL              ; DE = DY = Y1 - Y0

    LD      HL, (CLIP_X1)
    LD      BC, (CLIP_X0)
    OR      A
    SBC     HL, BC
    LD      B, H
    LD      C, L                ; BC = DX = X1 - X0 (garantizado != 0)

    POP     HL                  ; HL = X_EDGE - X0
    CALL    MUL_DIV_SIGNED
    LD      DE, (CLIP_Y0)
    ADD     HL, DE
    LD      (CLIP_NEW_Y), HL

@UPDATE_ENDPOINT:
    LD      A, (CLIP_COUT)
    LD      B, A
    LD      A, (CLIP_CODE0)
    CP      B
    JR      NZ, @UPDATE_P1

    LD      DE, (CLIP_NEW_X)
    LD      (CLIP_X0), DE
    LD      HL, (CLIP_NEW_Y)
    LD      (CLIP_Y0), HL
    CALL    COMPUTE_OUTCODE
    LD      (CLIP_CODE0), A
    JP      @LOOP

@UPDATE_P1:
    LD      DE, (CLIP_NEW_X)
    LD      (CLIP_X1), DE
    LD      HL, (CLIP_NEW_Y)
    LD      (CLIP_Y1), HL
    CALL    COMPUTE_OUTCODE
    LD      (CLIP_CODE1), A
    JP      @LOOP

; ------------------------------------------------------------------------------
; VDP_DRAW_LINE: Dibuja una línea recortada contra el viewport activo.
; Preserva START_X, START_Y, END_X y END_Y para mantener el cursor gráfico real.
; ------------------------------------------------------------------------------
VDP_DRAW_LINE:
    LD      HL, (START_X)
    PUSH    HL
    LD      (CLIP_X0), HL
    LD      HL, (START_Y)
    PUSH    HL
    LD      (CLIP_Y0), HL
    LD      HL, (END_X)
    PUSH    HL
    LD      (CLIP_X1), HL
    LD      HL, (END_Y)
    PUSH    HL
    LD      (CLIP_Y1), HL

    CALL    CLIP_LINE_CS
    JR      C, @RESTORE_COORDS  ; Fuera del viewport: no dibujar

    LD      HL, (CLIP_X0)
    LD      (START_X), HL
    LD      HL, (CLIP_Y0)
    LD      (START_Y), HL
    LD      HL, (CLIP_X1)
    LD      (END_X), HL
    LD      HL, (CLIP_Y1)
    LD      (END_Y), HL

    LD      A, VDP_CMD_LINE
    LD      (VDP_CMD), A
    CALL    VDP_EXEC_GENERIC_CMD

@RESTORE_COORDS:
    POP     HL
    LD      (END_Y), HL
    POP     HL
    LD      (END_X), HL
    POP     HL
    LD      (START_Y), HL
    POP     HL
    LD      (START_X), HL
    RET


; ==============================================================================
; LINEAS PUNTEADAS Y OMISION DE EXTREMOS (PLOT 8..63 Y VDU 23, 6)
; ==============================================================================

; ------------------------------------------------------------------------------
; VDP_RESET_DOT_PATTERN: Restaura el patrón punteado por defecto (AAH x 8)
; ------------------------------------------------------------------------------
VDP_RESET_DOT_PATTERN:
    LD      HL, DOT_PATTERN
    LD      B, 8
    LD      A, 0AAH
@RST_DOT:
    LD      (HL), A
    INC     HL
    DJNZ    @RST_DOT
    XOR     A
    LD      (DOT_INDEX), A
    RET

; ------------------------------------------------------------------------------
; VDP_SET_DOT_PATTERN: Copia 8 bytes de patrón desde VDU_ARGV+7..+0 (VDU 23, 6)
; Entrada:  HL = puntero a VDU_ARGV + 7 (primer byte b1 en orden inverso)
; ------------------------------------------------------------------------------
VDP_SET_DOT_PATTERN:
    LD      DE, DOT_PATTERN
    LD      B, 8
@CPY_DOT:
    LD      A, (HL)
    LD      (DE), A
    DEC     HL
    INC     DE
    DJNZ    @CPY_DOT
    XOR     A
    LD      (DOT_INDEX), A
    RET

; ------------------------------------------------------------------------------
; DOT_NEXT_BIT: Devuelve el siguiente bit del patrón de 64 bits y avanza índice
; Salida:   Carry = 1 si debe pintar el píxel, Carry = 0 si debe omitirlo
; Destruye: AF, B, DE, HL
; ------------------------------------------------------------------------------
DOT_NEXT_BIT:
    LD      A, (DOT_INDEX)
    LD      B, A
    INC     A
    AND     3FH                 ; Módulo 64
    LD      (DOT_INDEX), A

    LD      A, B
    RRCA
    RRCA
    RRCA
    AND     07H                 ; Byte 0..7
    LD      E, A
    LD      D, 0
    LD      HL, DOT_PATTERN
    ADD     HL, DE
    LD      A, (HL)             ; Byte del patrón

    LD      E, A
    LD      A, B
    AND     07H                 ; Bit 0..7 (0 = MSB bit 7)
    INC     A
    LD      B, A
    LD      A, E
@SH_DOT:
    RLCA                        ; Desplaza el bit objetivo hacia Carry
    DJNZ    @SH_DOT
    RET

; ------------------------------------------------------------------------------
; VDP_PSET_LOGOP: Pinta un píxel ya recortado en (BR_X, BR_Y) con COLOR/LOG_OP
; Destruye: AF, C, DE, HL
; ------------------------------------------------------------------------------
VDP_PSET_LOGOP:
    LD      HL, (BR_X)
    LD      DE, (BR_Y)
    JP      VDP_PSET_HL_DE

; ------------------------------------------------------------------------------
; VDP_DRAW_STYLED_LINE: Trazado de líneas PLOT 0..63 (híbrido VDP / Bresenham)
; Entrada:  START_X/Y, END_X/Y, COLOR, LOG_OP, A = código PLOT k (0..63)
;   - Si (k & 38H) == 0 (PLOT 0..7): usa VDP_DRAW_LINE por hardware (rápido)
;   - Si (k & 38H) != 0 (PLOT 8..63): recorta con Cohen-Sutherland y traza
;     con Bresenham respetando bit 3 (sin fin), bit 4 (punteada), bit 5 (sin inicio)
; Preserva: START_X, START_Y, END_X, END_Y
; ------------------------------------------------------------------------------
VDP_DRAW_STYLED_LINE:
    AND     38H                 ; Aislar bits 3 (no end), 4 (dot), 5 (no start)
    JP      Z, VDP_DRAW_LINE    ; Línea sólida normal -> aceleración hardware

    LD      (LINE_STYLE), A

    ; Si es punteada (bit 4 = 1) y NO omite inicio (bit 5 = 0), reiniciar patrón
    BIT     4, A
    JR      Z, @STYLE_CLIP
    BIT     5, A
    JR      NZ, @STYLE_CLIP
    XOR     A
    LD      (DOT_INDEX), A

@STYLE_CLIP:
    ; Copiar coordenadas a CLIP_X0..Y1 y recortar contra el viewport activo
    LD      HL, (START_X)
    LD      (CLIP_X0), HL
    LD      HL, (START_Y)
    LD      (CLIP_Y0), HL
    LD      HL, (END_X)
    LD      (CLIP_X1), HL
    LD      HL, (END_Y)
    LD      (CLIP_Y1), HL

    CALL    CLIP_LINE_CS
    RET     C                   ; Fuera del viewport: nada que dibujar

    ; Si el extremo inicial fue recortado, no omitir el nuevo inicio
    LD      HL, (CLIP_X0)
    LD      DE, (START_X)
    OR      A
    SBC     HL, DE
    LD      A, H
    OR      L
    JR      NZ, @CLR_OMIT_START
    LD      HL, (CLIP_Y0)
    LD      DE, (START_Y)
    OR      A
    SBC     HL, DE
    LD      A, H
    OR      L
    JR      Z, @CHK_CLIP_END
@CLR_OMIT_START:
    LD      A, (LINE_STYLE)
    RES     5, A
    LD      (LINE_STYLE), A

@CHK_CLIP_END:
    ; Si el extremo final fue recortado, no omitir el nuevo final
    LD      HL, (CLIP_X1)
    LD      DE, (END_X)
    OR      A
    SBC     HL, DE
    LD      A, H
    OR      L
    JR      NZ, @CLR_OMIT_END
    LD      HL, (CLIP_Y1)
    LD      DE, (END_Y)
    OR      A
    SBC     HL, DE
    LD      A, H
    OR      L
    JR      Z, @INIT_BRES
@CLR_OMIT_END:
    LD      A, (LINE_STYLE)
    RES     3, A
    LD      (LINE_STYLE), A

@INIT_BRES:
    ; Inicializar punto actual (BR_X, BR_Y) = (CLIP_X0, CLIP_Y0)
    LD      HL, (CLIP_X0)
    LD      (BR_X), HL
    LD      HL, (CLIP_Y0)
    LD      (BR_Y), HL

    ; Calcular BR_DX = |CLIP_X1 - CLIP_X0| y BR_SX (+1 o -1)
    LD      HL, (CLIP_X1)
    LD      DE, (CLIP_X0)
    OR      A
    SBC     HL, DE
    BIT     7, H
    JR      NZ, @BR_DX_NEG
    LD      DE, 1
    JR      @BR_DX_OK
@BR_DX_NEG:
    CALL    CPL_HL
    LD      DE, 0FFFFH
@BR_DX_OK:
    LD      (BR_DX), HL
    LD      (BR_SX), DE

    ; Calcular BR_NEG_DY = -|CLIP_Y1 - CLIP_Y0| y BR_SY (+1 o -1)
    LD      HL, (CLIP_Y1)
    LD      DE, (CLIP_Y0)
    OR      A
    SBC     HL, DE
    BIT     7, H
    JR      NZ, @BR_DY_NEG
    CALL    CPL_HL              ; HL = -|dy|
    LD      DE, 1
    JR      @BR_DY_OK
@BR_DY_NEG:
    ; HL ya es negativo (-|dy|)
    LD      DE, 0FFFFH
@BR_DY_OK:
    LD      (BR_NEG_DY), HL
    LD      (BR_SY), DE

    ; BR_ERR = BR_DX + BR_NEG_DY (= dx - dy)
    LD      DE, (BR_DX)
    ADD     HL, DE
    LD      (BR_ERR), HL

    LD      A, 1
    LD      (BR_IS_FIRST), A

@BR_LOOP:
    ; 1. Comprobar si estamos en el último píxel (BR_X == CLIP_X1 y BR_Y == CLIP_Y1)
    LD      HL, (BR_X)
    LD      DE, (CLIP_X1)
    OR      A
    SBC     HL, DE
    LD      A, H
    OR      L
    JR      NZ, @BR_NOT_LAST
    LD      HL, (BR_Y)
    LD      DE, (CLIP_Y1)
    OR      A
    SBC     HL, DE
    LD      A, H
    OR      L
    JR      NZ, @BR_NOT_LAST
    LD      B, 1                ; B = 1 -> es el último píxel
    JR      @BR_CHK_PLOT
@BR_NOT_LAST:
    LD      B, 0                ; B = 0 -> no es el último píxel

@BR_CHK_PLOT:
    PUSH    BC                  ; Preservar flag de último píxel en B

    ; Comprobar omisión del primer píxel (bit 5)
    LD      A, (BR_IS_FIRST)
    OR      A
    JR      Z, @BR_CHK_LAST
    XOR     A
    LD      (BR_IS_FIRST), A
    LD      A, (LINE_STYLE)
    BIT     5, A
    JR      NZ, @BR_SKIP_PLOT

@BR_CHK_LAST:
    ; Comprobar omisión del último píxel (bit 3)
    LD      A, B
    OR      A
    JR      Z, @BR_CHK_DOT
    LD      A, (LINE_STYLE)
    BIT     3, A
    JR      NZ, @BR_SKIP_PLOT

@BR_CHK_DOT:
    ; Comprobar patrón punteado (bit 4)
    LD      A, (LINE_STYLE)
    BIT     4, A
    JR      Z, @BR_DO_PLOT
    CALL    DOT_NEXT_BIT
    JR      NC, @BR_SKIP_PLOT

@BR_DO_PLOT:
    CALL    VDP_PSET_LOGOP

@BR_SKIP_PLOT:
    POP     BC                  ; Recuperar flag de último píxel en B
    LD      A, B
    OR      A
    RET     NZ                  ; Fin de la línea tras procesar el último píxel

    ; 2. Paso Bresenham: BR_E2 = BR_ERR * 2
    LD      HL, (BR_ERR)
    ADD     HL, HL
    LD      (BR_E2), HL

    ; Si e2 > -dy (BR_NEG_DY < BR_E2 -> Carry = 1): err += -dy; x += sx
    EX      DE, HL              ; DE = BR_E2
    LD      HL, (BR_NEG_DY)
    CALL    CMP_SIGNED_HL_DE
    JR      NC, @BR_CHK_Y
    LD      HL, (BR_ERR)
    LD      DE, (BR_NEG_DY)
    ADD     HL, DE
    LD      (BR_ERR), HL
    LD      HL, (BR_X)
    LD      DE, (BR_SX)
    ADD     HL, DE
    LD      (BR_X), HL

@BR_CHK_Y:
    ; Si e2 < dx (BR_E2 < BR_DX -> Carry = 1): err += dx; y += sy
    LD      HL, (BR_E2)
    LD      DE, (BR_DX)
    CALL    CMP_SIGNED_HL_DE
    JP      NC, @BR_LOOP
    LD      HL, (BR_ERR)
    ADD     HL, DE              ; DE ya es BR_DX
    LD      (BR_ERR), HL
    LD      HL, (BR_Y)
    LD      DE, (BR_SY)
    ADD     HL, DE
    LD      (BR_Y), HL
    JP      @BR_LOOP

; ------------------------------------------------------------------------------
; VDP_FILL_RECT: Rellena un rectángulo recortado contra el viewport activo
; Entrada:  START_X, START_Y, END_X, END_Y (cualquier orden, 16 bits con signo)
; ------------------------------------------------------------------------------
VDP_FILL_RECT:
    ; 1. Normalizar X: asegurar START_X <= END_X
    LD      HL, (START_X)
    LD      DE, (END_X)
    CALL    CMP_SIGNED_HL_DE
    JR      C, @X_ORDERED
    JR      Z, @X_ORDERED
    LD      (START_X), DE
    LD      (END_X), HL
@X_ORDERED:
    ; Rechazar si totalmente fuera en X
    LD      HL, (END_X)
    LD      DE, (VDU_GVOX)
    CALL    CMP_SIGNED_HL_DE
    RET     C                   ; END_X < VDU_GVOX
    LD      HL, (VDU_GVEX)
    LD      DE, (START_X)
    CALL    CMP_SIGNED_HL_DE
    RET     C                   ; VDU_GVEX < START_X

    ; 2. Normalizar Y: asegurar START_Y <= END_Y
    LD      HL, (START_Y)
    LD      DE, (END_Y)
    CALL    CMP_SIGNED_HL_DE
    JR      C, @Y_ORDERED
    JR      Z, @Y_ORDERED
    LD      (START_Y), DE
    LD      (END_Y), HL
@Y_ORDERED:
    ; Rechazar si totalmente fuera en Y
    LD      HL, (END_Y)
    LD      DE, (VDU_GVOY)
    CALL    CMP_SIGNED_HL_DE
    RET     C                   ; END_Y < VDU_GVOY
    LD      HL, (VDU_GVEY)
    LD      DE, (START_Y)
    CALL    CMP_SIGNED_HL_DE
    RET     C                   ; VDU_GVEY < START_Y

    ; 3. Recortar X a [VDU_GVOX, VDU_GVEX] y Y a [VDU_GVOY, VDU_GVEY]
    CALL    CLIP_HORIZONTAL
    LD      HL, (START_Y)
    CALL    CLIP_VAL_Y_HL
    LD      (START_Y), HL
    LD      HL, (END_Y)
    CALL    CLIP_VAL_Y_HL
    LD      (END_Y), HL

    LD      A, VDP_CMD_LMMV
    LD      (VDP_CMD), A
    JP      VDP_EXEC_GENERIC_CMD

; ------------------------------------------------------------------------------
; VDP_OUTLINE_RECT: Dibuja el contorno recortado de un rectángulo dados 2 vértices
; Entrada:  P0_X, P0_Y = Primer vértice; P1_X, P1_Y = Vértice opuesto
; ------------------------------------------------------------------------------
VDP_OUTLINE_RECT:
    ; Lado 1: (X0, Y0) -> (X0, Y1)
    LD      HL, (P0_X)
    LD      (START_X), HL
    LD      (END_X), HL
    LD      HL, (P0_Y)
    LD      (START_Y), HL
    LD      HL, (P1_Y)
    LD      (END_Y), HL
    CALL    VDP_DRAW_LINE

    ; Lado 2: (X0, Y1) -> (X1, Y1)
    LD      HL, (P0_X)
    LD      (START_X), HL
    LD      HL, (P1_X)
    LD      (END_X), HL
    LD      HL, (P1_Y)
    LD      (START_Y), HL
    LD      (END_Y), HL
    CALL    VDP_DRAW_LINE

    ; Lado 3: (X1, Y1) -> (X1, Y0)
    LD      HL, (P1_X)
    LD      (START_X), HL
    LD      (END_X), HL
    LD      HL, (P1_Y)
    LD      (START_Y), HL
    LD      HL, (P0_Y)
    LD      (END_Y), HL
    CALL    VDP_DRAW_LINE

    ; Lado 4: (X1, Y0) -> (X0, Y0)
    LD      HL, (P1_X)
    LD      (START_X), HL
    LD      HL, (P0_X)
    LD      (END_X), HL
    LD      HL, (P0_Y)
    LD      (START_Y), HL
    LD      (END_Y), HL
    JP      VDP_DRAW_LINE

; ------------------------------------------------------------------------------
; VDP_OUTLINE_TRIANGLE: Dibuja un triángulo hueco con clipping (P0, P1, P2)
; Entrada:  P0_X/Y, P1_X/Y, P2_X/Y
; ------------------------------------------------------------------------------
VDP_OUTLINE_TRIANGLE:
    ; Lado 1: P0 -> P2
    LD      HL, (P0_X)
    LD      (START_X), HL
    LD      HL, (P0_Y)
    LD      (START_Y), HL
    LD      HL, (P2_X)
    LD      (END_X), HL
    LD      HL, (P2_Y)
    LD      (END_Y), HL
    CALL    VDP_DRAW_LINE

    ; Lado 2: P2 -> P1
    LD      HL, (P2_X)
    LD      (START_X), HL
    LD      HL, (P2_Y)
    LD      (START_Y), HL
    LD      HL, (P1_X)
    LD      (END_X), HL
    LD      HL, (P1_Y)
    LD      (END_Y), HL
    CALL    VDP_DRAW_LINE

    ; Lado 3: P1 -> P0
    LD      HL, (P1_X)
    LD      (START_X), HL
    LD      HL, (P1_Y)
    LD      (START_Y), HL
    LD      HL, (P0_X)
    LD      (END_X), HL
    LD      HL, (P0_Y)
    LD      (END_Y), HL
    JP      VDP_DRAW_LINE

; ------------------------------------------------------------------------------
; VDP_FILL_HLINE: Relleno horizontal hardware (Grupos 9, 11, 13 y 15)
; Entrada:  START_X, START_Y = Punto semilla (pantalla, 16 bits con signo)
;           A = Flags de modo:
;               Bit 0: 0 = parar si == ref (EQ=0), 1 = parar si != ref (EQ=1)
;               Bit 1: 0 = izquierda y derecha,    1 = solo derecha
;           B = Color de referencia (GCOL_BG_COLOR o GCOL_FG_COLOR)
;           COLOR, LOG_OP = Color y acción de relleno
; ------------------------------------------------------------------------------
VDP_FILL_HLINE:
    LD      (FF_MODE), A        ; Guardar flags (bit 0 = EQ, bit 1 = right-only)
    LD      A, B
    LD      (FF_REF_COLOR), A

    ; 1. Comprobar que la semilla está dentro del viewport activo
    LD      DE, (START_X)
    LD      HL, (START_Y)
    CALL    VDP_CHK_IN_VP
    RET     C

    ; Preparar coordenadas para FF_SRCH_EXEC
    LD      HL, (START_X)
    LD      (FF_X), HL
    LD      HL, (START_Y)
    LD      (FF_Y), HL

    ; 2. Determinar límite izquierdo (FF_XL)
    LD      A, (FF_MODE)
    BIT     1, A
    JR      Z, @HL_SRCH_LEFT

    ; Solo derecha (Grupos 11 y 15): XL = START_X
    LD      HL, (START_X)
    JR      @HL_STORE_XL

@HL_SRCH_LEFT:
    ; Bidireccional (Grupos 9 y 13): buscar borde hacia la izquierda (DIX = 4)
    LD      B, 04H              ; DIX = 1 (izquierda)
    BIT     0, A
    JR      Z, @HL_L_EQ0
    SET     1, B                ; EQ = 1 (parar si != ref)
@HL_L_EQ0:
    LD      HL, (FF_X)
    LD      DE, (FF_Y)
    CALL    FF_SRCH_EXEC        ; Carry = 1 si borde encontrado en HL
    JR      NC, @HL_LEFT_EDGE
    INC     HL                  ; Primer píxel rellenable = borde + 1
    LD      DE, (VDU_GVOX)
    CALL    CMP_SIGNED_HL_DE    ; ¿HL < VDU_GVOX?
    JR      NC, @HL_STORE_XL
@HL_LEFT_EDGE:
    LD      HL, (VDU_GVOX)
@HL_STORE_XL:
    LD      (FF_XL), HL

    ; 3. Determinar límite derecho (FF_XR) buscando hacia la derecha (DIX = 0)
    LD      A, (FF_MODE)
    LD      B, 00H              ; DIX = 0 (derecha)
    BIT     0, A
    JR      Z, @HL_R_EQ0
    SET     1, B                ; EQ = 1 (parar si != ref)
@HL_R_EQ0:
    LD      HL, (FF_X)
    LD      DE, (FF_Y)
    CALL    FF_SRCH_EXEC        ; Carry = 1 si borde encontrado en HL
    JR      NC, @HL_RIGHT_EDGE
    DEC     HL                  ; Último píxel rellenable = borde - 1
    EX      DE, HL              ; DE = candidato
    LD      HL, (VDU_GVEX)
    CALL    CMP_SIGNED_HL_DE    ; ¿VDU_GVEX < candidato?
    JR      C, @HL_STORE_XR     ; Sí -> quedarse con VDU_GVEX (HL)
    EX      DE, HL              ; No -> usar candidato
    JR      @HL_STORE_XR
@HL_RIGHT_EDGE:
    LD      HL, (VDU_GVEX)
@HL_STORE_XR:
    ; 4. Comprobar que FF_XL <= FF_XR (si semilla ya era borde, XR < XL -> salir)
    LD      DE, (FF_XL)
    CALL    CMP_SIGNED_HL_DE    ; ¿XR < XL?
    RET     C

    ; 5. Pintar tramo horizontal [DE..HL] en fila FF_Y con DRAW_HSPAN (LMMV)
    LD      BC, (FF_Y)
    JP      DRAW_HSPAN


; ------------------------------------------------------------------------------
; RESET_DEFAULT_PALETTE: Restaura la tabla PALETTE en RAM y los 16 registros
; físicos de paleta del VDP a sus valores por defecto (usado por VDU 20).
; Destruye: AF, BC, DE, HL, IX
; ------------------------------------------------------------------------------
RESET_DEFAULT_PALETTE:
    LD      HL, DEFAULT_PALETTE
    LD      DE, PALETTE
    LD      BC, 32
    LDIR

    XOR     A                   ; Empezar por el color físico 0
@PAL_LOOP:
    PUSH    AF
    LD      E, A                ; Indice en PALETTE = color físico
    CALL    SET_PALETTE_ENTRY
    POP     AF
    INC     A
    CP      16
    JR      NZ, @PAL_LOOP
    RET

; ------------------------------------------------------------------------------
; VDP_COPY_BLOCK: Copia un rectángulo de VRAM a VRAM mediante LMMM recortado
; Entrada:  P0_X/Y, P1_X/Y = Esquinas opuestas del rectángulo origen
;           P2_X/Y         = Esquina inferior-izquierda del destino (BBC Micro)
; Salida:   Ejecuta LMMM respetando solapamientos (DIX/DIY) y viewport activo
; ------------------------------------------------------------------------------
VDP_COPY_BLOCK:
    ; 1. Ordenar origen X: P0_X <= P1_X
    LD      HL, (P0_X)
    LD      DE, (P1_X)
    CALL    CMP_SIGNED_HL_DE
    JR      C, @SX_OK
    JR      Z, @SX_OK
    LD      (P0_X), DE
    LD      (P1_X), HL
@SX_OK:
    ; 2. Ordenar origen Y: P0_Y <= P1_Y
    LD      HL, (P0_Y)
    LD      DE, (P1_Y)
    CALL    CMP_SIGNED_HL_DE
    JR      C, @SY_OK
    JR      Z, @SY_OK
    LD      (P0_Y), DE
    LD      (P1_Y), HL
@SY_OK:
    ; 3. Calcular tamaño inicial NX = P1_X - P0_X + 1, NY = P1_Y - P0_Y + 1
    LD      HL, (P0_X)
    LD      (BLK_SX), HL
    LD      DE, (P1_X)
    EX      DE, HL
    OR      A
    SBC     HL, DE
    INC     HL
    LD      (BLK_NX), HL

    LD      HL, (P0_Y)
    LD      (BLK_SY), HL
    LD      DE, (P1_Y)
    EX      DE, HL
    OR      A
    SBC     HL, DE
    INC     HL
    LD      (BLK_NY), HL

    ; 4. Calcular esquina superior-izquierda destino: DX = P2_X, DY = P2_Y - NY + 1
    LD      HL, (P2_X)
    LD      (BLK_DX), HL
    LD      HL, (P2_Y)
    LD      DE, (BLK_NY)
    OR      A
    SBC     HL, DE
    INC     HL
    LD      (BLK_DY), HL

    ; 5. Recorte izquierdo destino (si BLK_DX < VDU_GVOX)
    LD      HL, (BLK_DX)
    LD      DE, (VDU_GVOX)
    CALL    CMP_SIGNED_HL_DE
    JR      NC, @CLIP_DX_RIGHT
    ; delta = VDU_GVOX - BLK_DX
    EX      DE, HL
    OR      A
    SBC     HL, DE              ; HL = delta (> 0)
    PUSH    HL
    LD      DE, (BLK_SX)
    ADD     HL, DE
    LD      (BLK_SX), HL
    LD      HL, (VDU_GVOX)
    LD      (BLK_DX), HL
    POP     DE                  ; DE = delta
    LD      HL, (BLK_NX)
    OR      A
    SBC     HL, DE
    RET     C                   ; NX <= 0
    RET     Z
    LD      (BLK_NX), HL

@CLIP_DX_RIGHT:
    ; Si BLK_DX > VDU_GVEX -> fuera
    LD      HL, (VDU_GVEX)
    LD      DE, (BLK_DX)
    CALL    CMP_SIGNED_HL_DE
    RET     C
    ; max_nx = VDU_GVEX - BLK_DX + 1
    OR      A
    SBC     HL, DE
    INC     HL                  ; HL = max_nx
    LD      DE, (BLK_NX)
    CALL    CMP_SIGNED_HL_DE    ; ¿max_nx < BLK_NX?
    JR      NC, @CLIP_DY_TOP
    LD      (BLK_NX), HL

@CLIP_DY_TOP:
    ; Recorte superior destino (si BLK_DY < VDU_GVOY)
    LD      HL, (BLK_DY)
    LD      DE, (VDU_GVOY)
    CALL    CMP_SIGNED_HL_DE
    JR      NC, @CLIP_DY_BOT
    EX      DE, HL
    OR      A
    SBC     HL, DE              ; HL = delta (> 0)
    PUSH    HL
    LD      DE, (BLK_SY)
    ADD     HL, DE
    LD      (BLK_SY), HL
    LD      HL, (VDU_GVOY)
    LD      (BLK_DY), HL
    POP     DE                  ; DE = delta
    LD      HL, (BLK_NY)
    OR      A
    SBC     HL, DE
    RET     C                   ; NY <= 0
    RET     Z
    LD      (BLK_NY), HL

@CLIP_DY_BOT:
    ; Si BLK_DY > VDU_GVEY -> fuera
    LD      HL, (VDU_GVEY)
    LD      DE, (BLK_DY)
    CALL    CMP_SIGNED_HL_DE
    RET     C
    ; max_ny = VDU_GVEY - BLK_DY + 1
    OR      A
    SBC     HL, DE
    INC     HL                  ; HL = max_ny
    LD      DE, (BLK_NY)
    CALL    CMP_SIGNED_HL_DE    ; ¿max_ny < BLK_NY?
    JR      NC, @SETUP_DIR
    LD      (BLK_NY), HL

@SETUP_DIR:
    ; Validar que SX >= 0 y SY >= 0 (no leer VRAM negativa)
    LD      HL, (BLK_SX)
    BIT     7, H
    RET     NZ
    LD      HL, (BLK_SY)
    BIT     7, H
    RET     NZ

    ; Elegir DIX/DIY para soportar bloques solapados sin corrupción
    XOR     A
    LD      (BLK_ARG), A

    ; Si BLK_DX > BLK_SX -> copiar de derecha a izquierda (DIX = 1, bit 2)
    LD      HL, (BLK_SX)
    LD      DE, (BLK_DX)
    CALL    CMP_SIGNED_HL_DE    ; Carry = 1 si SX < DX
    JR      NC, @CHK_DIY
    LD      A, (BLK_ARG)
    SET     2, A
    LD      (BLK_ARG), A
    LD      DE, (BLK_NX)
    DEC     DE
    LD      HL, (BLK_SX)
    ADD     HL, DE
    LD      (BLK_SX), HL
    LD      HL, (BLK_DX)
    ADD     HL, DE
    LD      (BLK_DX), HL

@CHK_DIY:
    ; Si BLK_DY > BLK_SY -> copiar de abajo a arriba (DIY = 1, bit 3)
    LD      HL, (BLK_SY)
    LD      DE, (BLK_DY)
    CALL    CMP_SIGNED_HL_DE    ; Carry = 1 si SY < DY
    JR      NC, @EXEC_LMMM
    LD      A, (BLK_ARG)
    SET     3, A
    LD      (BLK_ARG), A
    LD      DE, (BLK_NY)
    DEC     DE
    LD      HL, (BLK_SY)
    ADD     HL, DE
    LD      (BLK_SY), HL
    LD      HL, (BLK_DY)
    ADD     HL, DE
    LD      (BLK_DY), HL

@EXEC_LMMM:
    LD      A, VDP_CMD_LMMM
    JP      VDP_RAW_VRAM_BLIT

; ==============================================================================
; UTILIDADES DE 32 BITS Y MOTOR DE ELIPSES / CIRCULOS (ZINGL BRESENHAM)
; ==============================================================================

; ------------------------------------------------------------------------------
; ADD32: Suma de 32 bits en memoria: (HL) = (HL) + (DE)
; Destruye: AF, B, DE, HL
; ------------------------------------------------------------------------------
ADD32:
    OR      A                   ; Limpiar Carry
    LD      B, 4
@LOOP:
    LD      A, (DE)
    ADC     A, (HL)
    LD      (HL), A
    INC     HL
    INC     DE
    DJNZ    @LOOP
    RET

; ------------------------------------------------------------------------------
; NEG32: Complemento a 2 de 32 bits en memoria: (HL) = -(HL)
; Destruye: AF, B, HL
; ------------------------------------------------------------------------------
NEG32:
    LD      B, 4
    SCF                         ; Sumar 1 al byte menos significativo (~x + 1)
@LOOP:
    LD      A, (HL)
    CPL
    ADC     A, 0
    LD      (HL), A
    INC     HL
    DJNZ    @LOOP
    RET

; ------------------------------------------------------------------------------
; SHL32_COPY: Copia 32 bits de (DE) a (HL) desplazados 1 bit a la izquierda (*2)
; Destruye: AF, B, DE, HL
; ------------------------------------------------------------------------------
SHL32_COPY:
    OR      A                   ; Limpiar Carry
    LD      B, 4
@LOOP:
    LD      A, (DE)
    RLA
    LD      (HL), A
    INC     HL
    INC     DE
    DJNZ    @LOOP
    RET

; ------------------------------------------------------------------------------
; CMP32_SIGNED: Compara 32 bits con signo (HL) vs (DE)
; Salida:   Carry = 1 si (HL) < (DE), Carry = 0 si (HL) >= (DE), Zero = 1 si ==
; Destruye: AF, B, C, DE, HL
; ------------------------------------------------------------------------------
CMP32_SIGNED:
    ; Comparar primero el byte de signo (offset +3) desplazando el bit de signo
    INC     HL
    INC     HL
    INC     HL
    INC     DE
    INC     DE
    INC     DE
    LD      A, (HL)
    XOR     80H
    LD      C, A
    LD      A, (DE)
    XOR     80H
    LD      B, A
    LD      A, C
    CP      B
    RET     NZ
    ; Bytes altos iguales: comparar los 3 bytes restantes sin signo
    LD      B, 3
@LOOP:
    DEC     HL
    DEC     DE
    LD      A, (DE)
    LD      C, A
    LD      A, (HL)
    CP      C
    RET     NZ
    DJNZ    @LOOP
    RET                         ; Iguales: Zero = 1, Carry = 0

; ------------------------------------------------------------------------------
; MUL_U32_U16: Multiplica 32 bits sin signo en (ELP_TMP32) por BC -> (HL)
; Nota: Usa algoritmo de suma y desplazamiento de 16 pasos (resultado 32 bits).
; Entrada:  DE = puntero a operando de 32 bits, BC = multiplicador 16 bits,
;           HL = puntero a destino de 32 bits
; ------------------------------------------------------------------------------
MUL_U32_U16:
    PUSH    HL
    ; Copiar operando de 32 bits a ELP_TMP32
    PUSH    BC
    EX      DE, HL
    LD      DE, ELP_TMP32
    LD      BC, 4
    LDIR
    POP     BC
    ; Poner destino a 0
    POP     HL
    PUSH    HL
    XOR     A
    LD      (HL), A
    INC     HL
    LD      (HL), A
    INC     HL
    LD      (HL), A
    INC     HL
    LD      (HL), A
    POP     HL

    LD      A, 16
@LOOP:
    PUSH    AF
    SRL     B
    RR      C                   ; Bit 0 de BC -> Carry
    JR      NC, @NO_ADD
    PUSH    HL
    PUSH    BC
    LD      DE, ELP_TMP32
    CALL    ADD32               ; (HL) += ELP_TMP32
    POP     BC
    POP     HL
@NO_ADD:
    PUSH    HL
    PUSH    BC
    LD      DE, ELP_TMP32
    LD      HL, ELP_TMP32
    CALL    SHL32_COPY          ; ELP_TMP32 <<= 1
    POP     BC
    POP     HL
    POP     AF
    DEC     A
    JR      NZ, @LOOP
    RET

; ------------------------------------------------------------------------------
; ISQRT_U32: Raíz cuadrada entera de un número de 32 bits sin signo
; Entrada:  HL:DE = valor de 32 bits (HL = parte alta, DE = parte baja)
; Salida:   BC = floor(sqrt(HL:DE))
; Destruye: AF, BC, DE, HL
; ------------------------------------------------------------------------------
ISQRT_U32:
    LD      (ELP_TMP32), DE
    LD      (ELP_TMP32 + 2), HL
    XOR     A
    LD      (SQRT_REM), A
    LD      (SQRT_REM + 1), A
    LD      (SQRT_REM + 2), A
    LD      (SQRT_REM + 3), A
    LD      HL, 0
    LD      (SQRT_RES), HL

    LD      B, 16               ; 16 pares de bits = 32 bits
@LOOP:
    PUSH    BC
    ; Desplazar 2 bits superiores de ELP_TMP32 hacia SQRT_REM
    LD      B, 2
@SH_LOOP:
    LD      HL, ELP_TMP32
    SLA     (HL)
    INC     HL
    RL      (HL)
    INC     HL
    RL      (HL)
    INC     HL
    RL      (HL)
    LD      HL, SQRT_REM
    RL      (HL)
    INC     HL
    RL      (HL)
    INC     HL
    RL      (HL)
    INC     HL
    RL      (HL)
    DJNZ    @SH_LOOP

    ; Calcular trial = (SQRT_RES << 2) + 1 en DE:HL (DE = alto, HL = bajo)
    LD      HL, (SQRT_RES)
    LD      DE, 0
    ADD     HL, HL
    RL      E
    ADD     HL, HL
    RL      E
    INC     HL                  ; trial = (res << 2) + 1 (máx 18 bits -> E:HL)

    ; Comparar SQRT_REM (bytes 0..2) con trial (E:HL)
    LD      A, (SQRT_REM + 3)
    OR      A
    JR      NZ, @DO_SUB         ; Si byte 3 != 0, REM >= trial siempre
    LD      A, (SQRT_REM + 2)
    CP      E
    JR      C, @NO_SUB
    JR      NZ, @DO_SUB
    LD      A, (SQRT_REM + 1)
    CP      H
    JR      C, @NO_SUB
    JR      NZ, @DO_SUB
    LD      A, (SQRT_REM + 0)
    CP      L
    JR      C, @NO_SUB

@DO_SUB:
    ; SQRT_REM -= trial
    LD      A, (SQRT_REM + 0)
    SUB     L
    LD      (SQRT_REM + 0), A
    LD      A, (SQRT_REM + 1)
    SBC     A, H
    LD      (SQRT_REM + 1), A
    LD      A, (SQRT_REM + 2)
    SBC     A, E
    LD      (SQRT_REM + 2), A
    LD      A, (SQRT_REM + 3)
    SBC     A, 0
    LD      (SQRT_REM + 3), A

    ; SQRT_RES = (SQRT_RES << 1) | 1
    LD      HL, (SQRT_RES)
    ADD     HL, HL
    INC     HL
    LD      (SQRT_RES), HL
    JR      @NEXT

@NO_SUB:
    ; SQRT_RES = SQRT_RES << 1
    LD      HL, (SQRT_RES)
    ADD     HL, HL
    LD      (SQRT_RES), HL

@NEXT:
    POP     BC
    DJNZ    @LOOP

    LD      BC, (SQRT_RES)
    RET

; ------------------------------------------------------------------------------
; DRAW_HSPAN: Dibuja un tramo horizontal inclusivo [DE..HL] en fila BC recortado
; Entrada:  DE = X0 (izquierda), HL = X1 (derecha), BC = Y (todos 16 bits signo)
; ------------------------------------------------------------------------------
DRAW_HSPAN:
    ; Comprobar clipping vertical: VDU_GVOY <= BC <= VDU_GVEY
    PUSH    HL
    PUSH    DE
    LD      H, B
    LD      L, C                ; HL = Y
    LD      DE, (VDU_GVOY)
    CALL    CMP_SIGNED_HL_DE
    JR      C, @SKIP_POP        ; Y < VDU_GVOY
    EX      DE, HL              ; DE = Y
    LD      HL, (VDU_GVEY)
    CALL    CMP_SIGNED_HL_DE
    JR      C, @SKIP_POP        ; VDU_GVEY < Y
    POP     DE                  ; DE = X0
    POP     HL                  ; HL = X1

    ; Comprobar visibilidad horizontal: X1 >= VDU_GVOX y X0 <= VDU_GVEX
    PUSH    DE
    LD      DE, (VDU_GVOX)
    CALL    CMP_SIGNED_HL_DE    ; ¿X1 < VDU_GVOX?
    POP     DE
    RET     C
    PUSH    HL
    LD      HL, (VDU_GVEX)
    CALL    CMP_SIGNED_HL_DE    ; ¿VDU_GVEX < X0?
    POP     HL
    RET     C

    ; Recortar X1 (HL) y X0 (DE) al viewport horizontal
    PUSH    DE                  ; Preservar X0 (CLIP_VAL_HL destruye DE)
    CALL    CLIP_VAL_HL         ; HL = X1 recortado
    POP     DE                  ; Recuperar X0
    PUSH    HL                  ; Preservar X1 recortado
    EX      DE, HL              ; HL = X0
    CALL    CLIP_VAL_HL         ; HL = X0 recortado
    POP     DE                  ; DE = X1 recortado

    ; Enviar LMMV directo (DX = HL, DY = BC, NX = DE - HL + 1, NY = 1, ARG = 0)
    PUSH    HL
    PUSH    DE
    CALL    WAIT_VDP_READY
    LD      A, 36
    CALL    VDP_SET_R17         ; DI + R#17 := 36
    POP     DE                  ; DE = X1
    POP     HL                  ; HL = X0

    PUSH    BC                  ; Preservar Y
    LD      A, C                ; A = Y bajo
    LD      C, VDP_INDR_PORT
    OUT     (C), L              ; R#36: DX bajo
    OUT     (C), H              ; R#37: DX alto
    OUT     (C), A              ; R#38: DY bajo
    CALL    VDP_GET_ACT_PAGE
    ADD     A, B
    OUT     (C), A              ; R#39: DY alto + ACPAGE

    ; NX = X1 - X0 + 1
    EX      DE, HL              ; HL = X1, DE = X0
    OR      A
    SBC     HL, DE
    INC     HL
    OUT     (C), L              ; R#40: NX bajo
    OUT     (C), H              ; R#41: NX alto
    LD      A, 1
    OUT     (C), A              ; R#42: NY bajo = 1
    XOR     A
    OUT     (C), A              ; R#43: NY alto = 0
    LD      A, (COLOR)
    OUT     (C), A              ; R#44: Color
    XOR     A
    OUT     (C), A              ; R#45: ARG = 0
    LD      A, (LOG_OP)
    OR      VDP_CMD_LMMV
    OUT     (C), A              ; R#46: LMMV + LOG_OP
    EI
    POP     BC
    RET

@SKIP_POP:
    POP     DE
    POP     HL
    RET

; ------------------------------------------------------------------------------
; VDP_OUTLINE_ELLIPSE / VDP_FILL_ELLIPSE:
; Entrada:  ELP_CX, ELP_CY = Centro en pantalla (16 bits con signo)
;           ELP_RX, ELP_RY = Semiejes horizontales y verticales (>= 0)
; ------------------------------------------------------------------------------
VDP_OUTLINE_ELLIPSE:
    XOR     A
    LD      (ELP_FILL_MODE), A
    JR      VDP_ELLIPSE_CORE

VDP_FILL_ELLIPSE:
    LD      A, 1
    LD      (ELP_FILL_MODE), A

VDP_ELLIPSE_CORE:
    ; Casos degenerados (RX == 0 o RY == 0)
    LD      HL, (ELP_RX)
    LD      A, H
    OR      L
    JR      NZ, @CHK_RY_ZERO

    ; RX == 0 -> Punto o línea vertical (CX, CY - RY) .. (CX, CY + RY)
    LD      HL, (ELP_RY)
    LD      A, H
    OR      L
    JR      NZ, @VERT_LINE
    LD      HL, (ELP_CX)
    LD      (END_X), HL
    LD      HL, (ELP_CY)
    LD      (END_Y), HL
    JP      VDP_PLOT_POINT

@VERT_LINE:
    LD      HL, (ELP_CX)
    LD      (START_X), HL
    LD      (END_X), HL
    LD      HL, (ELP_CY)
    LD      DE, (ELP_RY)
    OR      A
    SBC     HL, DE
    LD      (START_Y), HL
    LD      HL, (ELP_CY)
    ADD     HL, DE
    LD      (END_Y), HL
    JP      VDP_DRAW_LINE

@CHK_RY_ZERO:
    LD      HL, (ELP_RY)
    LD      A, H
    OR      L
    JR      NZ, @INIT_ZINGL

    ; RY == 0 -> Línea horizontal (CX - RX, CY) .. (CX + RX, CY)
    LD      HL, (ELP_CX)
    LD      DE, (ELP_RX)
    OR      A
    SBC     HL, DE
    EX      DE, HL              ; DE = CX - RX
    LD      HL, (ELP_CX)
    LD      BC, (ELP_RX)
    ADD     HL, BC              ; HL = CX + RX
    LD      BC, (ELP_CY)
    JP      DRAW_HSPAN

@INIT_ZINGL:
    ; a2 = RX * RX
    LD      DE, (ELP_RX)
    LD      B, D
    LD      C, E
    CALL    MUL_U16_U16
    LD      (ELP_A2), DE
    LD      (ELP_A2 + 2), HL
    LD      (ELP_DY), DE        ; dy = a2
    LD      (ELP_DY + 2), HL

    ; 2a2 = a2 << 1
    LD      DE, ELP_A2
    LD      HL, ELP_2A2
    CALL    SHL32_COPY

    ; b2 = RY * RY
    LD      DE, (ELP_RY)
    LD      B, D
    LD      C, E
    CALL    MUL_U16_U16
    LD      (ELP_B2), DE
    LD      (ELP_B2 + 2), HL

    ; 2b2 = b2 << 1
    LD      DE, ELP_B2
    LD      HL, ELP_2B2
    CALL    SHL32_COPY

    ; dx = -((2 * RX - 1) * b2)
    LD      HL, (ELP_RX)
    ADD     HL, HL
    DEC     HL
    LD      B, H
    LD      C, L                ; BC = 2 * RX - 1
    LD      DE, ELP_B2
    LD      HL, ELP_DX
    CALL    MUL_U32_U16
    LD      HL, ELP_DX
    CALL    NEG32

    ; err = dx + dy
    LD      HL, ELP_DX
    LD      DE, ELP_ERR
    LD      BC, 4
    LDIR
    LD      HL, ELP_ERR
    LD      DE, ELP_DY
    CALL    ADD32

    ; Inicializar x = RX, y = 0
    LD      HL, (ELP_RX)
    LD      (ELP_X), HL
    LD      HL, 0
    LD      (ELP_Y), HL

@MAIN_LOOP:
    ; Mientras x >= 0
    LD      HL, (ELP_X)
    BIT     7, H
    JP      NZ, @FINISH_Y

    ; En modo contorno, dibujar los 4 puntos simétricos
    LD      A, (ELP_FILL_MODE)
    OR      A
    CALL    Z, ELP_PLOT_4_POINTS

    ; e2 = err << 1
    LD      DE, ELP_ERR
    LD      HL, ELP_E2
    CALL    SHL32_COPY

    ; Evaluar step_x (e2 >= dx) y step_y (e2 <= dy) antes de modificar dx/dy
    XOR     A
    LD      (ELP_STEP_FLAGS), A

    LD      HL, ELP_E2
    LD      DE, ELP_DX
    CALL    CMP32_SIGNED        ; Carry = 0 si e2 >= dx
    JR      C, @CHK_STEP_Y
    LD      A, (ELP_STEP_FLAGS)
    SET     0, A                ; Bit 0 = step_x
    LD      (ELP_STEP_FLAGS), A

@CHK_STEP_Y:
    LD      HL, ELP_DY
    LD      DE, ELP_E2
    CALL    CMP32_SIGNED        ; Carry = 0 si dy >= e2 (e2 <= dy)
    JR      C, @APPLY_STEPS
    LD      A, (ELP_STEP_FLAGS)
    SET     1, A                ; Bit 1 = step_y
    LD      (ELP_STEP_FLAGS), A

@APPLY_STEPS:
    ; En modo relleno, dibujar las franjas horizontales justo antes de avanzar Y
    LD      A, (ELP_FILL_MODE)
    OR      A
    JR      Z, @DO_STEP_X
    LD      A, (ELP_STEP_FLAGS)
    BIT     1, A
    CALL    NZ, ELP_DRAW_2_SPANS

@DO_STEP_X:
    LD      A, (ELP_STEP_FLAGS)
    BIT     0, A
    JR      Z, @DO_STEP_Y
    LD      HL, (ELP_X)
    DEC     HL
    LD      (ELP_X), HL
    LD      HL, ELP_DX
    LD      DE, ELP_2B2
    CALL    ADD32
    LD      HL, ELP_ERR
    LD      DE, ELP_DX
    CALL    ADD32

@DO_STEP_Y:
    LD      A, (ELP_STEP_FLAGS)
    BIT     1, A
    JP      Z, @MAIN_LOOP
    LD      HL, (ELP_Y)
    INC     HL
    LD      (ELP_Y), HL
    LD      HL, ELP_DY
    LD      DE, ELP_2A2
    CALL    ADD32
    LD      HL, ELP_ERR
    LD      DE, ELP_DY
    CALL    ADD32
    JP      @MAIN_LOOP

@FINISH_Y:
    ; Si x < 0 antes de llegar a y == RY (elipses muy estrechas), completar polo
    LD      HL, 0
    LD      (ELP_X), HL
@FIN_LOOP:
    LD      HL, (ELP_RY)
    LD      DE, (ELP_Y)
    CALL    CMP_SIGNED_HL_DE    ; ¿RY < Y?
    RET     C
    LD      A, (ELP_FILL_MODE)
    OR      A
    JR      NZ, @FIN_FILL
    CALL    ELP_PLOT_4_POINTS
    JR      @FIN_NEXT
@FIN_FILL:
    CALL    ELP_DRAW_2_SPANS
@FIN_NEXT:
    LD      HL, (ELP_Y)
    INC     HL
    LD      (ELP_Y), HL
    JR      @FIN_LOOP

; ------------------------------------------------------------------------------
; ELP_PLOT_4_POINTS: Dibuja hasta 4 puntos simétricos sin duplicar en ejes
; ------------------------------------------------------------------------------
ELP_PLOT_4_POINTS:
    ; 1. (CX + X, CY + Y)
    LD      HL, (ELP_CX)
    LD      DE, (ELP_X)
    ADD     HL, DE
    LD      (END_X), HL
    LD      HL, (ELP_CY)
    LD      DE, (ELP_Y)
    ADD     HL, DE
    LD      (END_Y), HL
    CALL    VDP_PLOT_POINT

    ; 2. Si X != 0: (CX - X, CY + Y)
    LD      HL, (ELP_X)
    LD      A, H
    OR      L
    JR      Z, @CHK_NEG_Y
    EX      DE, HL
    LD      HL, (ELP_CX)
    OR      A
    SBC     HL, DE
    LD      (END_X), HL
    CALL    VDP_PLOT_POINT

@CHK_NEG_Y:
    ; 3. Si Y != 0: (CX + X, CY - Y) y (si X != 0) (CX - X, CY - Y)
    LD      HL, (ELP_Y)
    LD      A, H
    OR      L
    RET     Z
    EX      DE, HL
    LD      HL, (ELP_CY)
    OR      A
    SBC     HL, DE
    LD      (END_Y), HL

    LD      HL, (ELP_CX)
    LD      DE, (ELP_X)
    ADD     HL, DE
    LD      (END_X), HL
    CALL    VDP_PLOT_POINT

    LD      HL, (ELP_X)
    LD      A, H
    OR      L
    RET     Z
    EX      DE, HL
    LD      HL, (ELP_CX)
    OR      A
    SBC     HL, DE
    LD      (END_X), HL
    JP      VDP_PLOT_POINT

; ------------------------------------------------------------------------------
; ELP_DRAW_2_SPANS: Dibuja 1 o 2 franjas horizontales simétricas en CY +/- Y
; ------------------------------------------------------------------------------
ELP_DRAW_2_SPANS:
    ; Franja inferior: Y = CY + ELP_Y
    LD      HL, (ELP_CY)
    LD      DE, (ELP_Y)
    ADD     HL, DE
    LD      B, H
    LD      C, L
    CALL    @CALL_SPAN

    ; Si ELP_Y == 0, no duplicar la línea central (importante en modo XOR)
    LD      HL, (ELP_Y)
    LD      A, H
    OR      L
    RET     Z

    ; Franja superior: Y = CY - ELP_Y
    EX      DE, HL
    LD      HL, (ELP_CY)
    OR      A
    SBC     HL, DE
    LD      B, H
    LD      C, L

@CALL_SPAN:
    LD      HL, (ELP_CX)
    LD      DE, (ELP_X)
    OR      A
    SBC     HL, DE
    PUSH    HL                  ; Guardar X0 = CX - X
    LD      HL, (ELP_CX)
    ADD     HL, DE              ; HL = X1 = CX + X
    POP     DE                  ; DE = X0
    JP      DRAW_HSPAN


; ==============================================================================
; MOTOR DE ARCOS, SEGMENTOS Y SECTORES CIRCULARES (PLOT 160..183)
; ==============================================================================

; ------------------------------------------------------------------------------
; MUL_S16_S16: Multiplicación con signo 16 x 16 -> 32 bits en memoria (HL)
; Entrada:  DE = factor A, BC = factor B, HL = puntero destino 4 bytes
; Destruye: AF, BC, DE, HL
; ------------------------------------------------------------------------------
MUL_S16_S16:
    PUSH    HL
    XOR     A
    LD      (MUL_SIGN), A
    BIT     7, D
    JR      Z, @A_POS
    CALL    CPL_DE
    LD      A, (MUL_SIGN)
    XOR     1
    LD      (MUL_SIGN), A
@A_POS:
    BIT     7, B
    JR      Z, @B_POS
    LD      H, B
    LD      L, C
    CALL    CPL_HL
    LD      B, H
    LD      C, L
    LD      A, (MUL_SIGN)
    XOR     1
    LD      (MUL_SIGN), A
@B_POS:
    CALL    MUL_U16_U16         ; HL:DE = |A| * |B|
    POP     BC                  ; BC = puntero destino
    LD      A, E
    LD      (BC), A
    INC     BC
    LD      A, D
    LD      (BC), A
    INC     BC
    LD      A, L
    LD      (BC), A
    INC     BC
    LD      A, H
    LD      (BC), A
    LD      A, (MUL_SIGN)
    OR      A
    RET     Z
    ; Negar los 32 bits en destino (BC - 3)
    DEC     BC
    DEC     BC
    DEC     BC
    LD      H, B
    LD      L, C
    JP      NEG32

; ------------------------------------------------------------------------------
; CROSS_SIGN_32: Calcula signo de (DE * BC - HL * IX) en 32 bits con signo
; Entrada:  ARC_C1 = A.x * B.y, ARC_C2 = A.y * B.x -> devuelve C1 - C2 en ARC_C1
;           Helper interno: SUB32_C1_C2 hace ARC_C1 = ARC_C1 - ARC_C2
; Salida:   A = byte alto de ARC_C1 (bit 7 = 1 si negativo), Zero = 1 si == 0
; ------------------------------------------------------------------------------
SUB32_C1_C2:
    LD      HL, ARC_C1
    LD      DE, ARC_C2
    OR      A
    LD      B, 4
@LOOP:
    LD      A, (DE)
    LD      C, A
    LD      A, (HL)
    SBC     A, C
    LD      (HL), A
    INC     HL
    INC     DE
    DJNZ    @LOOP
    ; Comprobar si es exactamente cero
    LD      A, (ARC_C1 + 0)
    LD      HL, ARC_C1 + 1
    OR      (HL)
    INC     HL
    OR      (HL)
    INC     HL
    OR      (HL)                ; Z = 1 si todo es 0
    LD      A, (ARC_C1 + 3)     ; Bit 7 = signo (preserva Z? No, LD no toca flags!)
    RET

; ------------------------------------------------------------------------------
; ARC_SETUP_COMMON: Inicializa centro, vectores S/E, radio R y flag ARC_REFLEX
; Entrada:  P0_X/Y = Centro, P1_X/Y = Inicio, P2_X/Y = Fin
; Salida:   Carry = 1 si radio == 0 (degenerado, ya dibujado o nada que hacer)
; ------------------------------------------------------------------------------
ARC_SETUP_COMMON:
    LD      HL, (P0_X)
    LD      (ELP_CX), HL
    LD      HL, (P0_Y)
    LD      (ELP_CY), HL

    ; S.x = norm(P1_X - P0_X), S.y = -(P1_Y - P0_Y)
    LD      HL, (P1_X)
    LD      DE, (P0_X)
    OR      A
    SBC     HL, DE
    LD      A, (VDU_GVXW + 1)
    BIT     1, A
    JR      Z, @SX_OK
    SRA     H
    RR      L
@SX_OK:
    LD      (ARC_SX), HL

    LD      HL, (P0_Y)
    LD      DE, (P1_Y)
    OR      A
    SBC     HL, DE              ; -(P1_Y - P0_Y) = P0_Y - P1_Y
    LD      (ARC_SY), HL

    ; E.x = norm(P2_X - P0_X), E.y = -(P2_Y - P0_Y)
    LD      HL, (P2_X)
    LD      DE, (P0_X)
    OR      A
    SBC     HL, DE
    LD      A, (VDU_GVXW + 1)
    BIT     1, A
    JR      Z, @EX_OK
    SRA     H
    RR      L
@EX_OK:
    LD      (ARC_EX), HL

    LD      HL, (P0_Y)
    LD      DE, (P2_Y)
    OR      A
    SBC     HL, DE
    LD      (ARC_EY), HL

    ; Calcular R^2 = S.x^2 + S.y^2
    LD      DE, (ARC_SX)
    BIT     7, D
    CALL    NZ, CPL_DE
    LD      B, D
    LD      C, E
    CALL    MUL_U16_U16
    PUSH    HL
    PUSH    DE

    LD      DE, (ARC_SY)
    BIT     7, D
    CALL    NZ, CPL_DE
    LD      B, D
    LD      C, E
    CALL    MUL_U16_U16

    POP     BC
    EX      DE, HL
    ADD     HL, BC
    EX      DE, HL
    POP     BC
    ADC     HL, BC
    LD      (ARC_R2), DE
    LD      (ARC_R2 + 2), HL

    CALL    ISQRT_U32           ; BC = R
    LD      (ARC_R), BC
    LD      (ELP_RY), BC

    ; Ajustar ARC_R2 = R^2 + R para redondeo Bresenham en los 4 polos
    LD      HL, (ARC_R2)
    ADD     HL, BC
    LD      (ARC_R2), HL
    LD      HL, (ARC_R2 + 2)
    LD      DE, 0
    ADC     HL, DE
    LD      (ARC_R2 + 2), HL
    LD      H, B
    LD      L, C
    LD      A, H
    OR      L
    JR      NZ, @R_NONZERO

    ; Radio 0: dibujar punto central y salir con Carry = 1
    LD      HL, (ELP_CX)
    LD      (END_X), HL
    LD      HL, (ELP_CY)
    LD      (END_Y), HL
    CALL    VDP_PLOT_POINT
    SCF
    RET

@R_NONZERO:
    LD      A, (VDU_GVXW + 1)
    BIT     1, A
    JR      Z, @STORE_ELP_RX
    ADD     HL, HL
@STORE_ELP_RX:
    LD      (ELP_RX), HL

    ; Calcular cross(S, E) = S.x * E.y - S.y * E.x
    LD      DE, (ARC_SX)
    LD      BC, (ARC_EY)
    LD      HL, ARC_C1
    CALL    MUL_S16_S16
    LD      DE, (ARC_SY)
    LD      BC, (ARC_EX)
    LD      HL, ARC_C2
    CALL    MUL_S16_S16
    CALL    SUB32_C1_C2         ; Z = 1 si colineal, bit 7 de A = signo
    JR      Z, @COLINEAR
    BIT     7, A
    JR      NZ, @IS_REFLEX
    XOR     A                   ; cross > 0 -> arco < 180
    LD      (ARC_REFLEX), A
    OR      A                   ; Carry = 0
    RET

@IS_REFLEX:
    LD      A, 1                ; cross < 0 -> arco > 180
    LD      (ARC_REFLEX), A
    OR      A
    RET

@COLINEAR:
    ; Si dot(S, E) = S.x*E.x + S.y*E.y >= 0 -> mismo rayo -> círculo completo (2)
    ; Si dot(S, E) < 0 -> rayos opuestos -> semicírculo 180 grados (0)
    LD      DE, (ARC_SX)
    LD      BC, (ARC_EX)
    LD      HL, ARC_C1
    CALL    MUL_S16_S16
    LD      DE, (ARC_SY)
    LD      BC, (ARC_EY)
    LD      HL, ARC_C2
    CALL    MUL_S16_S16
    LD      HL, ARC_C1
    LD      DE, ARC_C2
    CALL    ADD32
    LD      A, (ARC_C1 + 3)
    BIT     7, A
    JR      NZ, @SEMI_180
    LD      A, 2                ; Círculo completo 360
    LD      (ARC_REFLEX), A
    OR      A
    RET
@SEMI_180:
    XOR     A                   ; Semicírculo 180
    LD      (ARC_REFLEX), A
    OR      A
    RET

; ------------------------------------------------------------------------------
; ARC_TEST_POINT: Comprueba si el punto lógico (ARC_U, ARC_V) está en el arco
; Salida:   Carry = 0 si está dentro, Carry = 1 si está fuera
; ------------------------------------------------------------------------------
ARC_TEST_POINT:
    LD      A, (ARC_REFLEX)
    CP      2
    JR      NZ, @DO_CROSS
    OR      A                   ; Círculo completo: siempre dentro (Carry = 0)
    RET

@DO_CROSS:
    ; c1 = cross(S, P) = S.x * V - S.y * U
    LD      DE, (ARC_SX)
    LD      BC, (ARC_V)
    LD      HL, ARC_C1
    CALL    MUL_S16_S16
    LD      DE, (ARC_SY)
    LD      BC, (ARC_U)
    LD      HL, ARC_C2
    CALL    MUL_S16_S16
    CALL    SUB32_C1_C2
    ; Guardar signo de c1 (bit 7 = 1 si c1 < 0)
    PUSH    AF

    ; c2 = cross(P, E) = U * E.y - V * E.x
    LD      DE, (ARC_U)
    LD      BC, (ARC_EY)
    LD      HL, ARC_C1
    CALL    MUL_S16_S16
    LD      DE, (ARC_V)
    LD      BC, (ARC_EX)
    LD      HL, ARC_C2
    CALL    MUL_S16_S16
    CALL    SUB32_C1_C2         ; Bit 7 de A = 1 si c2 < 0
    LD      B, A                ; B bit 7 = signo(c2)
    POP     AF                  ; A bit 7 = signo(c1)

    LD      C, A
    LD      A, (ARC_REFLEX)
    OR      A
    JR      NZ, @TEST_OR

    ; Arco <= 180: dentro si c1 >= 0 AND c2 >= 0 (ambos bits 7 == 0)
    LD      A, C
    OR      B
    BIT     7, A
    JR      NZ, @OUTSIDE
    OR      A                   ; Carry = 0 (dentro)
    RET

@TEST_OR:
    ; Arco > 180: dentro si c1 >= 0 OR c2 >= 0 (algún bit 7 == 0)
    LD      A, C
    AND     B
    BIT     7, A
    JR      NZ, @OUTSIDE
    OR      A                   ; Carry = 0 (dentro)
    RET

@OUTSIDE:
    SCF                         ; Carry = 1 (fuera)
    RET

; ------------------------------------------------------------------------------
; VDP_DRAW_ARC: Dibuja un arco circular hueco (Grupo 20, PLOT 160..167)
; Entrada:  P0 = Centro, P1 = Punto inicio, P2 = Punto fin
; ------------------------------------------------------------------------------
VDP_DRAW_ARC:
    CALL    ARC_SETUP_COMMON
    RET     C                   ; Radio 0 ya tratado

    ; Si es círculo completo, usar directamente el motor de elipses
    LD      A, (ARC_REFLEX)
    CP      2
    JP      Z, VDP_OUTLINE_ELLIPSE

    ; Recorrer el círculo con algoritmo de punto medio en unidades lógicas (R)
    ; (x = R, y = 0, err = 1 - R) y proyectar X a pantalla (x2 en 512px)
    LD      HL, (ARC_R)
    LD      (ELP_X), HL
    LD      HL, 0
    LD      (ELP_Y), HL
    LD      HL, 1
    LD      DE, (ARC_R)
    OR      A
    SBC     HL, DE
    LD      (ELP_ERR), HL       ; err de 16 bits con signo

@ARC_LOOP:
    ; Mientras ELP_X >= ELP_Y
    LD      HL, (ELP_X)
    LD      DE, (ELP_Y)
    CALL    CMP_SIGNED_HL_DE
    RET     C

    ; Probar los 8 puntos simétricos (u, v) = (±x, ±y) y (±y, ±x)
    CALL    ARC_PLOT_8_OCTANTS

    ; Avanzar punto medio circular
    LD      HL, (ELP_Y)
    INC     HL
    LD      (ELP_Y), HL
    LD      HL, (ELP_ERR)
    BIT     7, H
    JR      NZ, @ERR_NEG

    ; err >= 0 -> x--, err += 2*(y - x) + 1
    LD      HL, (ELP_X)
    DEC     HL
    LD      (ELP_X), HL
    LD      DE, (ELP_X)
    LD      HL, (ELP_Y)
    OR      A
    SBC     HL, DE
    ADD     HL, HL
    INC     HL
    LD      DE, (ELP_ERR)
    ADD     HL, DE
    LD      (ELP_ERR), HL
    JR      @ARC_LOOP

@ERR_NEG:
    ; err < 0 -> err += 2*y + 1
    LD      HL, (ELP_Y)
    ADD     HL, HL
    INC     HL
    LD      DE, (ELP_ERR)
    ADD     HL, DE
    LD      (ELP_ERR), HL
    JR      @ARC_LOOP

; Helper: prueba y dibuja los 8 octantes para (ELP_X, ELP_Y)
ARC_PLOT_8_OCTANTS:
    ; (+x, +y), (-x, +y), (+x, -y), (-x, -y)
    LD      HL, (ELP_X)
    LD      DE, (ELP_Y)
    CALL    ARC_TRY_4_QUADS

    ; Si x == y, no repetir
    LD      HL, (ELP_X)
    LD      DE, (ELP_Y)
    CALL    CMP_SIGNED_HL_DE
    RET     Z

    ; (+y, +x), (-y, +x), (+y, -x), (-y, -x)
    LD      HL, (ELP_Y)
    LD      DE, (ELP_X)
    JP      ARC_TRY_4_QUADS

; Entrada: HL = |u|, DE = |v|
ARC_TRY_4_QUADS:
    PUSH    HL
    PUSH    DE
    CALL    ARC_TRY_PLOT_UV     ; (+u, +v)
    POP     DE
    POP     HL

    ; (-u, +v) si u != 0
    LD      A, H
    OR      L
    JR      Z, @SKIP_NEGU1
    PUSH    HL
    PUSH    DE
    CALL    CPL_HL
    CALL    ARC_TRY_PLOT_UV
    POP     DE
    POP     HL
@SKIP_NEGU1:
    ; Si v == 0, terminar
    LD      A, D
    OR      E
    RET     Z

    ; (+u, -v)
    PUSH    HL
    PUSH    DE
    CALL    CPL_DE
    CALL    ARC_TRY_PLOT_UV
    POP     DE
    POP     HL

    ; (-u, -v) si u != 0
    LD      A, H
    OR      L
    RET     Z
    CALL    CPL_HL
    CALL    CPL_DE
    JP      ARC_TRY_PLOT_UV

; Entrada: HL = u (lógico), DE = v (lógico, crece hacia arriba)
; Entrada: HL = u (lógico), DE = v (lógico, crece hacia arriba)
ARC_TRY_PLOT_UV:
    LD      (ARC_U), HL
    LD      (ARC_V), DE
    CALL    ARC_TEST_POINT
    RET     C                   ; Fuera del arco

    ; Convertir Y a pantalla: Y = CY - v
    LD      HL, (ELP_CY)
    LD      DE, (ARC_V)
    OR      A
    SBC     HL, DE
    LD      (END_Y), HL

    ; Convertir X a pantalla: en 512 px dibujar 2*u y 2*u+1 para evitar huecos
    LD      HL, (ARC_U)
    LD      A, (VDU_GVXW + 1)
    BIT     1, A
    JR      Z, @U_NO_DBL
    ADD     HL, HL
    LD      DE, (ELP_CX)
    ADD     HL, DE
    LD      (END_X), HL
    PUSH    HL
    CALL    VDP_PLOT_POINT
    POP     HL
    INC     HL
    LD      (END_X), HL
    JP      VDP_PLOT_POINT

@U_NO_DBL:
    LD      DE, (ELP_CX)
    ADD     HL, DE
    LD      (END_X), HL
    JP      VDP_PLOT_POINT

; ------------------------------------------------------------------------------
; ARC_DRAW_LOGICAL_SPAN: Dibuja un tramo lógico [DE..HL] en fila lógica ARC_V
; Entrada:  DE = u0, HL = u1 (DE <= HL)
; ------------------------------------------------------------------------------
ARC_DRAW_LOGICAL_SPAN:
    ; Validar DE <= HL
    PUSH    HL
    EX      DE, HL              ; HL = u0, DE = u1
    CALL    CMP_SIGNED_HL_DE
    EX      DE, HL              ; DE = u0, HL = u1
    POP     HL
    JR      C, @SPAN_OK
    JR      Z, @SPAN_OK
    RET
@SPAN_OK:
    ; Convertir u0 (DE) y u1 (HL) a X de pantalla
    LD      A, (VDU_GVXW + 1)
    BIT     1, A
    JR      Z, @NO_SCALE_512
    SLA     E
    RL      D                   ; u0 *= 2
    ADD     HL, HL
    INC     HL                  ; u1 = u1 * 2 + 1
@NO_SCALE_512:
    LD      BC, (ELP_CX)
    ADD     HL, BC              ; HL = X1 = CX + u1_px
    EX      DE, HL
    ADD     HL, BC              ; HL = X0 = CX + u0_px
    EX      DE, HL              ; DE = X0, HL = X1

    ; BC = Y_pantalla = ELP_CY - ARC_V
    PUSH    HL
    LD      HL, (ELP_CY)
    LD      BC, (ARC_V)
    OR      A
    SBC     HL, BC
    LD      B, H
    LD      C, L
    POP     HL
    JP      DRAW_HSPAN

; ------------------------------------------------------------------------------
; ARC_RAY_INTERVAL: Calcula el semiespacio de un rayo (dx, dy) en y = ARC_V
;   Inecuación: mode=0 -> dy * u <= dx * v  (cross(S, P) >= 0)
;               mode=1 -> dy * u >= dx * v  (cross(P, E) >= 0)
; Entrada:  DE = ray_x, BC = ray_y, A = mode (0=S, 1=E)
; Salida:   Carry = 0 -> válido, DE = L, HL = R (recortados a [-ARC_W, +ARC_W])
;           Carry = 1 -> vacío en esta fila
; ------------------------------------------------------------------------------
ARC_RAY_INTERVAL:
    PUSH    AF                  ; Guardar mode
    LD      A, B
    OR      C
    JR      NZ, @RAY_Y_NONZERO
; ray_y == 0: comprobar signo de (dx * v) para mode 0, o (-dx * v) para mode 1
    LD      HL, (ARC_V)
    LD      B, H
    LD      C, L
    LD      HL, ARC_C1
    CALL    MUL_S16_S16         ; ARC_C1 = dx * v
    POP     AF                  ; Recuperar mode (0 o 1) tras MUL_S16_S16
    OR      A
    JR      Z, @CHK_SIGN_RAY0
    
    ; mode 1: necesitamos -dx * v >= 0 -> negar ARC_C1
    LD      HL, ARC_C1
    CALL    NEG32
@CHK_SIGN_RAY0:
    LD      A, (ARC_C1 + 3)
    BIT     7, A
    JR      NZ, @RAY_EMPTY
    ; Todo el tramo [-ARC_W, +ARC_W] es válido
    LD      HL, (ARC_W)
    EX      DE, HL
    LD      HL, (ARC_W)
    CALL    CPL_HL
    EX      DE, HL              ; DE = -W, HL = +W
    OR      A
    RET

@RAY_EMPTY:
    SCF
    RET

@RAY_Y_NONZERO:
    ; Calcular u_int = (dx * ARC_V) / dy con signo
    ; Nota: Determinar si el semiespacio es u <= u_int (flag=0) o u >= u_int (flag=1)
    ;   mode 0 (dy*u <= dx*v): si dy > 0 -> u <= u_int (0); si dy < 0 -> u >= u_int (1)
    ;   mode 1 (dy*u >= dx*v): si dy > 0 -> u >= u_int (1); si dy < 0 -> u <= u_int (0)
    POP     AF                  ; A = mode (0 o 1)
    BIT     7, B
    JR      Z, @DY_POS
    XOR     1                   ; Invertir sentido de desigualdad si dy < 0
@DY_POS:
    PUSH    AF                  ; Guardar sentido (0 = u <= u_int, 1 = u >= u_int)
    LD      HL, (ARC_V)
    CALL    MUL_DIV_SIGNED      ; HL = u_int = (DE * HL) / BC
    POP     AF
    OR      A
    JR      NZ, @GE_BOUND

    ; u <= u_int -> intervalo [-W, min(W, u_int)]
    LD      DE, (ARC_W)
    CALL    CMP_SIGNED_HL_DE    ; ¿u_int < W?
    JR      C, @LE_MAX_OK
    EX      DE, HL              ; HL = W
@LE_MAX_OK:
    ; Comprobar que HL >= -W
    PUSH    HL
    LD      HL, (ARC_W)
    CALL    CPL_HL
    EX      DE, HL              ; DE = -W
    POP     HL                  ; HL = R
    CALL    CMP_SIGNED_HL_DE    ; ¿R < -W?
    RET     C                   ; Vacío si R < -W
    OR      A
    RET

@GE_BOUND:
    ; u >= u_int -> intervalo [max(-W, u_int), +W]
    PUSH    HL
    LD      HL, (ARC_W)
    CALL    CPL_HL
    EX      DE, HL              ; DE = -W
    POP     HL                  ; HL = u_int
    CALL    CMP_SIGNED_HL_DE    ; ¿u_int < -W?
    JR      NC, @GE_MIN_OK
    EX      DE, HL              ; HL = -W
@GE_MIN_OK:
    EX      DE, HL              ; DE = L
    LD      HL, (ARC_W)         ; HL = +W
    CALL    CMP_SIGNED_HL_DE    ; ¿+W < L?
    RET     C                   ; Vacío si W < L
    OR      A
    RET

; ------------------------------------------------------------------------------
; VDP_FILL_SECTOR: Rellena un sector circular (Grupo 22, PLOT 176..183)
; Entrada:  P0 = Centro, P1 = Punto inicio, P2 = Punto fin
; ------------------------------------------------------------------------------
VDP_FILL_SECTOR:
    CALL    ARC_SETUP_COMMON
    RET     C
    LD      A, (ARC_REFLEX)
    CP      2
    JP      Z, VDP_FILL_ELLIPSE

    ; Bucle v desde -R hasta +R
    LD      HL, (ARC_R)
    CALL    CPL_HL
    LD      (ARC_V), HL

@SEC_LOOP:
    LD      HL, (ARC_R)
    LD      DE, (ARC_V)
    CALL    CMP_SIGNED_HL_DE    ; ¿R < v?
    RET     C

    ; Calcular W = isqrt(R^2 - v^2)
    CALL    ARC_CALC_W_FOR_V

    ; Intervalo 1 (rayo S, mode 0)
    LD      DE, (ARC_SX)
    LD      BC, (ARC_SY)
    XOR     A
    CALL    ARC_RAY_INTERVAL
    JR      C, @I1_EMPTY
    LD      (ARC_L1), DE
    LD      (ARC_R1), HL
    LD      A, 1
    JR      @I1_DONE
@I1_EMPTY:
    XOR     A
@I1_DONE:
    LD      (ARC_V1_OK), A

    ; Intervalo 2 (rayo E, mode 1)
    LD      DE, (ARC_EX)
    LD      BC, (ARC_EY)
    LD      A, 1
    CALL    ARC_RAY_INTERVAL
    JR      C, @I2_EMPTY
    LD      (ARC_L2), DE
    LD      (ARC_R2_INT), HL
    LD      A, 1
    JR      @I2_DONE
@I2_EMPTY:
    XOR     A
@I2_DONE:
    LD      (ARC_V2_OK), A

    ; Combinar intervalos según ARC_REFLEX (0 = AND, 1 = OR)
    LD      A, (ARC_REFLEX)
    OR      A
    JR      NZ, @SEC_UNION

    ; AND: ambos deben ser válidos
    LD      A, (ARC_V1_OK)
    LD      B, A
    LD      A, (ARC_V2_OK)
    AND     B
    JP      Z, @SEC_NEXT

    ; L = max(L1, L2)
    LD      HL, (ARC_L1)
    LD      DE, (ARC_L2)
    CALL    CMP_SIGNED_HL_DE
    JR      NC, @AND_L_OK
    EX      DE, HL
@AND_L_OK:
    PUSH    HL                  ; Guardar L

    ; R = min(R1, R2)
    LD      HL, (ARC_R1)
    LD      DE, (ARC_R2_INT)
    CALL    CMP_SIGNED_HL_DE
    JR      C, @AND_R_OK
    EX      DE, HL
@AND_R_OK:
    POP     DE                  ; DE = L, HL = R
    CALL    ARC_DRAW_LOGICAL_SPAN
    JR      @SEC_NEXT

@SEC_UNION:
    LD      A, (ARC_V1_OK)
    OR      A
    JR      NZ, @U_HAS1
    LD      A, (ARC_V2_OK)
    OR      A
    JR      Z, @SEC_NEXT
    LD      DE, (ARC_L2)
    LD      HL, (ARC_R2_INT)
    CALL    ARC_DRAW_LOGICAL_SPAN
    JR      @SEC_NEXT

@U_HAS1:
    LD      A, (ARC_V2_OK)
    OR      A
    JR      NZ, @U_BOTH
    LD      DE, (ARC_L1)
    LD      HL, (ARC_R1)
    CALL    ARC_DRAW_LOGICAL_SPAN
    JR      @SEC_NEXT

@U_BOTH:
    ; Comprobar si se solapan: R1 >= L2 - 1 AND R2 >= L1 - 1
    LD      HL, (ARC_R1)
    INC     HL
    LD      DE, (ARC_L2)
    CALL    CMP_SIGNED_HL_DE    ; ¿R1 + 1 < L2?
    JR      C, @U_DISJOINT

    LD      HL, (ARC_R2_INT)
    INC     HL
    LD      DE, (ARC_L1)
    CALL    CMP_SIGNED_HL_DE    ; ¿R2 + 1 < L1?
    JR      C, @U_DISJOINT

    ; Se solapan: unir en [min(L1, L2), max(R1, R2)]
    LD      HL, (ARC_L1)
    LD      DE, (ARC_L2)
    CALL    CMP_SIGNED_HL_DE
    JR      C, @U_L_OK
    EX      DE, HL
@U_L_OK:
    PUSH    HL
    LD      HL, (ARC_R1)
    LD      DE, (ARC_R2_INT)
    CALL    CMP_SIGNED_HL_DE
    JR      NC, @U_R_OK
    EX      DE, HL
@U_R_OK:
    POP     DE
    CALL    ARC_DRAW_LOGICAL_SPAN
    JR      @SEC_NEXT

@U_DISJOINT:
    LD      DE, (ARC_L1)
    LD      HL, (ARC_R1)
    CALL    ARC_DRAW_LOGICAL_SPAN
    LD      DE, (ARC_L2)
    LD      HL, (ARC_R2_INT)
    CALL    ARC_DRAW_LOGICAL_SPAN

@SEC_NEXT:
    LD      HL, (ARC_V)
    INC     HL
    LD      (ARC_V), HL
    JP      @SEC_LOOP

; ------------------------------------------------------------------------------
; VDP_FILL_SEGMENT: Rellena un segmento circular (Grupo 21, PLOT 168..175)
; Entrada:  P0 = Centro, P1 = Punto inicio, P2 = Punto fin
; ------------------------------------------------------------------------------
VDP_FILL_SEGMENT:
    CALL    ARC_SETUP_COMMON
    RET     C
    LD      A, (ARC_REFLEX)
    CP      2
    JP      Z, VDP_FILL_ELLIPSE

    ; Proyectar E sobre la circunferencia de radio R: E' = (E * R) / |E|
    LD      DE, (ARC_EX)
    BIT     7, D
    CALL    NZ, CPL_DE
    LD      B, D
    LD      C, E
    CALL    MUL_U16_U16
    PUSH    HL
    PUSH    DE

    LD      DE, (ARC_EY)
    BIT     7, D
    CALL    NZ, CPL_DE
    LD      B, D
    LD      C, E
    CALL    MUL_U16_U16

    POP     BC
    EX      DE, HL
    ADD     HL, BC
    EX      DE, HL
    POP     BC
    ADC     HL, BC
    CALL    ISQRT_U32           ; BC = |E|
    LD      A, B
    OR      C
    RET     Z                   ; Vector fin nulo

    ; E'.x = (ARC_EX * ARC_R) / |E|
    PUSH    BC
    LD      DE, (ARC_EX)
    LD      HL, (ARC_R)
    CALL    MUL_DIV_SIGNED
    LD      (ARC_EX), HL
    POP     BC

    ; E'.y = (ARC_EY * ARC_R) / |E|
    LD      DE, (ARC_EY)
    LD      HL, (ARC_R)
    CALL    MUL_DIV_SIGNED
    LD      (ARC_EY), HL

    ; Vector cuerda: CDX = E'.x - S.x, CDY = E'.y - S.y
    LD      HL, (ARC_EX)
    LD      DE, (ARC_SX)
    OR      A
    SBC     HL, DE
    LD      (ARC_CDX), HL

    LD      HL, (ARC_EY)
    LD      DE, (ARC_SY)
    OR      A
    SBC     HL, DE
    LD      (ARC_CDY), HL

    ; Bucle v desde -R hasta +R
    LD      HL, (ARC_R)
    CALL    CPL_HL
    LD      (ARC_V), HL

@SEG_LOOP:
    LD      HL, (ARC_R)
    LD      DE, (ARC_V)
    CALL    CMP_SIGNED_HL_DE
    RET     C

    CALL    ARC_CALC_W_FOR_V

    ; Inecuación de cuerda: CDY * (u - S.x) >= CDX * (v - S.y)
    LD      BC, (ARC_CDY)
    LD      A, B
    OR      C
    JR      NZ, @SEG_CDY_NZ

    ; Cuerda horizontal (CDY == 0): válido si CDX * (v - S.y) <= 0
    LD      HL, (ARC_V)
    LD      DE, (ARC_SY)
    OR      A
    SBC     HL, DE
    LD      B, H
    LD      C, L
    LD      DE, (ARC_CDX)
    LD      HL, ARC_C1
    CALL    MUL_S16_S16
    LD      A, (ARC_C1 + 3)
    BIT     7, A
    JR      NZ, @SEG_FULL_ROW   ; < 0 -> dentro
    ; Comprobar si == 0
    LD      A, (ARC_C1 + 0)
    LD      HL, ARC_C1 + 1
    OR      (HL)
    INC     HL
    OR      (HL)
    INC     HL
    OR      (HL)
    JR      NZ, @SEG_NEXT       ; > 0 -> fuera
@SEG_FULL_ROW:
    LD      HL, (ARC_W)
    CALL    CPL_HL
    EX      DE, HL
    LD      HL, (ARC_W)
    CALL    ARC_DRAW_LOGICAL_SPAN
    JR      @SEG_NEXT

@SEG_CDY_NZ:
    ; u_bound = S.x + (CDX * (v - S.y)) / CDY
    LD      HL, (ARC_V)
    LD      DE, (ARC_SY)
    OR      A
    SBC     HL, DE              ; HL = v - S.y
    LD      DE, (ARC_CDX)
    LD      BC, (ARC_CDY)
    CALL    MUL_DIV_SIGNED      ; HL = (CDX * (v - S.y)) / CDY
    LD      DE, (ARC_SX)
    ADD     HL, DE              ; HL = u_bound

    ; Si CDY > 0 -> u >= u_bound; si CDY < 0 -> u <= u_bound
    LD      A, (ARC_CDY + 1)
    BIT     7, A
    JR      NZ, @SEG_LE

    ; u >= u_bound -> [max(-W, u_bound), +W]
    PUSH    HL
    LD      HL, (ARC_W)
    CALL    CPL_HL
    EX      DE, HL              ; DE = -W
    POP     HL                  ; HL = u_bound
    CALL    CMP_SIGNED_HL_DE
    JR      NC, @SEG_GE_OK
    EX      DE, HL
@SEG_GE_OK:
    EX      DE, HL              ; DE = L
    LD      HL, (ARC_W)         ; HL = +W
    CALL    ARC_DRAW_LOGICAL_SPAN
    JR      @SEG_NEXT

@SEG_LE:
    ; u <= u_bound -> [-W, min(+W, u_bound)]
    LD      DE, (ARC_W)
    CALL    CMP_SIGNED_HL_DE
    JR      C, @SEG_LE_OK
    EX      DE, HL
@SEG_LE_OK:
    PUSH    HL
    LD      HL, (ARC_W)
    CALL    CPL_HL
    EX      DE, HL              ; DE = -W
    POP     HL                  ; HL = R
    CALL    ARC_DRAW_LOGICAL_SPAN

@SEG_NEXT:
    LD      HL, (ARC_V)
    INC     HL
    LD      (ARC_V), HL
    JP      @SEG_LOOP

; ------------------------------------------------------------------------------
; ARC_CALC_W_FOR_V: Calcula ARC_W = isqrt(ARC_R2 - ARC_V^2)
; ------------------------------------------------------------------------------
ARC_CALC_W_FOR_V:
    LD      DE, (ARC_V)
    BIT     7, D
    CALL    NZ, CPL_DE
    LD      B, D
    LD      C, E
    CALL    MUL_U16_U16         ; HL:DE = v^2

    ; R^2 - v^2 -> HL:DE
    PUSH    HL                  ; Guardar v^2 alto
    LD      HL, (ARC_R2)
    OR      A
    SBC     HL, DE              ; HL = R^2_lo - v^2_lo
    EX      DE, HL              ; DE = diff_lo
    POP     BC                  ; BC = v^2 alto
    LD      HL, (ARC_R2 + 2)
    SBC     HL, BC              ; HL = diff_hi
    JR      NC, @W_POS
    LD      HL, 0
    LD      (ARC_W), HL
    RET
@W_POS:
    CALL    ISQRT_U32
    LD      (ARC_W), BC
    RET


; ==============================================================================
; MOTOR DE FLOOD FILL SCANLINE CON SRCH V9938 Y PILA EN RAM (PLOT 128..143)
; ==============================================================================

; ------------------------------------------------------------------------------
; VDP_FLOOD_FILL: Rellena un área cerrada desde (START_X, START_Y)
; Entrada:  START_X, START_Y = Punto semilla (pantalla, 16 bits con signo)
;           A = Modo (0 = rellenar sobre fondo B, 1 = rellenar hasta borde COLOR)
;           B = Color de fondo gráfico (GCOL_BG_COLOR, usado si A == 0)
;           COLOR, LOG_OP = Color y acción de relleno
; ------------------------------------------------------------------------------
VDP_FLOOD_FILL:
    LD      (FF_MODE), A
    OR      A
    JR      NZ, @FF_MODE_FG

    ; Modo 0 (PLOT 128..135): rellenar sobre fondo (B)
    LD      A, B
    LD      (FF_REF_COLOR), A
    ; Si COLOR == FF_REF_COLOR y LOG_OP == 0, evitar bucle infinito
    LD      HL, COLOR
    CP      (HL)
    JR      NZ, @FF_CHK_BOUNDS
    LD      A, (LOG_OP)
    OR      A
    RET     Z
    JR      @FF_CHK_BOUNDS

@FF_MODE_FG:
    ; Modo 1 (PLOT 136..143): rellenar hasta encontrar borde == COLOR
    LD      A, (COLOR)
    LD      (FF_REF_COLOR), A

@FF_CHK_BOUNDS:
    ; Comprobar que la semilla está dentro del viewport activo
    LD      DE, (START_X)
    LD      HL, (START_Y)
    CALL    VDP_CHK_IN_VP
    RET     C

    ; Comprobar que el píxel semilla es rellenable
    LD      HL, (START_X)
    LD      (END_X), HL
    LD      HL, (START_Y)
    LD      (END_Y), HL
    CALL    VDP_READ_POINT
    CALL    FF_IS_FILLABLE
    RET     C                   ; Semilla ya es borde -> salir

    ; Inicializar pila en RAM y apilar semilla inicial
    LD      HL, FF_STACK
    LD      (FF_SP), HL
    LD      DE, (START_X)
    LD      HL, (START_Y)
    CALL    FF_PUSH_SEED

@FF_MAIN_LOOP:
    ; Sacar siguiente semilla (DE = X, HL = Y); Carry = 1 si pila vacía
    CALL    FF_POP_SEED
    RET     C

    LD      (FF_X), DE
    LD      (FF_Y), HL

    ; Verificar que sigue siendo rellenable (pudo rellenarse en una pasada previa)
    LD      (END_X), DE
    LD      (END_Y), HL
    CALL    VDP_READ_POINT
    CALL    FF_IS_FILLABLE
    JR      C, @FF_MAIN_LOOP

    ; 1. Buscar borde izquierdo con SRCH (DIX = 1)
    LD      A, 00000100B        ; DIX = 1 (izquierda)
    CALL    FF_SRCH_DIR         ; Carry = 1 si borde encontrado (HL = X borde)
    JR      NC, @FF_LEFT_EDGE
    INC     HL                  ; Primer píxel rellenable = borde + 1
    LD      DE, (VDU_GVOX)
    CALL    CMP_SIGNED_HL_DE    ; ¿HL < VDU_GVOX?
    JR      NC, @FF_STORE_XL
@FF_LEFT_EDGE:
    LD      HL, (VDU_GVOX)
@FF_STORE_XL:
    LD      (FF_XL), HL

    ; 2. Buscar borde derecho con SRCH (DIX = 0)
    XOR     A                   ; DIX = 0 (derecha)
    CALL    FF_SRCH_DIR         ; Carry = 1 si borde encontrado (HL = X borde)
    JR      NC, @FF_RIGHT_EDGE
    DEC     HL                  ; Último píxel rellenable = borde - 1
    EX      DE, HL              ; DE = candidato
    LD      HL, (VDU_GVEX)
    CALL    CMP_SIGNED_HL_DE    ; ¿VDU_GVEX < candidato?
    JR      C, @FF_STORE_XR     ; Sí -> quedarse con VDU_GVEX (HL)
    EX      DE, HL              ; No -> usar candidato
    JR      @FF_STORE_XR
@FF_RIGHT_EDGE:
    LD      HL, (VDU_GVEX)
@FF_STORE_XR:
    LD      (FF_XR), HL

    ; 3. Pintar tramo horizontal [FF_XL..FF_XR] en fila FF_Y con DRAW_HSPAN
    LD      DE, (FF_XL)
    LD      HL, (FF_XR)
    LD      BC, (FF_Y)
    CALL    DRAW_HSPAN

    ; 4. Escanear fila superior (FF_Y - 1) si está dentro del viewport
    LD      HL, (FF_Y)
    LD      DE, (VDU_GVOY)
    CALL    CMP_SIGNED_HL_DE    ; ¿FF_Y <= VDU_GVOY?
    JR      C, @FF_TRY_BELOW
    JR      Z, @FF_TRY_BELOW
    DEC     HL
    LD      (FF_SCAN_Y), HL
    CALL    FF_SCAN_ROW

@FF_TRY_BELOW:
    ; 5. Escanear fila inferior (FF_Y + 1) si está dentro del viewport
    LD      HL, (VDU_GVEY)
    LD      DE, (FF_Y)
    CALL    CMP_SIGNED_HL_DE    ; ¿VDU_GVEY <= FF_Y?
    JR      C, @FF_MAIN_LOOP
    JR      Z, @FF_MAIN_LOOP
    EX      DE, HL
    INC     HL
    LD      (FF_SCAN_Y), HL
    CALL    FF_SCAN_ROW
    JP      @FF_MAIN_LOOP

; ------------------------------------------------------------------------------
; FF_IS_FILLABLE: Comprueba si el color en A es rellenable según FF_MODE
; Salida:   Carry = 0 si rellenable, Carry = 1 si es borde
; ------------------------------------------------------------------------------
FF_IS_FILLABLE:
    LD      C, A                ; C = color leído del píxel
    LD      A, (SCRMOD)
    CP      8
    LD      B, 0FFH             ; SCREEN 8: 8 bits
    JR      Z, @MASK_RDY
    CP      6
    LD      B, 03H              ; SCREEN 6: 2 bits (4 colores)
    JR      Z, @MASK_RDY
    LD      B, 0FH              ; SCREEN 4/5/7: 4 bits (16 colores)
@MASK_RDY:
    LD      A, (FF_REF_COLOR)
    AND     B
    LD      L, A                ; L = ref enmascarado
    LD      A, C
    AND     B                   ; A = píxel enmascarado
    LD      C, A
    LD      A, (FF_MODE)
    OR      A
    LD      A, C
    JR      NZ, @IS_FG_MODE
    ; Modo 0: rellenable si píxel == ref
    CP      L
    JR      Z, @FILL_YES
    SCF
    RET
@IS_FG_MODE:
    ; Modo 1: rellenable si píxel != ref
    CP      L
    JR      NZ, @FILL_YES
    SCF
    RET
@FILL_YES:
    OR      A                   ; Carry = 0 (rellenable)
    RET

; ------------------------------------------------------------------------------
; FF_SRCH_DIR: Ejecuta SRCH desde (FF_X, FF_Y) en dirección A (0=der, 4=izq)
; Salida:   Carry = 1 si borde detectado (HL = X del borde), Carry = 0 si no
; ------------------------------------------------------------------------------
FF_SRCH_DIR:
    LD      B, A                ; B = DIX (0 o 4)
    LD      A, (FF_MODE)
    OR      A
    JR      NZ, @EQ_ZERO        ; Modo 1 (hasta FG): EQ = 0 (parar si == CLR)
    SET     1, B                ; Modo 0 (hasta no-BG): EQ = 1 (parar si != CLR)
@EQ_ZERO:
    LD      HL, (FF_X)
    LD      DE, (FF_Y)
    ; Continúa en FF_SRCH_EXEC

; ------------------------------------------------------------------------------
; FF_SRCH_EXEC: Núcleo común de SRCH en (HL = SX, DE = SY, B = ARG)
; Salida:   Carry = 1 si encontrado (HL = X), Carry = 0 si no encontrado
; ------------------------------------------------------------------------------
FF_SRCH_EXEC:
    CALL    WAIT_VDP_READY
    LD      A, 32
    CALL    VDP_SET_R17         ; DI + R#17 := 32
    LD      C, VDP_INDR_PORT
    OUT     (C), L              ; R#32: SX bajo
    OUT     (C), H              ; R#33: SX alto
    CALL    VDP_OUT_Y_DE        ; R#34..R#35: SY + ACPAGE
    LD      A, 44
    CALL    VDP_SET_R17         ; R#17 := 44
    LD      A, (FF_REF_COLOR)
    OUT     (C), A              ; R#44: CLR
    OUT     (C), B              ; R#45: ARG (DIX | EQ)
    LD      A, VDP_CMD_SRCH
    OUT     (C), A              ; R#46: SRCH
    EI

    CALL    WAIT_VDP_READY
    LD      A, 2
    CALL    READ_VDP_STATUS     ; Bit 4 = BD (Border Detected)
    BIT     4, A
    JR      Z, @NO_BORDER
    LD      A, 8
    CALL    READ_VDP_STATUS
    LD      L, A
    LD      A, 9
    CALL    READ_VDP_STATUS
    AND     01H
    LD      H, A
    SCF                         ; Carry = 1 (encontrado en HL)
    RET
@NO_BORDER:
    OR      A                   ; Carry = 0 (sin coincidencia)
    RET

; ------------------------------------------------------------------------------
; FF_SCAN_ROW: Escanea fila FF_SCAN_Y en [FF_XL..FF_XR] usando SRCH hardware
; para saltar tramos enteros de golpe y apilar 1 semilla por tramo rellenable.
; ------------------------------------------------------------------------------
FF_SCAN_ROW:
    LD      HL, (FF_XL)
    LD      (FF_CUR_X), HL

@SCAN_LOOP:
    LD      HL, (FF_XR)
    LD      DE, (FF_CUR_X)
    CALL    CMP_SIGNED_HL_DE    ; ¿FF_XR < FF_CUR_X?
    RET     C

    ; Leer píxel actual para saber si estamos en tramo rellenable o en borde
    LD      (END_X), DE
    LD      HL, (FF_SCAN_Y)
    LD      (END_Y), HL
    CALL    VDP_READ_POINT
    CALL    FF_IS_FILLABLE
    JR      C, @SKIP_BORDER

    ; --- Píxel rellenable: apilar semilla y saltar con SRCH al siguiente borde ---
    LD      DE, (FF_CUR_X)
    LD      HL, (FF_SCAN_Y)
    CALL    FF_PUSH_SEED

    ; Buscar borde hacia la derecha (DIX = 0):
    ;   FF_MODE 0 (borde != CLR) -> EQ = 1 (B = 02H)
    ;   FF_MODE 1 (borde == CLR) -> EQ = 0 (B = 00H)
    LD      B, 0
    LD      A, (FF_MODE)
    OR      A
    JR      NZ, @SRCH_NEXT
    LD      B, 02H
    JR      @SRCH_NEXT

@SKIP_BORDER:
    ; --- Píxel borde: saltar con SRCH al siguiente píxel rellenable ---
    ;   FF_MODE 0 (rellenable == CLR) -> EQ = 0 (B = 00H)
    ;   FF_MODE 1 (rellenable != CLR) -> EQ = 1 (B = 02H)
    LD      B, 0
    LD      A, (FF_MODE)
    OR      A
    JR      Z, @SRCH_NEXT
    LD      B, 02H

@SRCH_NEXT:
    LD      HL, (FF_CUR_X)
    LD      DE, (FF_SCAN_Y)
    CALL    FF_SRCH_EXEC        ; Carry = 1 si encontrado (HL = nueva X)
    RET     NC                  ; Llegó al borde derecho de pantalla -> fin fila
    LD      (FF_CUR_X), HL
    JR      @SCAN_LOOP

; ------------------------------------------------------------------------------
; FF_PUSH_SEED: Apila (DE = X, HL = Y) en FF_STACK si queda espacio
; ------------------------------------------------------------------------------
FF_PUSH_SEED:
    PUSH    HL
    LD      HL, (FF_SP)
    PUSH    DE
    LD      DE, FF_STACK_END
    OR      A
    SBC     HL, DE              ; ¿FF_SP >= FF_STACK_END?
    POP     DE
    JR      NC, @PUSH_FULL      ; Pila llena: ignorar sin corromper RAM
    LD      HL, (FF_SP)
    LD      (HL), E
    INC     HL
    LD      (HL), D
    INC     HL
    POP     DE                  ; DE = Y original
    LD      (HL), E
    INC     HL
    LD      (HL), D
    INC     HL
    LD      (FF_SP), HL
    RET
@PUSH_FULL:
    POP     HL
    RET

; ------------------------------------------------------------------------------
; FF_POP_SEED: Extrae (DE = X, HL = Y) de FF_STACK (Carry = 1 si vacía)
; ------------------------------------------------------------------------------
FF_POP_SEED:
    LD      HL, (FF_SP)
    LD      DE, FF_STACK
    OR      A
    SBC     HL, DE
    JR      NZ, @HAS_ITEM
    SCF                         ; Pila vacía
    RET
@HAS_ITEM:
    LD      HL, (FF_SP)
    DEC     HL
    LD      B, (HL)             ; Y alto
    DEC     HL
    LD      C, (HL)             ; Y bajo
    DEC     HL
    LD      D, (HL)             ; X alto
    DEC     HL
    LD      E, (HL)             ; X bajo
    LD      (FF_SP), HL
    LD      H, B
    LD      L, C                ; HL = Y, DE = X
    OR      A                   ; Carry = 0
    RET

; ==============================================================================
; MOTOR DE TRIANGULO RELLENO CON CLIPPING DE VIEWPORT
; ==============================================================================

; ------------------------------------------------------------------------------
; CLIP_HORIZONTAL: Recorta START_X y END_X a los límites VDU_GVOX..VDU_GVEX
; ------------------------------------------------------------------------------
CLIP_HORIZONTAL:
    LD      HL, (START_X)
    CALL    CLIP_VAL_HL
    LD      (START_X), HL
    LD      HL, (END_X)
    CALL    CLIP_VAL_HL
    LD      (END_X), HL
    RET

; ------------------------------------------------------------------------------
; CLIP_VAL_HL: Recorta el valor con signo HL al rango [VDU_GVOX, VDU_GVEX]
; ------------------------------------------------------------------------------
CLIP_VAL_HL:
    LD      DE, (VDU_GVOX)
    CALL    CMP_SIGNED_HL_DE
    JR      NC, @CHECK_MAX
    EX      DE, HL              ; HL < Mínimo -> fijar al mínimo
    RET
@CHECK_MAX:
    LD      DE, (VDU_GVEX)
    CALL    CMP_SIGNED_HL_DE
    RET     C
    RET     Z
    EX      DE, HL              ; HL > Máximo -> fijar al máximo
    RET

; ------------------------------------------------------------------------------
; CLIP_VAL_Y_HL: Recorta el valor con signo HL al rango [VDU_GVOY, VDU_GVEY]
; ------------------------------------------------------------------------------
CLIP_VAL_Y_HL:
    LD      DE, (VDU_GVOY)
    CALL    CMP_SIGNED_HL_DE
    JR      NC, @CHECK_MAX_Y
    EX      DE, HL              ; HL < Mínimo -> fijar al mínimo
    RET
@CHECK_MAX_Y:
    LD      DE, (VDU_GVEY)
    CALL    CMP_SIGNED_HL_DE
    RET     C
    RET     Z
    EX      DE, HL              ; HL > Máximo -> fijar al máximo
    RET

; ------------------------------------------------------------------------------
; VDP_FILL_TRIANGLE: Rasteriza un triángulo sólido con vértices P0, P1 y P2
; ------------------------------------------------------------------------------
VDP_FILL_TRIANGLE:
    ; 1. Ordenar vértices verticalmente (P0_Y <= P1_Y <= P2_Y)
    CALL    SORT_POINTS

    ; 2. Calcular altura total y configurar el borde largo (P0 -> P2)
    LD      HL, (P2_Y)
    LD      DE, (P0_Y)
    OR      A
    SBC     HL, DE
    RET     Z                   ; Triángulo de altura 0

    LD      B, H
    LD      C, L                ; BC = Altura total (P2_Y - P0_Y)
    LD      IY, EDGE_LONG
    LD      HL, (P2_X)
    LD      DE, (P0_X)
    CALL    SETUP_EDGE_BRESENHAM

    ; 3. Renderizar mitad superior (P0 -> P1)
    LD      HL, (P1_Y)
    LD      DE, (P0_Y)
    OR      A
    SBC     HL, DE
    JR      Z, @SETUP_BOTTOM    ; Triángulo con base superior plana

    PUSH    HL
    LD      B, H
    LD      C, L
    LD      IY, EDGE_ACTIVE
    LD      HL, (P1_X)
    LD      DE, (P0_X)
    CALL    SETUP_EDGE_BRESENHAM

    POP     BC
    LD      HL, (P0_Y)
    LD      (SCAN_Y0), HL
    CALL    RENDER_LOOP

    ; 4. Renderizar mitad inferior (P1 -> P2)
@SETUP_BOTTOM:
    LD      HL, (P2_Y)
    LD      DE, (P1_Y)
    OR      A
    SBC     HL, DE
    RET     Z                   ; Triángulo con base inferior plana

    PUSH    HL
    LD      B, H
    LD      C, L
    LD      IY, EDGE_ACTIVE
    LD      HL, (P2_X)
    LD      DE, (P1_X)
    CALL    SETUP_EDGE_BRESENHAM

    POP     BC
    LD      HL, (P1_Y)
    LD      (SCAN_Y0), HL
    JP      RENDER_LOOP

; ------------------------------------------------------------------------------
; RENDER_LOOP: Bucle de líneas horizontales para rellenar medio triángulo
; Entrada:  BC = Número de líneas a procesar, SCAN_Y0 = Coordenada Y inicial
; ------------------------------------------------------------------------------
RENDER_LOOP:
    LD      A, B
    OR      C
    RET     Z
@LOOP:
    PUSH    BC
    LD      DE, (EDGE_LONG + 0)
    LD      HL, (EDGE_ACTIVE + 0)
    CALL    CMP_SIGNED_HL_DE    ; Carry = 1 si ACTIVE < LONG
    JR      NC, @RL_ORD
    EX      DE, HL              ; Garantizar DE <= HL
@RL_ORD:
    LD      BC, (SCAN_Y0)
    CALL    DRAW_HSPAN          ; Recorta X/Y y pinta 1 línea en ACPAGE

    ; Avanzar ambos bordes para el siguiente scanline
    LD      IY, EDGE_LONG
    CALL    UPDATE_EDGE
    LD      IY, EDGE_ACTIVE
    CALL    UPDATE_EDGE

    LD      HL, (SCAN_Y0)
    INC     HL
    LD      (SCAN_Y0), HL

    POP     BC
    DEC     BC
    LD      A, B
    OR      C
    JR      NZ, @LOOP
    RET

; ------------------------------------------------------------------------------
; SETUP_EDGE_BRESENHAM: Inicializa una estructura de borde para interpolar X
; Entrada:  DE = X origen, HL = X destino, BC = DY (> 0), IY = Estructura EDGE
; ------------------------------------------------------------------------------
SETUP_EDGE_BRESENHAM:
    LD      (IY+0), E
    LD      (IY+1), D           ; Current_X = X origen
    LD      (IY+6), C
    LD      (IY+7), B           ; DY

    OR      A
    SBC     HL, DE              ; HL = DX = X destino - X origen
    BIT     7, H
    JR      NZ, @NEGATIVE

    LD      (IY+10), 1          ; Sign_X = +1
    LD      (IY+11), 0
    JR      @CALC_ERR

@NEGATIVE:
    LD      (IY+10), 0FFH       ; Sign_X = -1
    LD      (IY+11), 0FFH
    CALL    CPL_HL              ; HL = |DX|

@CALC_ERR:
    LD      (IY+2), L           ; Guardar |DX|
    LD      (IY+3), H
    LD      (IY+4), 0           ; Error_Acc = 0
    LD      (IY+5), 0
    RET

; ------------------------------------------------------------------------------
; UPDATE_EDGE: Avanza la coordenada X del borde apuntado por IY un paso en Y
; ------------------------------------------------------------------------------
UPDATE_EDGE:
    LD      L, (IY+4)
    LD      H, (IY+5)
    LD      C, (IY+2)           ; BC = |DX|
    LD      B, (IY+3)
    ADD     HL, BC              ; Error_Acc += |DX|

    LD      C, (IY+6)           ; BC = DY
    LD      B, (IY+7)

@TEST_STEP:
    OR      A
    SBC     HL, BC
    JR      C, @FINISH          ; Error_Acc < DY -> fin de pasos en esta línea

    PUSH    HL
    LD      L, (IY+0)
    LD      H, (IY+1)
    LD      E, (IY+10)          ; DE = Sign_X
    LD      D, (IY+11)
    ADD     HL, DE
    LD      (IY+0), L
    LD      (IY+1), H
    POP     HL
    JR      @TEST_STEP

@FINISH:
    ADD     HL, BC              ; Restaurar resto del acumulador de error
    LD      (IY+4), L
    LD      (IY+5), H
    RET

; ------------------------------------------------------------------------------
; SORT_POINTS: Ordena P0, P1 y P2 por su coordenada Y con signo (P0 <= P1 <= P2)
; ------------------------------------------------------------------------------
SORT_POINTS:
    LD      HL, (P0_Y)
    LD      DE, (P1_Y)
    CALL    CMP_SIGNED_HL_DE
    JR      C, @SKIP1
    JR      Z, @SKIP1
    CALL    SWAP_P0_P1
@SKIP1:
    LD      HL, (P1_Y)
    LD      DE, (P2_Y)
    CALL    CMP_SIGNED_HL_DE
    JR      C, @SKIP2
    JR      Z, @SKIP2
    CALL    SWAP_P1_P2
@SKIP2:
    LD      HL, (P0_Y)
    LD      DE, (P1_Y)
    CALL    CMP_SIGNED_HL_DE
    RET     C
    RET     Z
    JP      SWAP_P0_P1

SWAP_P0_P1:
    LD      HL, P0_X
    LD      DE, P1_X
    JR      DO_SWAP_POINTS

SWAP_P1_P2:
    LD      HL, P1_X
    LD      DE, P2_X

DO_SWAP_POINTS:
    LD      B, 4
@LOOP:
    LD      A, (HL)
    LD      C, (DE)
    LD      (HL), C
    LD      (DE), A
    INC     HL
    INC     DE
    DJNZ    @LOOP
    RET


; ==============================================================================
; CURSOR, ESCALADO DE COORDENADAS, SCROLL Y BORRADO DE PANTALLA
; ==============================================================================

; ------------------------------------------------------------------------------
; PCSR: Mueve el cursor de texto/gráfico a la columna/fila indicadas
; Entrada:  DE = Columna (izquierda = 0), HL = Fila (arriba = 0)
; Destruye: AF, DE, HL
; ------------------------------------------------------------------------------
PCSR:
    LD      A, E
    LD      (CSRXTP), A
    LD      A, L
    LD      (CSRYTP), A
    LD      H, A
    LD      L, E
    CALL    SCALE_TEXT_POS      ; Devuelve D = X, E = Y, Carry = 1 si X >= 256
    LD      HL, GRPACY + 1
    LD      (HL), 0             ; GRPACY alto
    DEC     HL
    LD      (HL), E             ; GRPACY bajo
    DEC     HL
    JR      NC, @NO_CARRY
    LD      (HL), 1             ; GRPACX alto (X >= 256 en modos de 512 px)
    JR      @STORE_X_LOW
@NO_CARRY:
    LD      (HL), 0             ; GRPACX alto
@STORE_X_LOW:
    DEC     HL
    LD      (HL), D             ; GRPACX bajo
    DEC     HL
    LD      (HL), 0             ; Limpiar GYPOSH / GXPOSH
    DEC     HL
    LD      (HL), 0
    DEC     HL
    LD      (HL), 0
    DEC     HL
    LD      (HL), 0
    RET

; ------------------------------------------------------------------------------
; SCALE_TEXT_POS: Convierte coordenadas de texto (L = col, H = fila) a píxeles
; Salida:   D = X baja (Carry = bit 8 de X en modos de 80 col), E = Y
; ------------------------------------------------------------------------------
SCALE_TEXT_POS:
    LD      A, (SCRMOD)
    CP      2
    JR      C, @IS_TXT_MODE     ; Modos 0 y 1: posicionamiento vía BIOS POSIT
    CP      6
    JR      C, @IS_32_COLUMNS   ; Modos 2..5: caracteres de 8 píxeles de ancho
    CP      8
    JR      Z, @IS_32_COLUMNS   ; Modo 8: caracteres de 8 píxeles de ancho

    ; Modos 6 y 7 (80 columnas, caracteres de 6 píxeles de ancho)
    CALL    @Y_CALC
    LD      A, L
    SLA     A                   ; Columna * 2
    ADD     A, L                ; Columna * 3 (0..237)
    SLA     A                   ; Columna * 6 (Carry = bit 8 si >= 256)
    LD      D, A
    RET

@IS_32_COLUMNS:
    LD      A, L
    SLA     A
    SLA     A
    SLA     A                   ; Columna * 8
    LD      D, A

@Y_CALC:
    LD      A, H
    SLA     A
    SLA     A
    SLA     A                   ; Fila * 8
    LD      E, A
    RET

@IS_TXT_MODE:
    LD      A, H
    LD      H, L
    LD      L, A
    INC     H                   ; En la BIOS MSX el origen de texto es (1,1)
    INC     L
    PUSH    HL
    LD      IX, POSIT
    LD      IY, (EXPTBL - 1)
    CALL    CALSLT
    POP     DE
    RET

; ------------------------------------------------------------------------------
; SCALE_GRAPHIC_POS: Escala coordenadas lógicas BBC (1280x1024) a píxeles MSX
; Entrada:  DE = Coordenada X lógica, HL = Coordenada Y lógica (con signo)
; Salida:   DE = Coordenada X escalada, HL = Coordenada Y escalada
; ------------------------------------------------------------------------------
SCALE_GRAPHIC_POS:
    PUSH    AF
    PUSH    HL                  ; Guardar Y original
    PUSH    DE                  ; Guardar X original

    ; Comprobar si X está en el rango rápido de la tabla LUT [-1279..1279]
    LD      HL, 1279
    BIT     7, D
    JR      NZ, @X_IS_NEGATIVE

    OR      A
    SBC     HL, DE
    JR      C, @FORCE_INTEGERS
    JR      @X_IS_SAFE

@X_IS_NEGATIVE:
    ADD     HL, DE
    BIT     7, H
    JR      NZ, @FORCE_INTEGERS

@X_IS_SAFE:
    ; Comprobar si Y está en el rango rápido de la tabla LUT [-1059..1059]
    POP     DE
    POP     HL
    PUSH    HL
    PUSH    DE

    LD      DE, 1059
    BIT     7, H
    JR      NZ, @Y_IS_NEGATIVE

    EX      DE, HL
    OR      A
    SBC     HL, DE
    JR      C, @FORCE_INTEGERS
    JR      @USE_LUT

@Y_IS_NEGATIVE:
    ADD     HL, DE
    BIT     7, H
    JR      NZ, @FORCE_INTEGERS

@USE_LUT:
    ; Si el modo actual es de 192 líneas (bit 2 de VDU_GVXH == 0), usar cálculo exacto
    LD      A, (VDU_GVXH)
    BIT     2, A
    JR      Z, @FORCE_INTEGERS
    POP     DE
    POP     HL
    CALL    LUT_SCALE_GRAPHIC_POS
    POP     AF
    RET

@FORCE_INTEGERS:
    POP     DE
    POP     HL
    CALL    CALC_SCALE_GRAPHIC_POS
    POP     AF
    RET

; ------------------------------------------------------------------------------
; LUT_SCALE_GRAPHIC_POS: Escalado rápido mediante tablas precalculadas
; ------------------------------------------------------------------------------
LUT_SCALE_GRAPHIC_POS:
    PUSH    BC
    PUSH    HL

    LD      BC, (VDU_GVXW)      ; Cargar ancho físico en BC
    BIT     7, D
    JR      NZ, @DE_IS_NEGATIVE
    RES     1, C
@SCALE_DE:
    LD      HL, lut_scale_256
    ADD     HL, DE
    LD      E, (HL)
    BIT     1, B                ; ¿Resolución horizontal de 512 píxeles?
    LD      D, 0
    JR      Z, @WIDTH_256
    INC     HL
    INC     HL
    LD      A, (HL)
    ADD     A, E
    LD      E, A
    LD      D, 0
    RL      D
@WIDTH_256:
    BIT     1, C
    JR      Z, @SCALE_Y
    CALL    CPL_DE
    JR      @SCALE_Y

@DE_IS_NEGATIVE:
    CALL    CPL_DE
    SET     1, C
    JR      @SCALE_DE

@SCALE_Y:
    POP     HL                  ; Recuperar Y original
    PUSH    DE                  ; Guardar X ya escalada
    LD      BC, (VDU_GVXH)      ; Cargar alto físico
    BIT     7, H
    JR      NZ, @HL_IS_NEGATIVE
    RES     1, C
@SCALE_HL:
    LD      DE, lut_scale_212
    ADD     HL, DE
    LD      L, (HL)
    LD      H, 0
    BIT     1, C
    JR      Z, @END_SCALE
    CALL    CPL_HL
    JR      @END_SCALE

@HL_IS_NEGATIVE:
    CALL    CPL_HL
    SET     1, C
    JR      @SCALE_HL

@END_SCALE:
    POP     DE
    POP     BC
    RET

; ------------------------------------------------------------------------------
; CALC_SCALE_GRAPHIC_POS: Escalado exacto mediante aritmética entera de 32 bits
; (MUL_DIV_SIGNED), sin depender de FPP/math.asm.
; Usado automáticamente cuando las coordenadas exceden el rango de las LUT.
; ------------------------------------------------------------------------------
CALC_SCALE_GRAPHIC_POS:
    PUSH    BC
    PUSH    HL                  ; Guardar Y lógica

    ; Escalar eje X: DE = (X * VDU_GVXW) / 1280
    LD      HL, (VDU_GVXW)
    LD      BC, 1280
    CALL    MUL_DIV_SIGNED
    EX      DE, HL              ; DE = X escalada

    ; Escalar eje Y: HL = (Y * VDU_GVXH) / 1060
    POP     HL                  ; Recuperar Y lógica
    PUSH    DE                  ; Guardar X escalada
    LD      DE, (VDU_GVXH)
    LD      BC, 1060            ; Múltiplo de 5 coherente con la escala de 212 líneas
    CALL    MUL_DIV_SIGNED

    POP     DE                  ; Recuperar X escalada
    POP     BC
    RET

; ------------------------------------------------------------------------------
; VSCROLL: Avanza una línea el registro de scroll vertical por hardware (R#23)
; ------------------------------------------------------------------------------
VSCROLL:
    LD      A, (SCROLL_Y_POS)
    INC     A
    LD      (SCROLL_Y_POS), A
    LD      L, A
    LD      H, 97H              ; R#23 con bit 7 activo
    CALL    WRITE_VDP_REG
    XOR     A
    LD      (GRPACY), A
    RET

; ------------------------------------------------------------------------------
; CLS: Borra la pantalla activa invocando la rutina CLS de la BIOS
; ------------------------------------------------------------------------------
CLS:
    PUSH    IX
    PUSH    IY
    LD      IX, CLS_BIOS
    LD      IY, (EXPTBL - 1)
    XOR     A
    CALL    CALSLT
    POP     IY
    POP     IX
    RET
