; ==============================================================================
; TITULO:   EMULADOR DE MAQUINA DE ESTADOS VDU (BBC BASIC PARA MSX-DOS 2)
; AUTOR:    COPYRIGHT (C) J.MARI-AGUIRRE 2025-2042
; VERSION:  1.6 (Bloque C - Paralelogramo, VDU 20 Paleta y Bloque LMMM)
; ==============================================================================

; --- Punto de entrada público invocado desde EXTBIO (grxextbios.asm) ---
    PUBLIC  VDU_CMD_W

; --- Variables de estado y trabajo exportadas por vdpsub.asm ---
    EXTERN  START_X
    EXTERN  START_Y
    EXTERN  END_X
    EXTERN  END_Y
    EXTERN  COLOR
    EXTERN  LOG_OP
    EXTERN  P0_X
    EXTERN  P0_Y
    EXTERN  P1_X
    EXTERN  P1_Y
    EXTERN  P2_X
    EXTERN  P2_Y
    EXTERN  ELP_CX
    EXTERN  ELP_CY
    EXTERN  ELP_RX
    EXTERN  ELP_RY

    EXTERN  VDU_GVOX
    EXTERN  VDU_GVOY
    EXTERN  VDU_GVXW
    EXTERN  VDU_GVXH
    EXTERN  VDU_GVEX
    EXTERN  VDU_GVEY
    EXTERN  VDU_ORG_X
    EXTERN  VDU_ORG_Y
    EXTERN  PALETTE

; --- Primitivas de bajo nivel exportadas por vdpsub.asm ---
    EXTERN  VDP_PLOT_POINT
    EXTERN  VDP_READ_POINT
    EXTERN  VDP_DRAW_LINE
    EXTERN  VDP_FILL_RECT
    EXTERN  VDP_OUTLINE_RECT
    EXTERN  VDP_FILL_TRIANGLE
    EXTERN  VDP_OUTLINE_TRIANGLE
    EXTERN  VDP_FILL_HLINE
    EXTERN  VDP_CLEAR_VIEWPORT
    EXTERN  VDP_OUTLINE_ELLIPSE
    EXTERN  VDP_FILL_ELLIPSE
    EXTERN  VDP_COPY_BLOCK
    EXTERN  RESET_DEFAULT_PALETTE
    EXTERN  SCALE_GRAPHIC_POS
    EXTERN  PCSR
    EXTERN  VSCROLL
    EXTERN  CLS
    EXTERN  CPL_HL
    EXTERN  CMP_SIGNED_HL_DE
    EXTERN  MUL_U16_U16
    EXTERN  ISQRT_U32
    EXTERN  FIND_PHYSICAL_COLOR
    EXTERN  FIND_LOGICAL_COLOR
    EXTERN  SET_PALETTE_ENTRY
    EXTERN  SET_TEXT_COLORS

; ==============================================================================
; CONSTANTES DE BIOS MSX, BDOS Y CARACTERES DE CONTROL
; ==============================================================================
LINL40              EQU 0F3AEH      ; Número de columnas en modos de texto
FORCLR              EQU 0F3E9H      ; Color de primer plano actual (texto)
BAKCLR              EQU 0F3EAH      ; Color de fondo actual (texto)
BDRCLR              EQU 0F3EBH      ; Color del borde
SCRMOD              EQU 0FCAFH      ; Modo de pantalla actual
GXPOSH              EQU 0FCB3H      ; Posición X previa del cursor gráfico
GYPOSH              EQU 0FCB5H      ; Posición Y previa del cursor gráfico
GRPACX              EQU 0FCB7H      ; Acumulador X del cursor gráfico actual
GRPACY              EQU 0FCB9H      ; Acumulador Y del cursor gráfico actual
EXPTBL              EQU 0FCC1H      ; Slot de la ROM BIOS principal

CALSLT              EQU 001CH       ; Llamada inter-slot a la ROM BIOS
CHGMOD              EQU 005FH       ; Cambiar modo de pantalla (A = modo)
GRPPRT              EQU 008DH       ; Imprimir carácter sobre pantalla gráfica

CPM                 EQU 0005H       ; Entrada a funciones BDOS (MSX-DOS)
BDOS_CONSOLE_OUTPUT EQU 02H         ; Función BDOS: salida por consola

BEL                 EQU 07H         ; Pitido (Bell)
LF                  EQU 0AH         ; Salto de línea
CR                  EQU 0DH         ; Retorno de carro
CRG                 EQU 1CH         ; Cursor derecha
CLF                 EQU 1DH         ; Cursor izquierda
CUP                 EQU 1EH         ; Cursor arriba

VDP_LOGOP_XOR       EQU 03H         ; Operación lógica EOR/XOR del VDP (inverso)


; ==============================================================================
; VARIABLES Y TABLAS DE LA MAQUINA DE ESTADOS VDU
; ==============================================================================
VDU_MODE:           DEFB 0          ; Comando VDU activo (0 = ninguno)
VDU_ARGV:           DEFS 32         ; Cola inversa de argumentos recibidos
VDU_ARGC:           DEFB 0          ; Número de bytes pendientes de recibir

; --- Estado de colores y acciones gráficas BBC BASIC (VDU 18 / GCOL) ---
GCOL_FG_COLOR:      DEFB 0FH        ; Color físico gráfico de primer plano
GCOL_FG_ACTION:     DEFB 00H        ; Acción lógica de primer plano (0..4)
GCOL_BG_COLOR:      DEFB 00H        ; Color físico gráfico de fondo
GCOL_BG_ACTION:     DEFB 00H        ; Acción lógica de fondo (0..4)

; --- Coordenadas destino actuales durante la ejecución de VDU 25 (PLOT) ---
PLOT_CUR_X:         DEFW 0000H
PLOT_CUR_Y:         DEFW 0000H

; --- Variables temporales para VDU 24 (definición de ventana gráfica) ---
WIN_X1:             DEFW 0000H
WIN_Y1:             DEFW 0000H
WIN_X2:             DEFW 0000H
WIN_Y2:             DEFW 0000H

; Tabla de longitud de parámetros esperados por cada código VDU (0..31)
VDU_ARGC_LIST:
    DEFB 0          ; VDU 0  - No hace nada
    DEFB 0          ; VDU 1  - Enviar siguiente carácter a impresora
    DEFB 0          ; VDU 2  - Activar impresora
    DEFB 0          ; VDU 3  - Desactivar impresora
    DEFB 0          ; VDU 4  - Escribir texto en cursor de texto
    DEFB 0          ; VDU 5  - Escribir texto en cursor gráfico
    DEFB 0          ; VDU 6  - Habilitar salida a pantalla VDU
    DEFB 0          ; VDU 7  - Emitir pitido (BEL)
    DEFB 0          ; VDU 8  - Mover cursor un carácter a la izquierda
    DEFB 0          ; VDU 9  - Mover cursor un carácter a la derecha
    DEFB 0          ; VDU 10 - Bajar cursor una línea (LF)
    DEFB 0          ; VDU 11 - Subir cursor una línea
    DEFB 0          ; VDU 12 - Borrar pantalla de texto (CLS)
    DEFB 0          ; VDU 13 - Retorno de carro (CR)
    DEFB 0          ; VDU 14 - Activar modo paginado
    DEFB 0          ; VDU 15 - Desactivar modo paginado
    DEFB 0          ; VDU 16 - Borrar ventana gráfica (CLG)
    DEFB 1          ; VDU 17 - Definir color de texto (COLOUR n)
    DEFB 2          ; VDU 18 - Definir modo y color gráfico (GCOL k, c)
    DEFB 5          ; VDU 19 - Definir paleta lógica/RGB (COLOUR l, p / l, r, g, b)
    DEFB 0          ; VDU 20 - Restaurar colores y paleta por defecto
    DEFB 0          ; VDU 21 - Deshabilitar salida VDU hasta recibir VDU 6
    DEFB 1          ; VDU 22 - Cambiar modo de pantalla (MODE n)
    DEFB 1          ; VDU 23 - Redefinir caracteres / control de cursor
    DEFB 8          ; VDU 24 - Definir ventana gráfica (4 palabras)
    DEFB 5          ; VDU 25 - Comando gráfico PLOT k, x, y (1 byte + 2 palabras)
    DEFB 0          ; VDU 26 - Restaurar ventanas de texto y gráficos por defecto
    DEFB 0          ; VDU 27 - Enviar siguiente carácter sin interpretar
    DEFB 4          ; VDU 28 - Definir ventana de texto (4 bytes)
    DEFB 4          ; VDU 29 - Definir origen gráfico ORIGIN x, y (2 palabras)
    DEFB 0          ; VDU 30 - Llevar cursor a la esquina superior izquierda (Home)
    DEFB 2          ; VDU 31 - Posicionar cursor de texto TAB(x, y)

; Tabla de vectores de ejecución para VDU 0..31
VDU_SUBR_LIST:
    DEFW VDU0
    DEFW VDU1
    DEFW VDU2
    DEFW VDU3
    DEFW VDU4
    DEFW VDU5
    DEFW VDU6
    DEFW VDU7
    DEFW VDU8
    DEFW VDU9
    DEFW VDU10
    DEFW VDU11
    DEFW VDU12
    DEFW VDU13
    DEFW VDU14
    DEFW VDU15
    DEFW VDU16
    DEFW VDU17
    DEFW VDU18
    DEFW VDU19
    DEFW VDU20
    DEFW VDU21
    DEFW VDU22
    DEFW VDU23
    DEFW VDU24
    DEFW VDU25
    DEFW VDU26
    DEFW VDU27
    DEFW VDU28
    DEFW VDU29
    DEFW VDU30
    DEFW VDU31

; Tabla de saltos por grupo de VDU 25 (índice = k >> 3, 32 grupos 0..31)
; Sigue la especificación BBC Micro / BBC BASIC V:
;   Bits 0..1: 0 = Mover, 1 = Primer plano (FG), 2 = Inverso (XOR), 3 = Fondo (BG)
;   Bit  2:    0 = Coordenadas relativas, 1 = Coordenadas absolutas
PLOT_GROUP_TABLE:
    DEFW PLOT_GRP_LINE          ; 00 (000..007): Línea sólida (ambos extremos)
    DEFW PLOT_GRP_LINE          ; 01 (008..015): Línea sólida sin último punto
    DEFW PLOT_GRP_LINE          ; 02 (016..023): Línea punteada (pendiente -> sólida)
    DEFW PLOT_GRP_LINE          ; 03 (024..031): Línea punteada sin último punto
    DEFW PLOT_GRP_LINE          ; 04 (032..039): Línea sólida sin primer punto
    DEFW PLOT_GRP_LINE          ; 05 (040..047): Línea sólida sin ambos extremos
    DEFW PLOT_GRP_LINE          ; 06 (048..055): Línea punteada sin primer punto
    DEFW PLOT_GRP_LINE          ; 07 (056..063): Línea punteada sin ambos extremos
    DEFW PLOT_GRP_POINT         ; 08 (064..071): Punto individual (PSET)
    DEFW PLOT_GRP_HLINE         ; 09 (072..079): Relleno horizontal hasta no-fondo
    DEFW PLOT_GRP_TRI_FILL      ; 10 (080..087): Triángulo relleno
    DEFW PLOT_GRP_NOP           ; 11 (088..095): Relleno horizontal der. hasta fondo
    DEFW PLOT_GRP_RECT_FILL     ; 12 (096..103): Rectángulo relleno
    DEFW PLOT_GRP_NOP           ; 13 (104..111): Relleno horizontal hasta primer plano
    DEFW PLOT_GRP_PARA_FILL     ; 14 (112..119): Paralelogramo relleno
    DEFW PLOT_GRP_NOP           ; 15 (120..127): Relleno horizontal der. hasta no-FG
    DEFW PLOT_GRP_NOP           ; 16 (128..135): Flood fill hasta no-fondo (129=POINT)
    DEFW PLOT_GRP_NOP           ; 17 (136..143): Flood fill hasta primer plano
    DEFW PLOT_GRP_CIRC_OUTLINE  ; 18 (144..151): Círculo hueco
    DEFW PLOT_GRP_CIRC_FILL     ; 19 (152..159): Círculo relleno
    DEFW PLOT_GRP_NOP           ; 20 (160..167): Arco circular
    DEFW PLOT_GRP_NOP           ; 21 (168..175): Segmento circular relleno
    DEFW PLOT_GRP_NOP           ; 22 (176..183): Sector circular relleno
    DEFW PLOT_GRP_BLOCK         ; 23 (184..191): Copia/movimiento de bloque
    DEFW PLOT_GRP_ELP_OUTLINE   ; 24 (192..199): Elipse hueca
    DEFW PLOT_GRP_ELP_FILL      ; 25 (200..207): Elipse rellena
    DEFW PLOT_GRP_TRI_OUTLINE   ; 26 (208..215): Extensión MSX - Triángulo hueco (clip)
    DEFW PLOT_GRP_RECT_OUTLINE  ; 27 (216..223): Extensión MSX - Rectángulo hueco (clip)
    DEFW PLOT_GRP_NOP           ; 28 (224..231): Reservado
    DEFW PLOT_GRP_NOP           ; 29 (232..239): Reservado
    DEFW PLOT_GRP_NOP           ; 30 (240..247): Reservado
    DEFW PLOT_GRP_NOP           ; 31 (248..255): Reservado


; ==============================================================================
; MAQUINA DE ESTADOS PRINCIPAL VDU
; ==============================================================================

; ------------------------------------------------------------------------------
; VDU_CMD_W: Procesa un byte enviado al flujo VDU
; Entrada:  E = Carácter o parámetro recibido
; Salida:   A = Valor de retorno opcional (usado por lectura de píxel en POINT)
; ------------------------------------------------------------------------------
VDU_CMD_W:
    LD      A, (VDU_ARGC)       ; ¿Estamos esperando parámetros de un comando activo?
    OR      A
    JR      NZ, VDU_READ_PARAMS_MODE

    LD      A, E
    CP      32                  ; Si el código es >= 32, es un carácter imprimible
    JP      NC, GOSWRCH

    ; Iniciar nuevo comando de control VDU (0..31)
    LD      (VDU_MODE), A
    XOR     A
    LD      (VDU_ARGV), A       ; Limpiar primer slot de argumentos

    LD      D, 0                ; E ya contiene el código de comando (0..31)
    LD      HL, VDU_ARGC_LIST
    ADD     HL, DE
    LD      A, (HL)
    LD      (VDU_ARGC), A
    OR      A                   ; Si requiere argumentos, salir a esperarlos
    RET     NZ

EXEC_VDU_CMD:
    LD      HL, VDU_MODE
    LD      A, (HL)             ; Obtener comando VDU a ejecutar
    LD      (HL), 0             ; Limpiar estado activo
    ADD     A, A                ; Multiplicar índice por 2
    LD      E, A
    LD      D, 0
    LD      HL, VDU_SUBR_LIST
    ADD     HL, DE
    LD      E, (HL)
    INC     HL
    LD      D, (HL)
    EX      DE, HL
    JP      (HL)                ; Salto directo; el RET de la subrutina finaliza

VDU_READ_PARAMS_MODE:
    DEC     A                   ; Queda un byte menos por recibir
    LD      (VDU_ARGC), A
    LD      C, A                ; Almacenar en orden inverso: VDU_ARGV + (ARGC - 1)
    LD      B, 0
    LD      HL, VDU_ARGV
    ADD     HL, BC
    LD      (HL), E
    OR      A                   ; ¿Se han recibido ya todos los argumentos?
    RET     NZ
    JR      EXEC_VDU_CMD


; ==============================================================================
; UTILIDADES DE CURSOR DE TEXTO EN MODO GRAFICO
; ==============================================================================

; ------------------------------------------------------------------------------
; GET_CHAR_WIDTH: Devuelve en A el ancho de carácter en píxeles (6 u 8)
; ------------------------------------------------------------------------------
GET_CHAR_WIDTH:
    LD      A, (SCRMOD)
    CP      6
    JR      Z, @W6
    CP      7
    JR      Z, @W6
    LD      A, 8
    RET
@W6:
    LD      A, 6
    RET


; ==============================================================================
; IMPLEMENTACION DE COMANDOS VDU (0..31)
; ==============================================================================

VDU0:
VDU1:
VDU2:
VDU3:
VDU4:
VDU5:
VDU6:
    RET

VDU7:
    LD      E, BEL
    LD      C, BDOS_CONSOLE_OUTPUT
    LD      B, 0
    JP      GOSWRCH

; ------------------------------------------------------------------------------
; VDU 8: Mover cursor un carácter a la izquierda
; ------------------------------------------------------------------------------
VDU8:
    LD      A, (SCRMOD)
    CP      2
    JR      C, @TXT_MODE
    CALL    GET_CHAR_WIDTH
    LD      E, A
    LD      D, 0
    LD      HL, (GRPACX)
    OR      A
    SBC     HL, DE
    RET     C                   ; No retroceder por debajo de X = 0
    LD      (GRPACX), HL
    RET
@TXT_MODE:
    LD      E, CLF
    LD      C, BDOS_CONSOLE_OUTPUT
    LD      B, 0
    JP      GOSWRCH

; ------------------------------------------------------------------------------
; VDU 9: Mover cursor un carácter a la derecha
; ------------------------------------------------------------------------------
VDU9:
    LD      A, (SCRMOD)
    CP      2
    JR      C, @TXT_MODE
    CALL    GET_CHAR_WIDTH
    LD      E, A
    LD      D, 0
    LD      HL, (GRPACX)
    ADD     HL, DE
    LD      (GRPACX), HL
    RET
@TXT_MODE:
    LD      E, CRG
    LD      C, BDOS_CONSOLE_OUTPUT
    LD      B, 0
    JP      GOSWRCH

VDU10:
    LD      E, LF
    LD      C, BDOS_CONSOLE_OUTPUT
    LD      B, 0
    JP      GOSWRCH

; ------------------------------------------------------------------------------
; VDU 11: Subir cursor una línea (8 píxeles)
; ------------------------------------------------------------------------------
VDU11:
    LD      A, (SCRMOD)
    CP      2
    JR      C, @TXT_MODE
    LD      HL, (GRPACY)
    LD      DE, 8
    OR      A
    SBC     HL, DE
    RET     C                   ; No subir por encima de Y = 0
    LD      (GRPACY), HL
    RET
@TXT_MODE:
    LD      E, CUP
    LD      C, BDOS_CONSOLE_OUTPUT
    LD      B, 0
    JP      GOSWRCH

VDU12:
    JP      CLS

VDU13:
    LD      E, CR
    LD      C, BDOS_CONSOLE_OUTPUT
    JP      GOSWRCH

VDU14:
VDU15:
    RET

; ------------------------------------------------------------------------------
; VDU 16: Borrar ventana gráfica activa (CLG) con el color/acción de fondo BG
; ------------------------------------------------------------------------------
VDU16:
    LD      A, (SCRMOD)
    CP      2
    RET     C                   ; Ignorar en modos de texto (0 y 1)

    ; Preservar COLOR y LOG_OP actuales
    LD      A, (COLOR)
    PUSH    AF
    LD      A, (LOG_OP)
    PUSH    AF

    LD      A, (GCOL_BG_COLOR)
    LD      (COLOR), A
    LD      A, (GCOL_BG_ACTION)
    LD      (LOG_OP), A
    CALL    VDP_CLEAR_VIEWPORT

    POP     AF
    LD      (LOG_OP), A
    POP     AF
    LD      (COLOR), A
    RET

; ------------------------------------------------------------------------------
; VDU 17: Definir color de texto (COLOUR n)
;   n < 128 (bit 7 = 0): cambia solo primer plano (FORCLR)
;   n >= 128 (bit 7 = 1): cambia solo fondo (BAKCLR)
; ------------------------------------------------------------------------------
VDU17:
    LD      A, (VDU_ARGV)
    LD      E, A                ; Guardar byte original en E
    LD      A, (SCRMOD)
    CP      8
    JR      Z, @COLOR_256       ; En SCREEN 8 no se traduce por paleta

    LD      A, E
    AND     0FH                 ; Color lógico (0..15)
    CALL    FIND_PHYSICAL_COLOR
    JR      @APPLY_COLOR

@COLOR_256:
    LD      A, E
    AND     7FH                 ; Quitar bit 7 en modo 256 colores

@APPLY_COLOR:
    BIT     7, E
    JR      NZ, @SET_BG

    ; Bit 7 = 0 -> Actualizar solo primer plano (FORCLR)
    LD      (FORCLR), A
    JR      @UPDATE_VDP_R7

@SET_BG:
    ; Bit 7 = 1 -> Actualizar solo fondo (BAKCLR)
    LD      (BAKCLR), A

@UPDATE_VDP_R7:
    LD      A, (SCRMOD)
    CP      8
    JR      Z, @R7_MODE8

    ; Modos 0..7: R#7 = (FORCLR << 4) | (BAKCLR & 0Fh)
    LD      A, (FORCLR)
    RLCA
    RLCA
    RLCA
    RLCA
    AND     0F0H
    LD      E, A
    LD      A, (BAKCLR)
    AND     0FH
    OR      E
    JP      SET_TEXT_COLORS

@R7_MODE8:
    ; Modo 8: R#7 guarda directamente el color de fondo/borde de 8 bits
    LD      A, (BAKCLR)
    JP      SET_TEXT_COLORS

; ------------------------------------------------------------------------------
; VDU 18: Definir acción lógica y color gráfico (GCOL accion, color)
;   color < 128 (bit 7 = 0): configura primer plano gráfico (FG)
;   color >= 128 (bit 7 = 1): configura fondo gráfico (BG)
; ------------------------------------------------------------------------------
VDU18:
    LD      A, (VDU_ARGV + 0)   ; Byte de color (con bit 7 selector FG/BG)
    LD      E, A
    LD      A, (SCRMOD)
    CP      8
    JR      Z, @COLOR_256       ; En SCREEN 8 (256 colores) no hay paleta indexada

    LD      A, E
    AND     0FH                 ; Color lógico (0..15)
    CALL    FIND_PHYSICAL_COLOR
    JR      @STORE_GCOL

@COLOR_256:
    LD      A, E
    AND     7FH

@STORE_GCOL:
    LD      B, A                ; B = Color físico listo para VDP
    LD      A, (VDU_ARGV + 1)   ; A = Operación lógica nativa VDP (0..4)
    BIT     7, E
    JR      NZ, @SET_BG_GCOL

    ; Primer plano gráfico (FG)
    LD      (GCOL_FG_ACTION), A
    LD      (LOG_OP), A
    LD      A, B
    LD      (GCOL_FG_COLOR), A
    LD      (COLOR), A
    RET

@SET_BG_GCOL:
    ; Fondo gráfico (BG)
    LD      (GCOL_BG_ACTION), A
    LD      A, B
    LD      (GCOL_BG_COLOR), A
    RET

; ------------------------------------------------------------------------------
; VDU 19: Definir paleta de colores (COLOUR l, p / COLOUR l, r, g, b)
;   Formato en VDU_ARGV (orden inverso):
;     +0 = Azul (0..7)
;     +1 = Verde (0..7)
;     +2 = Rojo (0..7)
;     +3 = Modo / color físico (255 = definir RGB directo)
;     +4 = Color lógico (0..15)
; ------------------------------------------------------------------------------
VDU19:
    ; 1. Construir H = 0RRR0BBB y L = 00000GGG
    LD      A, (VDU_ARGV + 0)   ; Azul (0..7)
    AND     07H
    LD      H, A
    LD      A, (VDU_ARGV + 2)   ; Rojo (0..7) -> bits 6..4
    AND     07H
    RLCA
    RLCA
    RLCA
    RLCA
    OR      H
    LD      H, A                ; H = 0RRR0BBB

    LD      A, (VDU_ARGV + 1)   ; Verde (0..7) -> bits 2..0
    AND     07H
    LD      L, A                ; L = 00000GGG

    ; 2. Obtener color físico asociado al color lógico
    LD      A, (VDU_ARGV + 4)   ; Color lógico
    CALL    FIND_PHYSICAL_COLOR ; A = color físico (0..15)
    LD      B, A                ; Guardar color físico en B

    ; 3. Comprobar si es redefinición RGB (modo = 255 / 0FFh)
    LD      A, (VDU_ARGV + 3)
    CP      0FFH
    JR      NZ, @APPLY_ONLY

    ; Actualizar entrada en PALETTE[B * 2]
    LD      A, B
    ADD     A, A                ; Desplazamiento = B * 2
    LD      E, A
    LD      D, 0
    LD      IX, PALETTE
    ADD     IX, DE

    LD      A, B
    RLCA
    RLCA
    RLCA
    RLCA
    AND     0F0H                ; Nibble alto = color físico
    OR      L                   ; Nibble bajo = componente Verde
    LD      (IX + 0), A
    LD      (IX + 1), H         ; Bits Rojo y Azul

    LD      A, B                ; A = registro físico R#16
    LD      E, B                ; E = índice en PALETTE
    JP      SET_PALETTE_ENTRY

@APPLY_ONLY:
    ; Reasignación sin cambiar RGB: aplicar entrada E en registro físico A
    LD      E, A                ; E = índice de paleta solicitado
    LD      A, B                ; A = registro físico R#16
    JP      SET_PALETTE_ENTRY


; ------------------------------------------------------------------------------
; VDU 20: Restaurar colores lógicos, acciones GCOL y paleta física por defecto
; ------------------------------------------------------------------------------
VDU20:
    CALL    RESET_DEFAULT_PALETTE

    ; Restaurar colores gráficos por defecto (FG = blanco, BG = negro, IMP)
    LD      A, (SCRMOD)
    LD      B, 0FH
    CP      8
    JR      NZ, @DEF_G20
    LD      B, 0FFH
@DEF_G20:
    LD      A, B
    LD      (GCOL_FG_COLOR), A
    LD      (COLOR), A
    LD      (FORCLR), A
    XOR     A
    LD      (GCOL_FG_ACTION), A
    LD      (GCOL_BG_COLOR), A
    LD      (GCOL_BG_ACTION), A
    LD      (LOG_OP), A
    LD      (BAKCLR), A

    ; Actualizar R#7 de texto/borde
    LD      A, (SCRMOD)
    CP      8
    JR      Z, @R7_M8_20
    LD      A, 0F0H             ; Blanco sobre negro
    JP      SET_TEXT_COLORS
@R7_M8_20:
    XOR     A
    JP      SET_TEXT_COLORS

VDU21:
    RET

; ------------------------------------------------------------------------------
; VDU 22: Seleccionar modo de pantalla (MODE n) y reiniciar estado gráfico
; ------------------------------------------------------------------------------
VDU22:
    LD      A, (VDU_ARGV)
    LD      HL, 0
    LD      (VDU_GVOX), HL
    LD      (VDU_GVOY), HL
    LD      (VDU_ORG_X), HL     ; Reiniciar origen gráfico (ORIGIN 0, 0)
    LD      (VDU_ORG_Y), HL

    ; Restablecer colores gráficos por defecto (FG = blanco, BG = negro, IMP)
    PUSH    AF
    LD      B, 0FH
    CP      8
    JR      NZ, @DEF_GCOL
    LD      B, 0FFH             ; Blanco en SCREEN 8
@DEF_GCOL:
    LD      A, B
    LD      (GCOL_FG_COLOR), A
    LD      (COLOR), A
    XOR     A
    LD      (GCOL_FG_ACTION), A
    LD      (GCOL_BG_COLOR), A
    LD      (GCOL_BG_ACTION), A
    LD      (LOG_OP), A
    POP     AF

    CP      0
    JR      Z, @MODE_TEXT_1
    CP      1
    JR      Z, @MODE_TEXT_2
    CP      2
    JR      Z, @SET_VIEWPORT_LR
    CP      6
    JR      Z, @SET_VIEWPORT_HR
    CP      7
    JR      Z, @SET_VIEWPORT_HR
    CP      9
    JR      Z, @MODE_GRAP_1

    ; Resolución media por defecto (256 x 212: modos 4, 5, 8)
@SET_VIEWPORT_MR:
    LD      HL, 256
    LD      (VDU_GVXW), HL
    DEC     HL
    LD      (VDU_GVEX), HL
    LD      HL, 212
    LD      (VDU_GVXH), HL
    DEC     HL
    LD      (VDU_GVEY), HL
    JR      @CALL_CHGMOD

    ; Baja resolución vertical (256 x 192: modo 2 / 3)
@SET_VIEWPORT_LR:
    LD      HL, 256
    LD      (VDU_GVXW), HL
    DEC     HL
    LD      (VDU_GVEX), HL
    LD      HL, 192
    LD      (VDU_GVXH), HL
    DEC     HL
    LD      (VDU_GVEY), HL
    JR      @CALL_CHGMOD

    ; Alta resolución horizontal (512 x 212: modos 6 y 7)
@SET_VIEWPORT_HR:
    LD      HL, 512
    LD      (VDU_GVXW), HL
    DEC     HL
    LD      (VDU_GVEX), HL
    LD      HL, 212
    LD      (VDU_GVXH), HL
    DEC     HL
    LD      (VDU_GVEY), HL
    JR      @CALL_CHGMOD

@MODE_TEXT_1:
    LD      HL, LINL40
    LD      (HL), 40
    JR      @CALL_CHGMOD

@MODE_TEXT_2:
    LD      HL, LINL40
    LD      (HL), 80
    XOR     A
    JR      @CALL_CHGMOD

@MODE_GRAP_1:
    AND     00000111B
    LD      HL, LINL40
    LD      (HL), 32

@CALL_CHGMOD:
    LD      IY, (EXPTBL - 1)
    LD      IX, CHGMOD
    JP      CALSLT

VDU23:
    RET

; ------------------------------------------------------------------------------
; VDU 24: Definir ventana gráfica (VDU 24, left; bottom; right; top;)
;   Orden inverso en VDU_ARGV:
;     +7/+6 = left (x1), +5/+4 = bottom (y1), +3/+2 = right (x2), +1/+0 = top (y2)
; ------------------------------------------------------------------------------
VDU24:
    ; 1. Convertir esquina inferior-izquierda (x1, y1) a coordenadas de pantalla
    LD      A, (VDU_ARGV + 6)
    LD      D, A
    LD      A, (VDU_ARGV + 7)
    LD      E, A                ; DE = x1 (left)
    LD      A, (VDU_ARGV + 4)
    LD      H, A
    LD      A, (VDU_ARGV + 5)
    LD      L, A                ; HL = y1 (bottom)
    CALL    LOGICAL_TO_SCREEN
    LD      (WIN_X1), DE        ; X izquierda
    LD      (WIN_Y1), HL        ; Y inferior (mayor valor en MSX)

    ; 2. Convertir esquina superior-derecha (x2, y2) a coordenadas de pantalla
    LD      A, (VDU_ARGV + 2)
    LD      D, A
    LD      A, (VDU_ARGV + 3)
    LD      E, A                ; DE = x2 (right)
    LD      A, (VDU_ARGV + 0)
    LD      H, A
    LD      A, (VDU_ARGV + 1)
    LD      L, A                ; HL = y2 (top)
    CALL    LOGICAL_TO_SCREEN
    LD      (WIN_X2), DE        ; X derecha
    LD      (WIN_Y2), HL        ; Y superior (menor valor en MSX)

    ; 3. Validar que la ventana no esté invertida (X1 <= X2 y Y2 <= Y1)
    LD      HL, (WIN_X2)
    LD      DE, (WIN_X1)
    CALL    CMP_SIGNED_HL_DE
    RET     C                   ; X2 < X1 -> ventana inválida

    LD      HL, (WIN_Y1)
    LD      DE, (WIN_Y2)
    CALL    CMP_SIGNED_HL_DE
    RET     C                   ; Y1 < Y2 -> ventana inválida

    ; 4. Recortar a los límites físicos de pantalla [0..GVXW-1, 0..GVXH-1]
    LD      HL, (WIN_X1)
    CALL    CLAMP_SCREEN_X
    LD      (WIN_X1), HL

    LD      HL, (WIN_X2)
    CALL    CLAMP_SCREEN_X
    LD      (WIN_X2), HL

    LD      HL, (WIN_Y2)
    CALL    CLAMP_SCREEN_Y
    LD      (WIN_Y2), HL

    LD      HL, (WIN_Y1)
    CALL    CLAMP_SCREEN_Y
    LD      (WIN_Y1), HL

    ; 5. Aplicar nueva ventana gráfica activa
    LD      HL, (WIN_X1)
    LD      (VDU_GVOX), HL
    LD      HL, (WIN_X2)
    LD      (VDU_GVEX), HL
    LD      HL, (WIN_Y2)
    LD      (VDU_GVOY), HL
    LD      HL, (WIN_Y1)
    LD      (VDU_GVEY), HL
    RET

; ------------------------------------------------------------------------------
; LOGICAL_TO_SCREEN: Escala (DE, HL), suma ORIGIN e invierte Y contra pantalla
; Entrada:  DE = X lógica, HL = Y lógica
; Salida:   DE = X pantalla, HL = Y pantalla
; ------------------------------------------------------------------------------
LOGICAL_TO_SCREEN:
    CALL    SCALE_GRAPHIC_POS
    EX      DE, HL
    LD      BC, (VDU_ORG_X)
    ADD     HL, BC
    EX      DE, HL              ; DE = X_escalada + VDU_ORG_X
    LD      BC, (VDU_ORG_Y)
    ADD     HL, BC              ; HL = Y_escalada + VDU_ORG_Y
    LD      BC, (VDU_GVXH)
    DEC     BC                  ; BC = Alto físico - 1 (211 o 191)
    OR      A
    SBC     HL, BC
    JP      CPL_HL              ; HL = (GVXH - 1) - (Y_escalada + VDU_ORG_Y)

; ------------------------------------------------------------------------------
; CLAMP_SCREEN_X / CLAMP_SCREEN_Y: Recorta HL al rango físico de pantalla
; ------------------------------------------------------------------------------
CLAMP_SCREEN_X:
    BIT     7, H
    JR      Z, @CHK_MAX_SX
    LD      HL, 0
    RET
@CHK_MAX_SX:
    LD      DE, (VDU_GVXW)
    DEC     DE
    CALL    CMP_SIGNED_HL_DE
    RET     C
    RET     Z
    EX      DE, HL
    RET

CLAMP_SCREEN_Y:
    BIT     7, H
    JR      Z, @CHK_MAX_SY
    LD      HL, 0
    RET
@CHK_MAX_SY:
    LD      DE, (VDU_GVXH)
    DEC     DE
    CALL    CMP_SIGNED_HL_DE
    RET     C
    RET     Z
    EX      DE, HL
    RET


; ==============================================================================
; VDU 25: DESPACHADOR GRAFICO PLOT k, x, y (ESPECIFICACION BBC MICRO)
; ==============================================================================

; ------------------------------------------------------------------------------
; SELECT_PLOT_STYLE: Configura COLOR y LOG_OP según los bits 0..1 de k (1..3)
; Entrada:  A = 1 (Primer plano FG), 2 (Inverso XOR), 3 (Fondo BG)
; Destruye: AF
; ------------------------------------------------------------------------------
SELECT_PLOT_STYLE:
    CP      1
    JR      Z, @USE_FG
    CP      2
    JR      Z, @USE_INVERSE

    ; Acción 3: Color y operación lógica de fondo gráfico (BG)
    LD      A, (GCOL_BG_COLOR)
    LD      (COLOR), A
    LD      A, (GCOL_BG_ACTION)
    LD      (LOG_OP), A
    RET

@USE_FG:
    ; Acción 1: Color y operación lógica de primer plano gráfico (FG)
    LD      A, (GCOL_FG_COLOR)
    LD      (COLOR), A
    LD      A, (GCOL_FG_ACTION)
    LD      (LOG_OP), A
    RET

@USE_INVERSE:
    ; Acción 2: Inversión lógica del píxel existente (XOR con máscara de color)
    LD      A, VDP_LOGOP_XOR
    LD      (LOG_OP), A
    LD      A, (SCRMOD)
    CP      8
    JR      Z, @INV_MODE8
    LD      A, 0FH
    LD      (COLOR), A
    RET
@INV_MODE8:
    LD      A, 0FFH
    LD      (COLOR), A
    RET

; ------------------------------------------------------------------------------
; VDU 25: Punto de entrada principal para todos los comandos PLOT
; ------------------------------------------------------------------------------
VDU25:
    ; 1. Extraer coordenadas lógicas X (DE) e Y (HL) y escalarlas a pantalla
    LD      A, (VDU_ARGV + 0)
    LD      H, A
    LD      A, (VDU_ARGV + 1)
    LD      L, A                ; HL = Coordenada Y lógica
    LD      A, (VDU_ARGV + 2)
    LD      D, A
    LD      A, (VDU_ARGV + 3)
    LD      E, A                ; DE = Coordenada X lógica
    CALL    SCALE_GRAPHIC_POS   ; DE = X escalada, HL = Y escalada

    ; 2. Transformar coordenadas absolutas o relativas (invirtiendo eje Y)
    LD      A, (VDU_ARGV + 4)   ; A = Código de operación PLOT (k)
    CP      129                 ; POINT(x,y) desde msx.asm es siempre absoluto
    JR      Z, @PLOT_ABSOLUTE
    BIT     2, A
    JR      NZ, @PLOT_ABSOLUTE

    ; Coordenadas relativas respecto al último punto gráfico (GRPACX, GRPACY)
    CALL    CPL_HL              ; En pantalla MSX el eje Y crece hacia abajo
    LD      BC, (GRPACY)
    ADD     HL, BC
    EX      DE, HL
    LD      BC, (GRPACX)
    ADD     HL, BC
    EX      DE, HL
    JR      @COORDS_READY

@PLOT_ABSOLUTE:
    ; Aplicar desplazamiento del origen gráfico e invertir Y contra pantalla física
    EX      DE, HL
    LD      BC, (VDU_ORG_X)
    ADD     HL, BC
    EX      DE, HL              ; DE = X_escalada + VDU_ORG_X
    LD      BC, (VDU_ORG_Y)
    ADD     HL, BC              ; HL = Y_escalada + VDU_ORG_Y
    LD      BC, (VDU_GVXH)
    DEC     BC                  ; BC = Alto físico - 1 (independiente de VDU 24)
    OR      A                   ; Limpiar Carry antes de SBC
    SBC     HL, BC
    CALL    CPL_HL              ; HL = (GVXH - 1) - (Y_escalada + VDU_ORG_Y)

@COORDS_READY:
    LD      (PLOT_CUR_X), DE
    LD      (PLOT_CUR_Y), HL

    ; 3. Caso especial POINT(x,y) (código 129 desde msx.asm): lee sin mover cursor
    LD      A, (VDU_ARGV + 4)
    CP      129
    JR      NZ, @CHECK_ACTION
    LD      (END_X), DE
    LD      (END_Y), HL
    JP      VDP_READ_POINT      ; Devuelve el color del píxel en A

@CHECK_ACTION:
    ; 4. Bits 0..1 = 0 siempre es MOVE (solo actualiza historial de cursor)
    AND     03H
    JR      Z, @UPDATE_CURSOR

    ; 5. Configurar COLOR y LOG_OP según acción (1=FG, 2=Inverso, 3=BG)
    CALL    SELECT_PLOT_STYLE

    ; 6. Despachar por tabla de saltos según el grupo (k >> 3)
    LD      A, (VDU_ARGV + 4)
    RRCA
    RRCA
    RRCA
    AND     1FH                 ; Grupo 0..31
    ADD     A, A                ; Desplazamiento en tabla de words (x2)
    LD      E, A
    LD      D, 0
    LD      HL, PLOT_GROUP_TABLE
    ADD     HL, DE
    LD      E, (HL)
    INC     HL
    LD      D, (HL)
    EX      DE, HL              ; HL = dirección del manejador de grupo

    ; Apilar @UPDATE_CURSOR como dirección de retorno tras dibujar
    LD      BC, @UPDATE_CURSOR
    PUSH    BC
    JP      (HL)

@UPDATE_CURSOR:
    ; Actualizar historial de 2 puntos gráficos (estándar BBC Micro):
    ;   (GXPOSH, GYPOSH) <- (GRPACX, GRPACY) <- (PLOT_CUR_X, PLOT_CUR_Y)
    LD      HL, (GRPACX)
    LD      (GXPOSH), HL
    LD      HL, (GRPACY)
    LD      (GYPOSH), HL
    LD      HL, (PLOT_CUR_X)
    LD      (GRPACX), HL
    LD      HL, (PLOT_CUR_Y)
    LD      (GRPACY), HL
    RET


; ==============================================================================
; MANEJADORES DE GRUPO PARA VDU 25 (INVOCADOS DESDE PLOT_GROUP_TABLE)
; ==============================================================================

PLOT_GRP_NOP:
    RET

; --- Grupos 0..7 (0..63): Trazado de línea recortada ---
PLOT_GRP_LINE:
    LD      HL, (GRPACX)
    LD      (START_X), HL
    LD      HL, (GRPACY)
    LD      (START_Y), HL
    LD      HL, (PLOT_CUR_X)
    LD      (END_X), HL
    LD      HL, (PLOT_CUR_Y)
    LD      (END_Y), HL
    JP      VDP_DRAW_LINE

; --- Grupo 8 (64..71): Punto individual ---
PLOT_GRP_POINT:
    LD      HL, (PLOT_CUR_X)
    LD      (END_X), HL
    LD      HL, (PLOT_CUR_Y)
    LD      (END_Y), HL
    JP      VDP_PLOT_POINT

; --- Grupo 9 (72..79): Relleno horizontal hasta no-fondo ---
PLOT_GRP_HLINE:
    LD      HL, (PLOT_CUR_X)
    LD      (START_X), HL
    LD      HL, (PLOT_CUR_Y)
    LD      (START_Y), HL
    JP      VDP_FILL_HLINE

; --- Grupo 10 (80..87): Triángulo relleno (P0=GXPOSH, P1=GRPACX, P2=Actual) ---
PLOT_GRP_TRI_FILL:
    CALL    LOAD_TRIANGLE_VERTICES
    JP      VDP_FILL_TRIANGLE

; --- Grupo 26 (208..215): Extensión MSX - Triángulo hueco con clipping ---
PLOT_GRP_TRI_OUTLINE:
    CALL    LOAD_TRIANGLE_VERTICES
    JP      VDP_OUTLINE_TRIANGLE

; Helper común para cargar los 3 vértices del triángulo
LOAD_TRIANGLE_VERTICES:
    LD      HL, (GXPOSH)
    LD      (P0_X), HL
    LD      HL, (GYPOSH)
    LD      (P0_Y), HL
    LD      HL, (GRPACX)
    LD      (P1_X), HL
    LD      HL, (GRPACY)
    LD      (P1_Y), HL
    LD      HL, (PLOT_CUR_X)
    LD      (P2_X), HL
    LD      HL, (PLOT_CUR_Y)
    LD      (P2_Y), HL
    RET

; --- Grupo 12 (96..103): Rectángulo relleno ---
PLOT_GRP_RECT_FILL:
    LD      HL, (GRPACX)
    LD      (START_X), HL
    LD      HL, (GRPACY)
    LD      (START_Y), HL
    LD      HL, (PLOT_CUR_X)
    LD      (END_X), HL
    LD      HL, (PLOT_CUR_Y)
    LD      (END_Y), HL
    JP      VDP_FILL_RECT



; --- Grupo 14 (112..119): Paralelogramo relleno (P0, P1, P2 y P3=P0+P2-P1) ---
PLOT_GRP_PARA_FILL:
    ; Calcular P3_X = P0_X + P2_X - P1_X y guardar en pila
    LD      HL, (GXPOSH)
    LD      DE, (PLOT_CUR_X)
    ADD     HL, DE
    LD      DE, (GRPACX)
    OR      A
    SBC     HL, DE
    PUSH    HL                  ; Apilar P3_X

    ; Calcular P3_Y = P0_Y + P2_Y - P1_Y y guardar en pila
    LD      HL, (GYPOSH)
    LD      DE, (PLOT_CUR_Y)
    ADD     HL, DE
    LD      DE, (GRPACY)
    OR      A
    SBC     HL, DE
    PUSH    HL                  ; Apilar P3_Y

    ; Triángulo 1: (P0, P1, P2)
    CALL    LOAD_TRIANGLE_VERTICES
    CALL    VDP_FILL_TRIANGLE

    ; Triángulo 2: (P0, P2, P3)
    LD      HL, (GXPOSH)
    LD      (P0_X), HL
    LD      HL, (GYPOSH)
    LD      (P0_Y), HL
    LD      HL, (PLOT_CUR_X)
    LD      (P1_X), HL
    LD      HL, (PLOT_CUR_Y)
    LD      (P1_Y), HL
    POP     HL                  ; P3_Y
    LD      (P2_Y), HL
    POP     HL                  ; P3_X
    LD      (P2_X), HL
    JP      VDP_FILL_TRIANGLE

; --- Grupo 23 (184..191): Copia/Movimiento de bloque VRAM (LMMM) ---
;   Bits 0..1: 1 (185/189) = Mover bloque, 3 (187/191) = Copiar bloque
PLOT_GRP_BLOCK:
    CALL    LOAD_TRIANGLE_VERTICES
    CALL    VDP_COPY_BLOCK

    ; Si es COPY (bit 1 = 1: 187/191), terminar aquí
    LD      A, (VDU_ARGV + 4)
    BIT     1, A
    RET     NZ

    ; Si es MOVE (185/189), borrar rectángulo origen con color de fondo BG
    LD      A, (GCOL_BG_COLOR)
    LD      (COLOR), A
    LD      A, (GCOL_BG_ACTION)
    LD      (LOG_OP), A
    LD      HL, (GXPOSH)
    LD      (START_X), HL
    LD      HL, (GYPOSH)
    LD      (START_Y), HL
    LD      HL, (GRPACX)
    LD      (END_X), HL
    LD      HL, (GRPACY)
    LD      (END_Y), HL
    JP      VDP_FILL_RECT

; --- Grupo 18 (144..151): Círculo hueco (centro = GRPACX/Y, borde = PLOT_CUR) ---
PLOT_GRP_CIRC_OUTLINE:
    CALL    SETUP_CIRCLE_PARAMS
    JP      VDP_OUTLINE_ELLIPSE

; --- Grupo 19 (152..159): Círculo relleno (centro = GRPACX/Y, borde = PLOT_CUR) ---
PLOT_GRP_CIRC_FILL:
    CALL    SETUP_CIRCLE_PARAMS
    JP      VDP_FILL_ELLIPSE

; Calcula centro y semiejes del círculo con corrección de aspecto 2:1 en 512 px
SETUP_CIRCLE_PARAMS:
    LD      HL, (GRPACX)
    LD      (ELP_CX), HL
    LD      HL, (GRPACY)
    LD      (ELP_CY), HL

    ; dx = |PLOT_CUR_X - GRPACX|
    LD      HL, (PLOT_CUR_X)
    LD      DE, (GRPACX)
    OR      A
    SBC     HL, DE
    BIT     7, H
    CALL    NZ, CPL_HL

    ; En modos de 512 px (bit 1 de VDU_GVXW+1 == 1), normalizar dx /= 2
    LD      A, (VDU_GVXW + 1)
    BIT     1, A
    JR      Z, @DX_NORM_OK
    SRL     H
    RR      L
@DX_NORM_OK:
    ; dx_norm^2 -> HL:DE
    EX      DE, HL
    LD      B, D
    LD      C, E
    CALL    MUL_U16_U16
    PUSH    HL                  ; Guardar dx^2 alto
    PUSH    DE                  ; Guardar dx^2 bajo

    ; dy = |PLOT_CUR_Y - GRPACY|
    LD      HL, (PLOT_CUR_Y)
    LD      DE, (GRPACY)
    OR      A
    SBC     HL, DE
    BIT     7, H
    CALL    NZ, CPL_HL

    ; dy^2 -> HL:DE
    EX      DE, HL
    LD      B, D
    LD      C, E
    CALL    MUL_U16_U16

    ; Sumar dx^2 + dy^2 en HL:DE
    POP     BC                  ; dx^2 bajo
    EX      DE, HL
    ADD     HL, BC              ; HL = suma baja, Carry -> alto
    EX      DE, HL              ; DE = suma baja
    POP     BC                  ; dx^2 alto
    ADC     HL, BC              ; HL = suma alta

    ; R = isqrt(dx_norm^2 + dy^2) en BC
    CALL    ISQRT_U32
    LD      (ELP_RY), BC
    LD      H, B
    LD      L, C

    ; En modos de 512 px, RX = 2 * R para mantener círculo redondo en pantalla
    LD      A, (VDU_GVXW + 1)
    BIT     1, A
    JR      Z, @STORE_RX
    ADD     HL, HL
@STORE_RX:
    LD      (ELP_RX), HL
    RET

; --- Grupo 24 (192..199): Elipse hueca (P0=centro, P1=eje X, P2=eje Y) ---
PLOT_GRP_ELP_OUTLINE:
    CALL    SETUP_ELLIPSE_PARAMS
    JP      VDP_OUTLINE_ELLIPSE

; --- Grupo 25 (200..207): Elipse rellena (P0=centro, P1=eje X, P2=eje Y) ---
PLOT_GRP_ELP_FILL:
    CALL    SETUP_ELLIPSE_PARAMS
    JP      VDP_FILL_ELLIPSE

SETUP_ELLIPSE_PARAMS:
    LD      HL, (GXPOSH)
    LD      (ELP_CX), HL
    LD      HL, (GYPOSH)
    LD      (ELP_CY), HL

    ; RX = |GRPACX - GXPOSH|
    LD      HL, (GRPACX)
    LD      DE, (GXPOSH)
    OR      A
    SBC     HL, DE
    BIT     7, H
    CALL    NZ, CPL_HL
    LD      (ELP_RX), HL

    ; RY = |PLOT_CUR_Y - GYPOSH|
    LD      HL, (PLOT_CUR_Y)
    LD      DE, (GYPOSH)
    OR      A
    SBC     HL, DE
    BIT     7, H
    CALL    NZ, CPL_HL
    LD      (ELP_RY), HL
    RET

; --- Grupo 27 (216..223): Extensión MSX - Rectángulo hueco con clipping ---
PLOT_GRP_RECT_OUTLINE:
    LD      HL, (GRPACX)
    LD      (P0_X), HL
    LD      HL, (GRPACY)
    LD      (P0_Y), HL
    LD      HL, (PLOT_CUR_X)
    LD      (P1_X), HL
    LD      HL, (PLOT_CUR_Y)
    LD      (P1_Y), HL
    JP      VDP_OUTLINE_RECT


; ==============================================================================
; RESTO DE COMANDOS VDU (26..31, 127) Y SALIDA DE CARACTERES
; ==============================================================================

; ------------------------------------------------------------------------------
; VDU 26: Restaurar ventana gráfica, origen y cursor gráfico por defecto
; ------------------------------------------------------------------------------
VDU26:
    LD      HL, 0
    LD      (VDU_GVOX), HL
    LD      (VDU_GVOY), HL
    LD      (VDU_ORG_X), HL
    LD      (VDU_ORG_Y), HL
    LD      (GRPACX), HL
    LD      (GXPOSH), HL

    LD      HL, (VDU_GVXW)
    DEC     HL
    LD      (VDU_GVEX), HL

    LD      HL, (VDU_GVXH)
    DEC     HL
    LD      (VDU_GVEY), HL
    LD      (GRPACY), HL        ; Cursor gráfico en (0, 0) lógico
    LD      (GYPOSH), HL
    RET

VDU27:
VDU28:
    RET

; ------------------------------------------------------------------------------
; VDU 29: Establecer origen de coordenadas gráficas (ORIGIN x, y)
; ------------------------------------------------------------------------------
VDU29:
    LD      A, (VDU_ARGV + 0)
    LD      H, A
    LD      A, (VDU_ARGV + 1)
    LD      L, A                ; HL = Y lógica
    LD      A, (VDU_ARGV + 2)
    LD      D, A
    LD      A, (VDU_ARGV + 3)
    LD      E, A                ; DE = X lógica
    CALL    SCALE_GRAPHIC_POS   ; DE = X escalada, HL = Y escalada
    LD      (VDU_ORG_X), DE
    LD      (VDU_ORG_Y), HL
    RET

VDU30:
    RET

; ------------------------------------------------------------------------------
; VDU 31: Posicionar cursor de texto en columna y fila (PRINT TAB(x, y))
; ------------------------------------------------------------------------------
VDU31:
    LD      A, (VDU_ARGV + 0)
    LD      H, 0
    LD      L, A                ; HL = Fila (Y)
    LD      A, (VDU_ARGV + 1)
    LD      D, 0
    LD      E, A                ; DE = Columna (X)
    JP      PCSR

VDU127:
    RET


; ==============================================================================
; SALIDA DE CARACTERES EN MODO TEXTO Y GRAFICO
; ==============================================================================

; ------------------------------------------------------------------------------
; GOSWRCH: Envía el carácter en E a la pantalla de texto (BDOS) o gráfica (BIOS)
; ------------------------------------------------------------------------------
GOSWRCH:
    LD      A, E
    EX      AF, AF'
    LD      A, (SCRMOD)
    CP      2
    JR      C, @TEXT_MODE

    EX      AF, AF'
    LD      IX, GRPPRT
    LD      IY, (EXPTBL - 1)
    CALL    CALSLT
    LD      A, (GRPACY)
    CP      208
    CALL    NC, VSCROLL
    RET

@TEXT_MODE:
    EX      AF, AF'
    LD      E, A
    JP      CPM
