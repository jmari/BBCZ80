; ==============================================================================
; TITULO:   RUTINAS DE DIBUJO Y PRIMITIVAS VDP PARA MSX2
; AUTOR:    COPYRIGHT (C) J.MARI
; VERSION:  1.4 (Bloque A - Clipping en PSET/FILL_RECT + VDP_CLEAR_VIEWPORT)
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

; --- Símbolos públicos: Variables de Viewport, Origen y Paleta ---
    PUBLIC  VDU_GVOX
    PUBLIC  VDU_GVOY
    PUBLIC  VDU_GVXW
    PUBLIC  VDU_GVXH
    PUBLIC  VDU_GVEX
    PUBLIC  VDU_GVEY
    PUBLIC  VDU_ORG_X
    PUBLIC  VDU_ORG_Y
    PUBLIC  PALETTE

; --- Símbolos públicos: Primitivas de dibujo y control VDP ---
    PUBLIC  VDP_EXEC_GENERIC_CMD
    PUBLIC  VDP_PLOT_POINT
    PUBLIC  VDP_READ_POINT
    PUBLIC  VDP_DRAW_LINE
    PUBLIC  VDP_FILL_RECT
    PUBLIC  VDP_OUTLINE_RECT
    PUBLIC  VDP_FILL_TRIANGLE
    PUBLIC  VDP_OUTLINE_TRIANGLE
    PUBLIC  VDP_FILL_HLINE
    PUBLIC  VDP_CLEAR_VIEWPORT
    PUBLIC  SET_PALETTE_ENTRY
    PUBLIC  SET_TEXT_COLORS
    PUBLIC  FIND_PHYSICAL_COLOR
    PUBLIC  FIND_LOGICAL_COLOR
    PUBLIC  READ_VDP_STATUS
    PUBLIC  WAIT_VDP_READY

; --- Símbolos públicos: Escalado, cursor, pantalla y utilidades ---
    PUBLIC  SCALE_TEXT_POS
    PUBLIC  SCALE_GRAPHIC_POS
    PUBLIC  PCSR
    PUBLIC  VSCROLL
    PUBLIC  CLS
    PUBLIC  CPL_HL
    PUBLIC  CMP_SIGNED_HL_DE

; --- Símbolos externos ---
    EXTERN  FPP                 ; Rutinas matemáticas en punto flotante (math.asm)
    ; Nota: Se mantienen en minúsculas por sensibilidad de mayúsculas en luttables.asm
    EXTERN  lut_scale_256
    EXTERN  lut_scale_192
    EXTERN  lut_scale_212

; ==============================================================================
; CONSTANTES DE PUERTOS Y COMANDOS DEL VDP (V9938 / V9958)
; ==============================================================================
VDP_DATA_PORT       EQU 98H
VDP_CTRL_PORT       EQU 99H
VDP_PALETTE_PORT    EQU 9AH
VDP_INDR_PORT       EQU 9BH

VDP_CMD_POINT       EQU 01000000B   ; 40H - Leer color de un píxel
VDP_CMD_PSET        EQU 01010000B   ; 50H - Dibujar un píxel con operación lógica
VDP_CMD_SRCH        EQU 01100000B   ; 60H - Buscar píxel de borde horizontalmente
VDP_CMD_LINE        EQU 01110000B   ; 70H - Dibujar línea con operación lógica
VDP_CMD_LMMV        EQU 10000000B   ; 80H - Relleno rectangular con operación lógica

; ==============================================================================
; VARIABLES Y RUTINAS DE LA BIOS MSX
; ==============================================================================
LINL40              EQU 0F3AEH      ; Ancho actual en modo texto de 40/80 columnas
FORCLR              EQU 0F3E9H      ; Color de primer plano
BAKCLR              EQU 0F3EAH      ; Color de fondo
BDRCLR              EQU 0F3EBH      ; Color del borde
SCRMOD              EQU 0FCAFH      ; Modo de pantalla actual
MAXROW              EQU 0FCB0H      ; Máximo de filas en modo texto
MAXCOL              EQU 0FCB1H      ; Máximo de columnas en modo texto
GXPOSH              EQU 0FCB3H      ; Posición X previa del cursor gráfico (2 bytes)
GYPOSH              EQU 0FCB5H      ; Posición Y previa del cursor gráfico (2 bytes)
CSRXTP              EQU 0FCB5H      ; Posición X del cursor de texto
CSRYTP              EQU 0FCB6H      ; Posición Y del cursor de texto
GRPACX              EQU 0FCB7H      ; Acumulador gráfico X (2 bytes)
GRPACY              EQU 0FCB9H      ; Acumulador gráfico Y (2 bytes)
EXPTBL              EQU 0FCC1H      ; Slot de la ROM BIOS principal

CALSLT              EQU 001CH       ; Llamada inter-slot (IX = dir, IY = slot)
CLS_BIOS            EQU 00C3H       ; Borrado de pantalla por BIOS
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
VDU_TVOX:           DEFB 00H
VDU_TVOY:           DEFB 00H
VDU_TVXW:           DEFB 00H
VDU_TVXH:           DEFB 00H

; --- Copia de la paleta en RAM (Byte 0: LLLLGGGG, Byte 1: 0RRR0BBB) ---
PALETTE:
    DEFB 00000000B, 00000000B
    DEFB 00010010B, 00000000B
    DEFB 00100000B, 00000011B
    DEFB 00110010B, 00000011B
    DEFB 01000000B, 00011000B
    DEFB 01010010B, 00011000B
    DEFB 01100000B, 00011011B
    DEFB 01110010B, 00011011B
    DEFB 10000010B, 00100111B
    DEFB 10010111B, 00000000B
    DEFB 10100000B, 00000111B
    DEFB 10110111B, 00000111B
    DEFB 11000000B, 00111000B
    DEFB 11010111B, 00111000B
    DEFB 11100000B, 00111111B
    DEFB 11110111B, 00111111B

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

; --- Variables internas de rasterizado de triángulos ---
SCAN_X0:            DEFW 0
SCAN_Y0:            DEFW 0
SCAN_X1:            DEFW 0
SCAN_Y1:            DEFW 0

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

    ; En comandos de bloque (LMMV), NX y NY no se intercambian ni pueden ser 0
    LD      HL, (MAJ)
    LD      A, H
    OR      L
    JR      NZ, @NX_OK
    INC     HL
    LD      (MAJ), HL
@NX_OK:
    LD      HL, (MIN)
    LD      A, H
    OR      L
    JR      NZ, @SEND_DRAW_REGS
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
    ; DI AÑADIDO EN REVISION
    LD      A, 36
    OUT     (VDP_CTRL_PORT), A
    LD      A, 128 + 17
    ; EI AÑADIDO EN REVISION
    OUT     (VDP_CTRL_PORT), A  ; R#17 := 36 (autoincremento desde DX)
    LD      C, VDP_INDR_PORT
    LD      HL, (START_X)
    LD      DE, (START_Y)
    OUT     (C), L              ; R#36: DX bajo
    OUT     (C), H              ; R#37: DX alto
    OUT     (C), E              ; R#38: DY bajo
    OUT     (C), D              ; R#39: DY alto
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
    RET

@EXEC_SEARCH:
    CALL    WAIT_VDP_READY
    LD      A, (LINE_FLAGS)
    SET     1, A                ; Bit EQ = 1 (detener al encontrar color distinto)
    LD      (LINE_FLAGS), A
    ; DI AÑADIDO EN REVISION
    LD      A, 32
    OUT     (VDP_CTRL_PORT), A
    LD      A, 128 + 17
    ; EI AÑADIDO EN REVISION
    OUT     (VDP_CTRL_PORT), A  ; R#17 := 32 (SX, SY)
    LD      C, VDP_INDR_PORT
    LD      HL, (START_X)
    LD      DE, (START_Y)
    OUT     (C), L              ; R#32: SX bajo
    OUT     (C), H              ; R#33: SX alto
    OUT     (C), E              ; R#34: SY bajo
    OUT     (C), D              ; R#35: SY alto
    ; DI AÑADIDO EN REVISION
    LD      A, 44
    OUT     (VDP_CTRL_PORT), A
    LD      A, 128 + 17
    ; EI AÑADIDO EN REVISION
    OUT     (VDP_CTRL_PORT), A  ; R#17 := 44 (CLR, ARG, CMD)
    LD      A, (COLOR)
    OUT     (C), A              ; R#44: Color de referencia
    LD      A, (LINE_FLAGS)
    OUT     (C), A              ; R#45: Dirección y condición EQ
    LD      A, (LOG_OP)
    LD      B, A
    LD      A, (VDP_CMD)
    OR      B
    OUT     (C), A              ; R#46: Comando SRCH
    RET

; ------------------------------------------------------------------------------
; VDP_PLOT_POINT: Dibuja un píxel en (END_X, END_Y) recortado al viewport activo
; Destruye: AF, BC, DE, HL
; ------------------------------------------------------------------------------
VDP_PLOT_POINT:
    ; Comprobar clipping contra [VDU_GVOX..VDU_GVEX] y [VDU_GVOY..VDU_GVEY]
    LD      HL, (END_X)
    LD      DE, (VDU_GVOX)
    CALL    CMP_SIGNED_HL_DE
    RET     C                   ; END_X < VDU_GVOX
    EX      DE, HL              ; DE = END_X
    LD      HL, (VDU_GVEX)
    CALL    CMP_SIGNED_HL_DE
    RET     C                   ; VDU_GVEX < END_X

    LD      HL, (END_Y)
    LD      DE, (VDU_GVOY)
    CALL    CMP_SIGNED_HL_DE
    RET     C                   ; END_Y < VDU_GVOY
    EX      DE, HL              ; DE = END_Y
    LD      HL, (VDU_GVEY)
    CALL    CMP_SIGNED_HL_DE
    RET     C                   ; VDU_GVEY < END_Y

    CALL    WAIT_VDP_READY
    ; DI AÑADIDO EN REVISION
    LD      A, 36
    OUT     (VDP_CTRL_PORT), A
    LD      A, 128 + 17
    ; EI AÑADIDO EN REVISION
    OUT     (VDP_CTRL_PORT), A  ; R#17 := 36
    LD      C, VDP_INDR_PORT
    LD      HL, (END_X)
    LD      DE, (END_Y)
    OUT     (C), L              ; R#36: DX bajo
    OUT     (C), H              ; R#37: DX alto
    OUT     (C), E              ; R#38: DY bajo
    OUT     (C), D              ; R#39: DY alto
    LD      A, (COLOR)
    DI
    OUT     (VDP_CTRL_PORT), A
    LD      A, 128 + 44
    EI
    OUT     (VDP_CTRL_PORT), A  ; R#44 := Color
    LD      A, (LOG_OP)
    OR      VDP_CMD_PSET
    DI
    OUT     (VDP_CTRL_PORT), A
    LD      A, 128 + 46
    EI
    OUT     (VDP_CTRL_PORT), A  ; R#46 := PSET + LOG_OP
    RET

; ------------------------------------------------------------------------------
; VDP_CLEAR_VIEWPORT: Rellena exactamente el viewport activo [GVOX..GVEX, GVOY..GVEY]
; con COLOR y LOG_OP usando LMMV inclusivo (usado por VDU 16 / CLG).
; Destruye: AF, BC, DE, HL
; ------------------------------------------------------------------------------
VDP_CLEAR_VIEWPORT:
    CALL    WAIT_VDP_READY
    LD      A, 36
    OUT     (VDP_CTRL_PORT), A
    LD      A, 128 + 17
    OUT     (VDP_CTRL_PORT), A  ; R#17 := 36

    LD      C, VDP_INDR_PORT
    LD      HL, (VDU_GVOX)
    LD      DE, (VDU_GVOY)
    OUT     (C), L              ; R#36: DX bajo
    OUT     (C), H              ; R#37: DX alto
    OUT     (C), E              ; R#38: DY bajo
    OUT     (C), D              ; R#39: DY alto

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
    RET

; ------------------------------------------------------------------------------
; VDP_READ_POINT: Obtiene el color del píxel situado en (END_X, END_Y)
; Salida:   A = Color devuelto por el VDP (S#7)
; Destruye: AF, AF', C, DE, HL
; ------------------------------------------------------------------------------
VDP_READ_POINT:
    CALL    WAIT_VDP_READY

    ; 1. Apuntar R#17 a R#32 (Source X)
    LD      A, 32
    DI
    OUT     (VDP_CTRL_PORT), A
    LD      A, 128 + 17
    EI
    OUT     (VDP_CTRL_PORT), A

    ; 2. Enviar coordenadas SX y SY por el puerto indirecto
    LD      C, VDP_INDR_PORT
    LD      HL, (END_X)
    LD      DE, (END_Y)
    OUT     (C), L              ; R#32: SX bajo
    OUT     (C), H              ; R#33: SX alto
    OUT     (C), E              ; R#34: SY bajo
    OUT     (C), D              ; R#35: SY alto

    ; 3. Lanzar el comando POINT en R#46
    LD      A, VDP_CMD_POINT
    DI
    OUT     (VDP_CTRL_PORT), A
    LD      A, 128 + 46
    EI
    OUT     (VDP_CTRL_PORT), A

    ; 4. Esperar finalización y leer el color resultante en S#7
    CALL    WAIT_VDP_READY
    LD      A, 7
    JP      READ_VDP_STATUS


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
; VDP_FILL_HLINE: Rellena una línea horizontal desde (START_X, START_Y)
; buscando bordes distintos al color de fondo a izquierda y derecha.
; ------------------------------------------------------------------------------
VDP_FILL_HLINE:
    ; Comprobar que el punto semilla está dentro del viewport activo
    LD      HL, (START_X)
    LD      DE, (VDU_GVOX)
    CALL    CMP_SIGNED_HL_DE
    RET     C                   ; X < VDU_GVOX -> fuera
    LD      DE, (VDU_GVEX)
    INC     DE
    CALL    CMP_SIGNED_HL_DE
    RET     NC                  ; X > VDU_GVEX -> fuera

    LD      HL, (START_Y)
    LD      DE, (VDU_GVOY)
    CALL    CMP_SIGNED_HL_DE
    RET     C                   ; Y < VDU_GVOY -> fuera
    LD      DE, (VDU_GVEY)
    INC     DE
    CALL    CMP_SIGNED_HL_DE
    RET     NC                  ; Y > VDU_GVEY -> fuera

    LD      A, VDP_CMD_SRCH
    LD      (VDP_CMD), A
    LD      HL, 0
    LD      (END_X), HL         ; Buscar hacia el borde izquierdo (0)
    LD      HL, (START_Y)
    INC     HL
    LD      (END_Y), HL         ; Alto de 1 línea preparado para el relleno final

    LD      A, (COLOR)          ; Preservar color de dibujo actual
    PUSH    AF
    LD      A, (BAKCLR)         ; Buscar transición respecto al color de fondo
    LD      (COLOR), A

    ; 1. Búsqueda hacia la izquierda
    CALL    VDP_EXEC_GENERIC_CMD
    CALL    WAIT_VDP_READY
    LD      A, 2
    CALL    READ_VDP_STATUS     ; Comprobar bit 4 (BD: borde detectado) en S#2
    BIT     4, A
    JR      Z, @LEFT_NO_BORDER
    LD      A, 8
    CALL    READ_VDP_STATUS
    LD      L, A
    LD      A, 9
    CALL    READ_VDP_STATUS
    AND     00000001B
    LD      H, A
    JR      @LEFT_DONE
@LEFT_NO_BORDER:
    LD      HL, (VDU_GVOX)      ; Sin borde: extender hasta el límite izquierdo
@LEFT_DONE:
    PUSH    HL                  ; Guardar límite izquierdo encontrado

    ; 2. Búsqueda hacia la derecha
    LD      BC, (VDU_GVXW)
    DEC     BC
    LD      (END_X), BC
    CALL    VDP_EXEC_GENERIC_CMD
    CALL    WAIT_VDP_READY
    LD      A, 2
    CALL    READ_VDP_STATUS     ; Comprobar bit 4 (BD: borde detectado) en S#2
    BIT     4, A
    JR      Z, @RIGHT_NO_BORDER
    LD      A, 8
    CALL    READ_VDP_STATUS
    LD      E, A
    LD      A, 9
    CALL    READ_VDP_STATUS
    AND     00000001B
    LD      D, A
    JR      @RIGHT_DONE
@RIGHT_NO_BORDER:
    LD      DE, (VDU_GVEX)      ; Sin borde: extender hasta el límite derecho
@RIGHT_DONE:
    POP     HL                  ; Recuperar límite izquierdo en HL
    POP     AF                  ; Restaurar color de dibujo original
    LD      (COLOR), A

    ; 3. Si ambos extremos coinciden no hay tramo que rellenar
    LD      A, H
    XOR     D
    JR      NZ, @DRAW_SPAN
    LD      A, L
    XOR     E
    RET     Z

@DRAW_SPAN:
    LD      (START_X), HL
    LD      (END_X), DE
    JP      VDP_FILL_RECT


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

    LD      HL, (EDGE_LONG + 0)
    LD      (SCAN_X0), HL
    LD      HL, (EDGE_ACTIVE + 0)
    LD      (SCAN_X1), HL

    ; Comprobar clipping vertical (VDU_GVOY <= Y <= VDU_GVEY)
    LD      HL, (SCAN_Y0)
    LD      DE, (VDU_GVOY)
    CALL    CMP_SIGNED_HL_DE
    JR      C, @NEXT_LINE       ; Por encima del viewport

    LD      DE, (VDU_GVEY)
    INC     DE
    CALL    CMP_SIGNED_HL_DE
    JR      NC, @NEXT_LINE      ; Por debajo del viewport

    INC     HL
    LD      (SCAN_Y1), HL

    ; Preparar tramo horizontal recortado y enviarlo al VDP
    LD      HL, (SCAN_X0)
    LD      (START_X), HL
    LD      HL, (SCAN_Y0)
    LD      (START_Y), HL
    LD      HL, (SCAN_X1)
    LD      (END_X), HL
    LD      HL, (SCAN_Y1)
    LD      (END_Y), HL

    CALL    CLIP_HORIZONTAL
    LD      HL, (START_X)
    LD      DE, (END_X)
    CALL    CMP_SIGNED_HL_DE
    JR      Z, @NEXT_LINE       ; Ancho nulo tras recortar

    CALL    VDP_FILL_RECT

@NEXT_LINE:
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
    JP      NZ, @LOOP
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
    ADD     A, L                ; Columna * 3
    SLA     A                   ; Columna * 6 (Carry contiene el bit 8 si >= 256)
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
    BIT     2, C                ; Distinguir alto 212 (bit 2 = 1) vs 192 (bit 2 = 0)
    JR      Z, @HEIGHT_192
    LD      DE, lut_scale_212
    JR      @DO_SCALE_Y
@HEIGHT_192:
    LD      DE, lut_scale_192
@DO_SCALE_Y:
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
; CALC_SCALE_GRAPHIC_POS: Escalado exacto mediante multiplicación/división FPP
; Usado automáticamente cuando las coordenadas exceden el rango de las LUT.
; ------------------------------------------------------------------------------
CALC_SCALE_GRAPHIC_POS:
    PUSH    BC
    PUSH    HL

    ; Escalar eje X: (X * VDU_GVXW) / 1280
    LD      HL, (VDU_GVXW)
    BIT     7, D
    JR      NZ, @DE_IS_NEGATIVE
    EXX
    LD      DE, 0000H
    JR      @DE_READY
@DE_IS_NEGATIVE:
    EXX
    LD      DE, 0FFFFH
@DE_READY:
    LD      HL, 0000H
    LD      BC, 0
    LD      A, 10               ; FPP: Multiplicación entera
    CALL    FPP

    EXX
    LD      DE, 1280
    EXX
    LD      DE, 0
    LD      BC, 0
    LD      A, 1                ; FPP: División entera
    CALL    FPP
    EXX
    LD      D, H
    LD      E, L

    ; Escalar eje Y: (Y * VDU_GVXH) / 1060
    POP     HL
    PUSH    DE
    LD      DE, (VDU_GVXH)
    BIT     7, H
    JR      NZ, @HL_IS_NEGATIVE
    EXX
    LD      HL, 0000H
    JR      @HL_READY
@HL_IS_NEGATIVE:
    EXX
    LD      HL, 0FFFFH
@HL_READY:
    LD      DE, 0
    LD      A, 10               ; FPP: Multiplicación entera
    CALL    FPP

    EXX
    LD      DE, 1060            ; Múltiplo de 5 coherente con la escala de 212 líneas
    EXX
    LD      DE, 0
    LD      BC, 0
    LD      A, 1                ; FPP: División entera
    CALL    FPP
    EXX
    POP     DE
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
