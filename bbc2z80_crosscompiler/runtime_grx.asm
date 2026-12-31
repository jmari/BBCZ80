; ==============================================================================
; runtime_grx.asm - Primitivas graficas BBC BASIC via GRX.LIB (EXTBIO ID 150)
; Incluido automaticamente por bbc2z80.py v0.3 cuando REQ_GRX = 1.
; Todas las rutinas pasan por RT_VDU_BYTE (preserva BC, DE, HL, IX, IY; A ret).
; ==============================================================================

; RT_VDU_WORD: envia palabra de 16 bits en HL (L primero, luego H)
RT_VDU_WORD:
    LD      A, L
    CALL    RT_VDU_BYTE
    LD      A, H
    JP      RT_VDU_BYTE

; RT_VDU_ZERO9: envia 9 bytes a cero (operador '|' de VDU en BBC BASIC)
RT_VDU_ZERO9:
    LD      B, 9
RT_VZ9_LP:
    XOR     A
    CALL    RT_VDU_BYTE
    DJNZ    RT_VZ9_LP
    RET

; RT_CLG: borra ventana grafica activa (VDU 16)
RT_CLG:
    LD      A, 16
    JP      RT_VDU_BYTE

; RT_ORIGIN: DE = x, HL = y -> VDU 29, x;, y;
RT_ORIGIN:
    LD      A, 29
    CALL    RT_VDU_BYTE
    LD      A, E
    CALL    RT_VDU_BYTE
    LD      A, D
    CALL    RT_VDU_BYTE
    LD      A, L
    CALL    RT_VDU_BYTE
    LD      A, H
    JP      RT_VDU_BYTE

; RT_GCOL: E = accion (0..4), L = color (0..127 FG, 128..255 BG) -> VDU 18, a, c
RT_GCOL:
    LD      A, 18
    CALL    RT_VDU_BYTE
    LD      A, E
    CALL    RT_VDU_BYTE
    LD      A, L
    JP      RT_VDU_BYTE

; RT_COLOUR1: L = color de texto (0..127 FG, 128..255 BG) -> VDU 17, n
RT_COLOUR1:
    LD      A, 17
    CALL    RT_VDU_BYTE
    LD      A, L
    JP      RT_VDU_BYTE

; RT_COLOUR2: E = logico, L = fisico -> VDU 19, l, p, 0, 0, 0
RT_COLOUR2:
    LD      A, 19
    CALL    RT_VDU_BYTE
    LD      A, E
    CALL    RT_VDU_BYTE
    LD      A, L
    CALL    RT_VDU_BYTE
    XOR     A
    CALL    RT_VDU_BYTE
    XOR     A
    CALL    RT_VDU_BYTE
    XOR     A
    JP      RT_VDU_BYTE

; RT_COLOUR4: RT_SCRAP+0..+3 = l, r, g, b (0..7 en MSX2) -> VDU 19, l, 255, r, g, b
RT_COLOUR4:
    LD      A, 19
    CALL    RT_VDU_BYTE
    LD      A, (RT_SCRAP + 0)
    CALL    RT_VDU_BYTE
    LD      A, 0FFh                 ; 255 = definicion RGB directa en GRX.LIB v2.6
    CALL    RT_VDU_BYTE
    LD      A, (RT_SCRAP + 1)
    CALL    RT_VDU_BYTE
    LD      A, (RT_SCRAP + 2)
    CALL    RT_VDU_BYTE
    LD      A, (RT_SCRAP + 3)
    JP      RT_VDU_BYTE

; RT_TAB_XY: E = columna, L = fila -> VDU 31, x, y
RT_TAB_XY:
    LD      A, 31
    CALL    RT_VDU_BYTE
    LD      A, E
    CALL    RT_VDU_BYTE
    LD      A, L
    JP      RT_VDU_BYTE

; RT_TAB_X: HL = columna -> CR + avanzar L columnas con VDU 9
RT_TAB_X:
    LD      A, 13
    CALL    RT_VDU_BYTE
    LD      A, L
    OR      A
    RET     Z
    LD      B, A
RT_TX_LP:
    LD      A, 9
    CALL    RT_VDU_BYTE
    DJNZ    RT_TX_LP
    RET

; RT_PLOT: A = codigo k, DE = x, HL = y -> VDU 25, k, x;, y; (retorna A de VDU)
RT_PLOT:
    PUSH    AF
    LD      A, 25
    CALL    RT_VDU_BYTE
    POP     AF
    CALL    RT_VDU_BYTE
    LD      A, E
    CALL    RT_VDU_BYTE
    LD      A, D
    CALL    RT_VDU_BYTE
    LD      A, L
    CALL    RT_VDU_BYTE
    LD      A, H
    JP      RT_VDU_BYTE

; RT_POINT: DE = x, HL = y -> HL = color del pixel (0..254) o -1 (0FFFFh) si fuera
RT_POINT:
    LD      A, 129                  ; VDU 25, 129 = POINT(x,y) en GRX.LIB
    CALL    RT_PLOT
    LD      L, A
    ADD     A, 1
    SBC     A, A                    ; FFh -> Carry=1 -> H=FFh (-1); 0..254 -> H=0
    LD      H, A
    RET

; RT_LINE: RT_SCRAP+0..+7 = x1, y1, x2, y2 -> PLOT 4, x1, y1 + PLOT 5, x2, y2
RT_LINE:
    LD      DE, (RT_SCRAP + 0)
    LD      HL, (RT_SCRAP + 2)
    LD      A, 4
    CALL    RT_PLOT
    LD      DE, (RT_SCRAP + 4)
    LD      HL, (RT_SCRAP + 6)
    LD      A, 5
    JP      RT_PLOT

; RT_CIRCLE: A = 145 (hueco) o 153 (relleno), RT_SCRAP+0..+5 = x, y, r
RT_CIRCLE:
    PUSH    AF
    LD      DE, (RT_SCRAP + 0)
    LD      HL, (RT_SCRAP + 2)
    LD      A, 4
    CALL    RT_PLOT
    LD      DE, (RT_SCRAP + 4)
    LD      HL, 0
    POP     AF
    JP      RT_PLOT

; RT_ELLIPSE: A = 193 (hueca) o 201 (rellena), RT_SCRAP+0..+7 = x, y, a, b
RT_ELLIPSE:
    PUSH    AF
    LD      DE, (RT_SCRAP + 0)
    LD      HL, (RT_SCRAP + 2)
    LD      A, 4
    CALL    RT_PLOT
    LD      DE, (RT_SCRAP + 4)
    LD      HL, 0
    XOR     A                       ; PLOT 0 = MOVE BY a, 0
    CALL    RT_PLOT
    LD      HL, (RT_SCRAP + 4)
    CALL    RT_NEG_HL               ; HL = -a
    EX      DE, HL                  ; DE = -a
    LD      HL, (RT_SCRAP + 6)      ; HL = b
    POP     AF
    JP      RT_PLOT

; RT_RECT: A = 217 (hueco con clipping GRX.LIB) o 97 (relleno), RT_SCRAP+0..+7 = x, y, w, h
RT_RECT:
    PUSH    AF
    LD      DE, (RT_SCRAP + 0)
    LD      HL, (RT_SCRAP + 2)
    LD      A, 4
    CALL    RT_PLOT
    LD      DE, (RT_SCRAP + 4)
    LD      HL, (RT_SCRAP + 6)
    POP     AF
    JP      RT_PLOT

; RT_RECT_TO: A = 191 (copiar) o 189 (mover), RT_SCRAP+0..+11 = x, y, w, h, nx, ny
RT_RECT_TO:
    PUSH    AF
    LD      DE, (RT_SCRAP + 0)
    LD      HL, (RT_SCRAP + 2)
    LD      A, 4
    CALL    RT_PLOT
    LD      DE, (RT_SCRAP + 4)
    LD      HL, (RT_SCRAP + 6)
    XOR     A                       ; PLOT 0 = MOVE BY w, h
    CALL    RT_PLOT
    LD      DE, (RT_SCRAP + 8)
    LD      HL, (RT_SCRAP + 10)
    POP     AF
    JP      RT_PLOT
