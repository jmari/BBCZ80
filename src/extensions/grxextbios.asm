; ==============================================================================
; TITULO:   CONTROLADOR EXTBIO PARA DRIVER GRAFICO BBC VDU (MSX-DOS 2)
; AUTOR:    COPYRIGHT (C) J.MARI-AGUIRRE 2025-2042
; VERSION:  2.5
; ==============================================================================

    EXTERN  VDU_CMD_W

KFUNC               EQU 0F87FH      ; Área de trabajo BASIC para devolver nombre

    ORG     4000H

START_OF_DEVICE_HANDLER:
    JR      EXEC_VDU_FUNCTION       ; +0: Salto al despachador EXTBIO
DEVICE_ID:
    DEFB    150                     ; +2: Identificador de dispositivo EXTBIO
DEVICE_NAME:
    DEFM    "BBC VDU Driver", 0     ; < 16 bytes
DEVICE_VERSION:
    DEFW    0025H                   ; Versión 2.5

EXEC_VDU_FUNCTION:
    PUSH    AF
    LD      A, E
    CP      1
    JR      Z, FUNC_VDU_OUT
    CP      0
    JR      Z, FUNC_PRESENCE

NO_FN:
    POP     AF                      ; Restaurar AF si la función no existe
    RET

COPY_STR:
    LD      A, (HL)
    LDI                             ; Copia (HL)->(DE), HL++, DE++, BC--
    OR      A                       ; ¿Byte nulo terminador?
    JR      NZ, COPY_STR
    RET

; ------------------------------------------------------------------------------
; Función 0: Comprobación de presencia del driver
; ------------------------------------------------------------------------------
FUNC_PRESENCE:
    POP     AF                      ; Limpiar pila
    LD      HL, DEVICE_NAME
    LD      DE, KFUNC
    CALL    COPY_STR
    LD      A, (DEVICE_ID)
    LD      BC, (DEVICE_VERSION)
    RET

; ------------------------------------------------------------------------------
; Función 1: Enviar byte (L) a la máquina de estados VDU
; Nota: Se descarta el AF apilado (INC SP x2) para preservar el valor devuelto
;       en A por VDU_CMD_W (usado por POINT(x,y)).
; ------------------------------------------------------------------------------
FUNC_VDU_OUT:
    LD      E, L                    ; L = carácter o parámetro VDU
    CALL    VDU_CMD_W
    INC     SP                      ; Descartar AF inicial sin alterar A
    INC     SP
    RET

END_OF_DEVICE_HANDLER:
