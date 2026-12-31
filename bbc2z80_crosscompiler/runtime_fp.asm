; ==============================================================================
; runtime_fp.asm - Enlace entre bbc2z80.py v0.2 y math.asm (FPP 40-bit R.T.Russell)
; Incluido automaticamente solo cuando REQ_FLOAT = 1.
; Invariante: toda expresion flotante devuelve 40 bits en HLH'L'C.
; ==============================================================================

; RT_FP_LOAD: IX = dir 5 bytes -> HLH'L'C
RT_FP_LOAD:
    LD      C, (IX + 4)
    EXX
    LD      L, (IX + 0)
    LD      H, (IX + 1)
    EXX
    LD      L, (IX + 2)
    LD      H, (IX + 3)
    RET

; RT_FP_STORE: guarda HLH'L'C en (IX+0..4)
RT_FP_STORE:
    LD      (IX + 4), C
    EXX
    LD      (IX + 0), L
    LD      (IX + 1), H
    EXX
    LD      (IX + 2), L
    LD      (IX + 3), H
    RET

; RT_FP_PUSH: apila HLH'L'C (6 bytes) en la pila Z80 preservando direccion retorno
RT_FP_PUSH:
    POP     IX
    PUSH    BC
    PUSH    HL
    EXX
    PUSH    HL
    EXX
    JP      (IX)

; RT_FP_POP_DE: desapila 6 bytes en DED'E'B (segundo operando FPP)
RT_FP_POP_DE:
    POP     IX
    EXX
    POP     DE
    EXX
    POP     DE
    LD      A, C
    POP     BC
    LD      B, C
    LD      C, A
    JP      (IX)

; RT_FP_POP_HL: desapila 6 bytes en HLH'L'C
RT_FP_POP_HL:
    POP     IX
    EXX
    POP     HL
    EXX
    POP     HL
    POP     BC
    JP      (IX)

; RT_INT_TO_FP: convierte entero 16 bits con signo en HL -> 40-bit float en HLH'L'C
RT_INT_TO_FP:
    LD      A, H
    RLA
    SBC     A, A                    ; extension de signo (00h o FFh)
    PUSH    HL
    EXX
    POP     HL                      ; H'L' = 16 bits bajos
    EXX
    LD      H, A                    ; HL = 16 bits altos (sign-extended)
    LD      L, A
    LD      C, 0                    ; C = 0 -> marcador de entero 32 bits
    LD      A, 39                   ; FPP SFLOAT
    JP      FPP

; RT_FP_TO_INT: trunca 40-bit float HLH'L'C hacia 0 -> entero 16 bits en HL
RT_FP_TO_INT:
    LD      A, 38                   ; FPP SFIX
    CALL    FPP
    EXX
    PUSH    HL
    EXX
    POP     HL
    RET

; RT_FP_FLOOR: INT(x) de BBC BASIC (floor hacia -inf) -> entero 16 bits en HL
RT_FP_FLOOR:
    LD      A, 23                   ; FPP INT
    CALL    FPP
    EXX
    PUSH    HL
    EXX
    POP     HL
    RET

; RT_FP_SGN: SGN(x) -> entero 16 bits (-1, 0, +1) en HL
RT_FP_SGN:
    LD      A, 28                   ; FPP SGN
    CALL    FPP
    EXX
    PUSH    HL
    EXX
    POP     HL
    RET

; RT_FP_NEG: niega HLH'L'C (invierte bit 7 de H si C <> 0)
RT_FP_NEG:
    LD      A, C
    OR      A
    RET     Z
    LD      A, H
    XOR     80h
    LD      H, A
    RET

; RT_FP_BIN: izq en pila (RT_FP_PUSH), der en HLH'L'C, A = opcode FPP (0..15)
; Coloca izq en HLH'L'C y der en DED'E'B y llama FPP -> resultado en HLH'L'C
RT_FP_BIN:
    LD      (RT_FP_OP), A
    ; Copiar der (HLH'L'C) a DED'E'B
    LD      B, C
    LD      D, H
    LD      E, L
    EXX
    LD      D, H
    LD      E, L
    EXX
    ; Recuperar izq de la pila (saltando ret addr en SP+0..+1)
    POP     IX                      ; ret addr
    EXX
    POP     HL
    EXX
    POP     HL
    LD      A, B
    POP     BC
    LD      B, A                    ; B = exp der, C = exp izq
    PUSH    IX                      ; restaurar ret addr
    LD      A, (RT_FP_OP)
    JP      FPP

; RT_FP_CMP: igual que RT_FP_BIN con opcode comparacion (5..9, 12) -> HL = FFFFh / 0000h
RT_FP_CMP:
    LD      (RT_FP_OP), A
    ; Copiar der (HLH'L'C) a DED'E'B
    LD      B, C
    LD      D, H
    LD      E, L
    EXX
    LD      D, H
    LD      E, L
    EXX
    ; Recuperar izq de la pila (ret addr esta en SP+0..+1)
    POP     IX
    EXX
    POP     HL
    EXX
    POP     HL
    LD      A, B
    POP     BC
    LD      B, A
    PUSH    IX
    LD      A, (RT_FP_OP)
    CALL    FPP
    EXX
    PUSH    HL
    EXX
    POP     HL
    RET

; RT_FP_TO_BUF: formatea HLH'L'C en RT_FP_SBUF con NUL final -> HL = RT_FP_SBUF
RT_FP_TO_BUF:
    LD      DE, RT_FP_SBUF
    LD      IX, RT_FP_FMT
    LD      A, 37                   ; FPP STR
    CALL    FPP
    XOR     A
    LD      (DE), A                 ; FPP STR no escribe NUL final
    LD      HL, RT_FP_SBUF
    RET

; RT_FP_PRINT: formatea HLH'L'C e imprime por consola/VDU
RT_FP_PRINT:
    CALL    RT_FP_TO_BUF
    JP      RT_PRINT_STR

; RT_FP_VAL: HL = ptr cadena ASCII -> 40-bit float normalizado en HLH'L'C
; Soporta decimal/cientifico via FPP VAL y hexadecimal (&XXXX) sin depender de runtime_str
RT_FP_VAL:
    PUSH    HL
RT_FPV_SP:
    LD      A, (HL)
    CP      ' '
    JR      NZ, RT_FPV_CHK
    INC     HL
    JR      RT_FPV_SP
RT_FPV_CHK:
    LD      B, 0                    ; B = 1 si signo negativo
    CP      '-'
    JR      NZ, RT_FPV_PL
    LD      B, 1
    INC     HL
    LD      A, (HL)
    JR      RT_FPV_HX
RT_FPV_PL:
    CP      '+'
    JR      NZ, RT_FPV_HX
    INC     HL
    LD      A, (HL)
RT_FPV_HX:
    CP      '&'
    JR      NZ, RT_FPV_DEC
    ; Parsear hexadecimal &XXXX a entero 16-bit con signo y convertir a float
    POP     DE                      ; descartar ptr original
    INC     HL
    EX      DE, HL                  ; DE = puntero al primer digito hex
    LD      HL, 0
RT_FPV_HLP:
    LD      A, (DE)
    CP      '0'
    JR      C, RT_FPV_HDN
    CP      '9' + 1
    JR      C, RT_FPV_HDG
    AND     0DFh
    CP      'A'
    JR      C, RT_FPV_HDN
    CP      'F' + 1
    JR      NC, RT_FPV_HDN
    SUB     7
RT_FPV_HDG:
    SUB     '0'
    ADD     HL, HL
    ADD     HL, HL
    ADD     HL, HL
    ADD     HL, HL
    OR      L
    LD      L, A
    INC     DE
    JR      RT_FPV_HLP
RT_FPV_HDN:
    DEC     B
    CALL    Z, RT_NEG_HL
    JP      RT_INT_TO_FP
RT_FPV_DEC:
    POP     IX                      ; IX = ptr original a la cadena
    LD      A, 36                   ; FPP VAL
    CALL    FPP
    LD      A, 39                   ; FPP SFLOAT (asegurar formato float)
    JP      FPP

; RT_READ_FLT: IX = dir 5 bytes destino -> lee DATA (tag 0=int16, 2=flt_ptr)
RT_READ_FLT:
    PUSH    IX
    CALL    RT_DATA_NEXT            ; A = tag, HL = val/ptr
    CP      2
    JR      Z, RT_RF_PTR
    ; tag = 0 (entero 16 bits): convertir a float
    CALL    RT_INT_TO_FP
    POP     IX
    JP      RT_FP_STORE
RT_RF_PTR:
    PUSH    HL
    POP     IX                      ; IX = ptr a constante 5B
    CALL    RT_FP_LOAD
    POP     IX
    JP      RT_FP_STORE

RT_FP_OP:           DEFB 0
RT_FP_FMT:          DEFB 10, 9, 0, 0
RT_FP_SBUF:         DEFS 24, 0
