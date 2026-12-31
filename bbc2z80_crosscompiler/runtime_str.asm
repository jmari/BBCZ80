; ==============================================================================
; runtime_str.asm - Modulo de cadenas ($) para bbc2z80.py v0.7
; Incluido automaticamente solo cuando REQ_STR = 1.
; Cadenas terminadas en NUL (00h) en buffers fijos de STR_SIZE bytes.
; ==============================================================================

; RT_STR_ALLOC: devuelve HL apuntando al siguiente slot temporal (0..7)
RT_STR_ALLOC:
    PUSH    DE
    LD      A, (RT_STR_IDX)
    INC     A
    AND     07h
    LD      (RT_STR_IDX), A
    LD      HL, RT_STR_POOL
    OR      A
    JR      Z, RT_SA_DONE
    LD      DE, STR_SIZE
RT_SA_LP:
    ADD     HL, DE
    DEC     A
    JR      NZ, RT_SA_LP
RT_SA_DONE:
    POP     DE
    RET

; RT_STR_CPY: copia cadena NUL-terminada de HL -> DE (max STR_SIZE-1 chars)
RT_STR_CPY:
    LD      B, STR_SIZE - 1
RT_SC_LP:
    LD      A, (HL)
    LD      (DE), A
    OR      A
    RET     Z
    INC     HL
    INC     DE
    DJNZ    RT_SC_LP
    XOR     A
    LD      (DE), A
    RET

; RT_STR_LEN: HL = cadena -> HL = longitud (0..STR_SIZE-1)
RT_STR_LEN:
    LD      BC, 0
RT_SL_LP:
    LD      A, (HL)
    OR      A
    JR      Z, RT_SL_END
    INC     HL
    INC     BC
    JR      RT_SL_LP
RT_SL_END:
    LD      H, B
    LD      L, C
    RET

; RT_STR_ASC: HL = cadena -> HL = ASCII del primer byte (0 si vacia)
RT_STR_ASC:
    LD      L, (HL)
    LD      H, 0
    RET

; RT_STR_CHR: HL = codigo ASCII -> HL = cadena temporal de 1 caracter
RT_STR_CHR:
    PUSH    HL                      ; preservar byte ASCII (RT_STR_ALLOC modifica A)
    CALL    RT_STR_ALLOC
    POP     DE
    LD      (HL), E
    INC     HL
    LD      (HL), 0
    DEC     HL
    RET

; RT_STR_CAT: DE = izq, HL = der -> HL = nueva cadena temporal izq + der
RT_STR_CAT:
    PUSH    HL                      ; guardar der
    PUSH    DE                      ; guardar izq
    CALL    RT_STR_ALLOC            ; HL = dst
    LD      (RT_STMP_PTR), HL
    EX      DE, HL                  ; DE = dst
    POP     HL                      ; HL = izq
    LD      B, STR_SIZE - 1
RT_CAT_L1:
    LD      A, (HL)
    OR      A
    JR      Z, RT_CAT_S2
    LD      (DE), A
    INC     HL
    INC     DE
    DJNZ    RT_CAT_L1
    POP     HL                      ; descartar der (buffer lleno)
    JR      RT_CAT_TERM
RT_CAT_S2:
    POP     HL                      ; HL = der
RT_CAT_L2:
    LD      A, (HL)
    OR      A
    JR      Z, RT_CAT_TERM
    LD      (DE), A
    INC     HL
    INC     DE
    DJNZ    RT_CAT_L2
RT_CAT_TERM:
    XOR     A
    LD      (DE), A
    LD      HL, (RT_STMP_PTR)
    RET

; RT_STR_CMP_RAW: compara DE (izq) con HL (der) -> Z si igual, C si izq < der
RT_STR_CMP_RAW:
    LD      A, (DE)
    CP      (HL)
    RET     NZ
    OR      A
    RET     Z
    INC     DE
    INC     HL
    JR      RT_STR_CMP_RAW

RT_STR_EQ:
    CALL    RT_STR_CMP_RAW
    LD      HL, 0FFFFh
    RET     Z
    INC     HL
    RET

RT_STR_NE:
    CALL    RT_STR_CMP_RAW
    LD      HL, 0FFFFh
    RET     NZ
    INC     HL
    RET

RT_STR_LT:
    CALL    RT_STR_CMP_RAW
    LD      HL, 0FFFFh
    RET     C
    INC     HL
    RET

RT_STR_GE:
    CALL    RT_STR_CMP_RAW
    LD      HL, 0FFFFh
    RET     NC
    INC     HL
    RET

RT_STR_GT:
    EX      DE, HL
    JR      RT_STR_LT

RT_STR_LE:
    EX      DE, HL
    JR      RT_STR_GE

; RT_STR_LEFT: DE = src, HL = n -> HL = temp string con min(n, len) chars
RT_STR_LEFT:
    BIT     7, H
    JR      Z, RT_SLF_POS
    LD      HL, 0
RT_SLF_POS:
    LD      A, H
    OR      A
    JR      Z, RT_SLF_OK
    LD      L, STR_SIZE - 1
RT_SLF_OK:
    LD      A, L
    CP      STR_SIZE
    JR      C, RT_SLF_CP
    LD      A, STR_SIZE - 1
RT_SLF_CP:
    LD      B, A
    CALL    RT_STR_ALLOC            ; HL = dst
    PUSH    HL
    EX      DE, HL                  ; HL = src, DE = dst
    LD      A, B
    OR      A
    JR      Z, RT_SLF_Z
RT_SLF_LP:
    LD      A, (HL)
    OR      A
    JR      Z, RT_SLF_Z
    LD      (DE), A
    INC     HL
    INC     DE
    DJNZ    RT_SLF_LP
RT_SLF_Z:
    XOR     A
    LD      (DE), A
    POP     HL
    RET

; RT_STR_RIGHT: DE = src, HL = n -> HL = temp string con ultimos n chars
RT_STR_RIGHT:
    PUSH    DE                      ; guardar src
    PUSH    HL                      ; guardar n
    EX      DE, HL
    CALL    RT_STR_LEN              ; HL = len
    POP     DE                      ; DE = n
    BIT     7, D
    JR      Z, RT_SRG_POS
    LD      DE, 0
RT_SRG_POS:
    OR      A
    SBC     HL, DE                  ; HL = len - n
    JR      NC, RT_SRG_OFF
    LD      HL, 0                   ; si n >= len, offset = 0
RT_SRG_OFF:
    POP     DE                      ; DE = src
    ADD     HL, DE                  ; HL = src + offset
    PUSH    HL
    CALL    RT_STR_ALLOC            ; HL = dst
    EX      DE, HL                  ; DE = dst
    POP     HL                      ; HL = src + offset
    PUSH    DE
    CALL    RT_STR_CPY
    POP     HL
    RET

; RT_STR_MID: DE = src, BC = start (1-based), HL = count -> HL = temp string
RT_STR_MID:
    ; Ajustar start <= 1 -> 1; count <= 0 -> vacia
    BIT     7, B
    JR      NZ, RT_SM_S1
    LD      A, B
    OR      C
    JR      NZ, RT_SM_SOK
RT_SM_S1:
    LD      BC, 1
RT_SM_SOK:
    DEC     BC                      ; convertir a 0-based
    BIT     7, H
    JR      Z, RT_SM_CPOS
    LD      HL, 0
RT_SM_CPOS:
    PUSH    HL                      ; guardar count
    ; Avanzar DE exactamente BC bytes sin pasar del NUL
    EX      DE, HL                  ; HL = src
RT_SM_ADV:
    LD      A, B
    OR      C
    JR      Z, RT_SM_COPY
    LD      A, (HL)
    OR      A
    JR      Z, RT_SM_COPY
    INC     HL
    DEC     BC
    JR      RT_SM_ADV
RT_SM_COPY:
    EX      DE, HL                  ; DE = src + start
    POP     HL                      ; HL = count
    JP      RT_STR_LEFT

; RT_STR_INSTR: DE = haystack, HL = needle, BC = start (1-based) -> HL = pos (1-based) o 0
RT_STR_INSTR:
    PUSH    HL                      ; guardar needle
    BIT     7, B
    JR      NZ, RT_SI_S1
    LD      A, B
    OR      C
    JR      NZ, RT_SI_SOK
RT_SI_S1:
    LD      BC, 1
RT_SI_SOK:
    ; Avanzar DE hasta posicion BC (1-based)
    LD      HL, 1                   ; posicion actual (1-based)
RT_SI_SKIP:
    OR      A
    PUSH    HL
    SBC     HL, BC
    POP     HL
    JR      NC, RT_SI_MAIN
    LD      A, (DE)
    OR      A
    JR      Z, RT_SI_NOTF
    INC     DE
    INC     HL
    JR      RT_SI_SKIP
RT_SI_MAIN:
    ; DE = ptr actual en haystack, HL = indice 1-based, (SP) = needle
    POP     BC                      ; BC = needle
    ; Si needle vacia, devolver pos actual
    LD      A, (BC)
    OR      A
    RET     Z
RT_SI_OUTER:
    LD      A, (DE)
    OR      A
    JR      Z, RT_SI_ZERO
    PUSH    DE
    PUSH    BC
    PUSH    HL
    LD      H, B
    LD      L, C                    ; HL = needle
RT_SI_INNER:
    LD      A, (HL)
    OR      A
    JR      Z, RT_SI_MATCH
    LD      A, (DE)
    CP      (HL)
    JR      NZ, RT_SI_NOM
    INC     DE
    INC     HL
    JR      RT_SI_INNER
RT_SI_MATCH:
    POP     HL                      ; devolver indice 1-based
    POP     BC
    POP     DE
    RET
RT_SI_NOM:
    POP     HL
    POP     BC
    POP     DE
    INC     DE
    INC     HL
    JR      RT_SI_OUTER
RT_SI_NOTF:
    POP     BC
RT_SI_ZERO:
    LD      HL, 0
    RET

; RT_STR_REP: DE = src, HL = count -> HL = temp string repetida count veces (STRING$)
RT_STR_REP:
    BIT     7, H
    JR      Z, RT_SRP_POS
    LD      HL, 0
RT_SRP_POS:
    LD      C, L                    ; C = repeticiones (0..255)
    LD      A, H
    OR      A
    JR      Z, RT_SRP_OK
    LD      C, STR_SIZE - 1
RT_SRP_OK:
    CALL    RT_STR_ALLOC            ; HL = dst
    LD      (RT_STMP_PTR), HL
    LD      B, STR_SIZE - 1
    LD      A, C
    OR      A
    JR      Z, RT_SRP_END
RT_SRP_OUT:
    PUSH    DE                      ; guardar src inicio
RT_SRP_IN:
    LD      A, (DE)
    OR      A
    JR      Z, RT_SRP_NX
    LD      (HL), A
    INC     HL
    INC     DE
    DJNZ    RT_SRP_IN
    POP     DE
    JR      RT_SRP_END
RT_SRP_NX:
    POP     DE
    DEC     C
    JR      NZ, RT_SRP_OUT
RT_SRP_END:
    LD      (HL), 0
    LD      HL, (RT_STMP_PTR)
    RET

; RT_STR_INT: HL = entero 16 bits con signo -> HL = cadena decimal temporal
RT_STR_INT:
    PUSH    HL
    CALL    RT_STR_ALLOC            ; HL = dst
    LD      (RT_STMP_PTR), HL
    EX      DE, HL                  ; DE = dst
    POP     HL                      ; HL = valor
    BIT     7, H
    JR      Z, RT_STI_POS
    LD      A, '-'
    LD      (DE), A
    INC     DE
    CALL    RT_NEG_HL
RT_STI_POS:
    EX      DE, HL
    LD      (RT_STMP_DST), HL
    EX      DE, HL
    LD      C, 0
    LD      DE, 10000
    CALL    RT_STI_DIG
    LD      DE, 1000
    CALL    RT_STI_DIG
    LD      DE, 100
    CALL    RT_STI_DIG
    LD      DE, 10
    CALL    RT_STI_DIG
    LD      A, L
    ADD     A, '0'
    LD      HL, (RT_STMP_DST)
    LD      (HL), A
    INC     HL
    LD      (HL), 0
    LD      HL, (RT_STMP_PTR)
    RET

RT_STI_DIG:
    XOR     A
RT_STID_LP:
    OR      A
    SBC     HL, DE
    JR      C, RT_STID_DN
    INC     A
    JR      RT_STID_LP
RT_STID_DN:
    ADD     HL, DE
    OR      A
    JR      NZ, RT_STID_W
    INC     C
    DEC     C
    RET     Z
    XOR     A
RT_STID_W:
    LD      C, 1
    ADD     A, '0'
    PUSH    HL
    LD      HL, (RT_STMP_DST)
    LD      (HL), A
    INC     HL
    LD      (RT_STMP_DST), HL
    POP     HL
    RET

; RT_STR_DUP: duplica cadena NUL-terminada en HL a un slot temporal nuevo -> HL
RT_STR_DUP:
    PUSH    HL
    CALL    RT_STR_ALLOC
    EX      DE, HL                  ; DE = dst
    POP     HL                      ; HL = src
    PUSH    DE
    CALL    RT_STR_CPY
    POP     HL
    RET

; RT_STR_HEX: HL = entero 16 bits -> HL = cadena hexadecimal temporal (STR$~n%)
RT_STR_HEX:
    PUSH    HL
    CALL    RT_STR_ALLOC
    LD      (RT_STMP_PTR), HL
    EX      DE, HL                  ; DE = dst
    POP     HL                      ; HL = valor
    LD      C, 0
    LD      A, H
    RRCA
    RRCA
    RRCA
    RRCA
    CALL    RT_STH_NIB
    LD      A, H
    CALL    RT_STH_NIB
    LD      A, L
    RRCA
    RRCA
    RRCA
    RRCA
    CALL    RT_STH_NIB
    LD      C, 1
    LD      A, L
    CALL    RT_STH_NIB
    XOR     A
    LD      (DE), A
    LD      HL, (RT_STMP_PTR)
    RET

RT_STH_NIB:
    AND     0Fh
    JR      NZ, RT_STH_W
    INC     C
    DEC     C
    RET     Z
RT_STH_W:
    LD      C, 1
    CP      10
    JR      C, RT_STH_D
    ADD     A, 7
RT_STH_D:
    ADD     A, '0'
    LD      (DE), A
    INC     DE
    RET

; RT_STR_VAL_INT: HL = cadena -> HL = entero 16 bits con signo (decimal o &XXXX)
RT_STR_VAL_INT:
    ; Saltar espacios iniciales
RT_SV_SP:
    LD      A, (HL)
    CP      ' '
    JR      NZ, RT_SV_SG
    INC     HL
    JR      RT_SV_SP
RT_SV_SG:
    LD      B, 0                    ; B = 1 si negativo
    CP      '-'
    JR      NZ, RT_SV_PL
    LD      B, 1
    INC     HL
    JR      RT_SV_HEX
RT_SV_PL:
    CP      '+'
    JR      NZ, RT_SV_HEX
    INC     HL
RT_SV_HEX:
    LD      A, (HL)
    CP      '&'
    JR      NZ, RT_SV_DEC
    INC     HL
    EX      DE, HL                  ; DE = str
    LD      HL, 0
RT_SVH_LP:
    LD      A, (DE)
    CP      '0'
    JR      C, RT_SV_DONE
    CP      '9' + 1
    JR      C, RT_SVH_D
    AND     0DFh                    ; a mayuscula
    CP      'A'
    JR      C, RT_SV_DONE
    CP      'F' + 1
    JR      NC, RT_SV_DONE
    SUB     7
RT_SVH_D:
    SUB     '0'
    ADD     HL, HL
    ADD     HL, HL
    ADD     HL, HL
    ADD     HL, HL
    OR      L
    LD      L, A
    INC     DE
    JR      RT_SVH_LP
RT_SV_DEC:
    EX      DE, HL                  ; DE = str
    LD      HL, 0
RT_SVD_LP:
    LD      A, (DE)
    CP      '0'
    JR      C, RT_SV_DONE
    CP      '9' + 1
    JR      NC, RT_SV_DONE
    SUB     '0'
    PUSH    BC
    PUSH    DE
    ; HL = HL * 10 + A
    ADD     HL, HL                  ; *2
    LD      D, H
    LD      E, L
    ADD     HL, HL                  ; *4
    ADD     HL, HL                  ; *8
    ADD     HL, DE                  ; *10
    LD      E, A
    LD      D, 0
    ADD     HL, DE
    POP     DE
    POP     BC
    INC     DE
    JR      RT_SVD_LP
RT_SV_DONE:
    DEC     B
    RET     NZ
    JP      RT_NEG_HL

; RT_STR_FROM_CR: HL = direccion memoria (cadena terminada en 0Dh) -> HL = temp NUL
RT_STR_FROM_CR:
    PUSH    HL
    CALL    RT_STR_ALLOC
    EX      DE, HL                  ; DE = dst
    POP     HL                      ; HL = src
    PUSH    DE
    LD      B, STR_SIZE - 1
RT_SFC_LP:
    LD      A, (HL)
    CP      13
    JR      Z, RT_SFC_END
    OR      A
    JR      Z, RT_SFC_END
    LD      (DE), A
    INC     HL
    INC     DE
    DJNZ    RT_SFC_LP
RT_SFC_END:
    XOR     A
    LD      (DE), A
    POP     HL
    RET

; RT_STR_TO_CR: DE = direccion memoria destino, HL = src NUL -> escribe 0Dh al final
RT_STR_TO_CR:
    LD      B, STR_SIZE - 1
RT_STC_LP:
    LD      A, (HL)
    OR      A
    JR      Z, RT_STC_END
    LD      (DE), A
    INC     HL
    INC     DE
    DJNZ    RT_STC_LP
RT_STC_END:
    LD      A, 13
    LD      (DE), A
    RET

; RT_READ_STR: DE = buffer destino -> lee cadena desde DATA etiquetada
RT_READ_STR:
    PUSH    DE
    CALL    RT_DATA_NEXT            ; A = tag, HL = ptr (o int)
    POP     DE
    CP      1
    JR      Z, RT_RS_CPY
    ; Si era entero en DATA, convertirlo a decimal
    PUSH    DE
    CALL    RT_STR_INT
    POP     DE
RT_RS_CPY:
    JP      RT_STR_CPY

; RT_STR_PUSH / RT_STR_POP: pila auxiliar para LOCAL s$ / parametros string
; RT_STR_PUSH: HL = cadena a guardar
RT_STR_PUSH:
    LD      DE, (RT_STR_SP)
    PUSH    DE
    CALL    RT_STR_CPY
    POP     HL
    LD      DE, STR_SIZE
    ADD     HL, DE
    LD      (RT_STR_SP), HL
    RET

; RT_STR_POP: DE = destino donde restaurar cadena
RT_STR_POP:
    PUSH    DE
    LD      HL, (RT_STR_SP)
    LD      DE, STR_SIZE
    OR      A
    SBC     HL, DE
    LD      (RT_STR_SP), HL
    POP     DE
    JP      RT_STR_CPY

RT_STR_IDX:         DEFB 0
RT_STMP_PTR:        DEFW 0
RT_STMP_DST:        DEFW 0
RT_STR_SP:          DEFW RT_STR_SAVESTK
RT_STR_POOL:        DEFS STR_SIZE * 8, 0
RT_STR_SAVESTK:     DEFS STR_SIZE * 20, 0
