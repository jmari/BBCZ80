; ==============================================================================
; runtime_io.asm - Ficheros nativos MSX-DOS 2 / Nextor + despacho de red UNAPI
; Incluido automaticamente por bbc2z80.py v0.6 cuando REQ_IO = 1.
; Canales 1..7 = ficheros MSX-DOS 2 | Canales 128..129 (80h..81h) = TCP/UDP UNAPI.
; ==============================================================================

DOS_OPEN            EQU 43h
DOS_CREATE          EQU 44h
DOS_CLOSE           EQU 45h
DOS_READ            EQU 48h
DOS_WRITE           EQU 49h
DOS_SEEK            EQU 4Ah
DOS_FLUSH           EQU 5Fh

ERR_EOF             EQU 0C7h
ERR_RDONLY          EQU 0D3h

RT_DOS2_CALL:
    PUSH    IX
    PUSH    IY
    CALL    BDOS_ENTRY
    POP     IY
    POP     IX
    RET

RT_IO_PREP_PATH:
    LD      DE, RT_IO_PATH
    LD      B, 63
RT_IPP_LP:
    LD      A, (HL)
    OR      A
    JR      Z, RT_IPP_END
    CP      '/'
    JR      NZ, RT_IPP_PUT
    LD      A, 5Ch                  ; Backslash MSX-DOS 2
RT_IPP_PUT:
    LD      (DE), A
    INC     HL
    INC     DE
    DJNZ    RT_IPP_LP
RT_IPP_END:
    XOR     A
    LD      (DE), A
    LD      DE, RT_IO_PATH
    RET

RT_IO_ALLOC_CH:
    LD      C, B
    LD      HL, RT_IO_HANDLES
    LD      B, 1
RT_IAC_LP:
    LD      A, (HL)
    CP      0FFh
    JR      Z, RT_IAC_OK
    INC     HL
    INC     B
    LD      A, B
    CP      8
    JR      C, RT_IAC_LP
    LD      B, C
    LD      C, DOS_CLOSE
    CALL    RT_DOS2_CALL
    LD      HL, 0
    RET
RT_IAC_OK:
    LD      (HL), C
    LD      L, B
    LD      H, 0
    RET

RT_IO_FINDH:
    LD      A, H
    OR      A
    JR      NZ, RT_IOF_BAD
    LD      A, L
    OR      A
    RET     Z
    CP      8
    JR      NC, RT_IOF_BAD
    DEC     A
    LD      E, A
    LD      D, 0
    LD      HL, RT_IO_HANDLES
    ADD     HL, DE
    LD      B, (HL)
    LD      A, B
    CP      0FFh
    RET
RT_IOF_BAD:
    XOR     A
    RET

; RT_OPENIN: HL = path$ -> HL = canal (1..7 disco, 128..129 red) o 0 si fallo
RT_OPENIN:
    CALL    RT_NET_TRY_OPEN
    RET     C
    CALL    RT_IO_PREP_PATH
    LD      A, 1
    LD      C, DOS_OPEN
    CALL    RT_DOS2_CALL
    OR      A
    JP      Z, RT_IO_ALLOC_CH
    LD      HL, 0
    RET

; RT_OPENOUT: HL = path$ -> HL = canal (1..7 disco, 128..129 red) o 0 si fallo
RT_OPENOUT:
    CALL    RT_NET_TRY_OPEN
    RET     C
    CALL    RT_IO_PREP_PATH
    XOR     A
    LD      B, 0
    LD      C, DOS_CREATE
    CALL    RT_DOS2_CALL
    OR      A
    JP      Z, RT_IO_ALLOC_CH
    LD      HL, 0
    RET

; RT_OPENUP: HL = path$ -> HL = canal (1..7 disco, 128..129 red) o 0 si fallo
RT_OPENUP:
    CALL    RT_NET_TRY_OPEN
    RET     C
    CALL    RT_IO_PREP_PATH
    XOR     A
    LD      C, DOS_OPEN
    CALL    RT_DOS2_CALL
    OR      A
    JP      Z, RT_IO_ALLOC_CH
    CP      ERR_RDONLY
    JR      NZ, RT_OU_FAIL
    LD      DE, RT_IO_PATH
    LD      A, 1
    LD      C, DOS_OPEN
    CALL    RT_DOS2_CALL
    OR      A
    JP      Z, RT_IO_ALLOC_CH
RT_OU_FAIL:
    LD      HL, 0
    RET

; RT_CLOSE: HL = canal (0 = todos disco+red, 1..7 = disco, 128..129 = red)
RT_CLOSE:
    LD      A, H
    OR      L
    JR      Z, RT_IO_SHUT_ALL
    LD      A, H
    OR      A
    JR      NZ, RT_CL_DISK
    BIT     7, L
    JP      NZ, RT_NET_CLOSE
RT_CL_DISK:
    CALL    RT_IO_FINDH
    RET     Z
    LD      (HL), 0FFh
    LD      C, DOS_CLOSE
    CALL    RT_DOS2_CALL
    LD      B, 0
    LD      D, 0
    LD      C, DOS_FLUSH
    JP      RT_DOS2_CALL

; RT_IO_SHUT_ALL: cierra todos los canales abiertos (disco 1..7 y red 128..129)
RT_IO_SHUT_ALL:
    LD      HL, RT_IO_HANDLES
    LD      B, 7
    LD      E, 0
RT_ISA_LP:
    LD      A, (HL)
    CP      0FFh
    JR      Z, RT_ISA_NX
    LD      (HL), 0FFh
    PUSH    HL
    PUSH    BC
    LD      B, A
    LD      C, DOS_CLOSE
    CALL    RT_DOS2_CALL
    POP     BC
    POP     HL
    LD      E, 1
RT_ISA_NX:
    INC     HL
    DJNZ    RT_ISA_LP
    LD      A, E
    OR      A
    JR      Z, RT_ISA_NET
    LD      B, 0
    LD      D, 0
    LD      C, DOS_FLUSH
    CALL    RT_DOS2_CALL
RT_ISA_NET:
    JP      RT_NET_SHUT_ALL

; RT_BGET: HL = canal -> HL = byte (0..255) o 0 en EOF/error
RT_BGET:
    LD      A, H
    OR      A
    JR      NZ, RT_BG_DISK
    BIT     7, L
    JP      NZ, RT_NET_BGET
RT_BG_DISK:
    CALL    RT_IO_FINDH
    JR      Z, RT_BG_ZERO
    LD      DE, RT_IO_BYTE
    LD      HL, 1
    LD      C, DOS_READ
    CALL    RT_DOS2_CALL
    OR      A
    JR      NZ, RT_BG_ZERO
    LD      A, H
    OR      L
    JR      Z, RT_BG_ZERO
    LD      A, (RT_IO_BYTE)
    LD      L, A
    LD      H, 0
    RET
RT_BG_ZERO:
    LD      HL, 0
    RET

; RT_BPUT: DE = canal, HL = byte (L)
RT_BPUT:
    LD      A, D
    OR      A
    JR      NZ, RT_BP_DISK
    BIT     7, E
    JP      NZ, RT_NET_BPUT
RT_BP_DISK:
    LD      A, L
    LD      (RT_IO_BYTE), A
    EX      DE, HL
    CALL    RT_IO_FINDH
    RET     Z
    LD      DE, RT_IO_BYTE
    LD      HL, 1
    LD      C, DOS_WRITE
    JP      RT_DOS2_CALL

; RT_BPUT_STR: DE = canal, HL = str_ptr (ASCIIZ), A = 1 anade LF / 0 sin LF
RT_BPUT_STR:
    LD      C, A                    ; Preservar flag LF
    LD      A, D
    OR      A
    JR      NZ, RT_BPS_DISK
    BIT     7, E
    JR      Z, RT_BPS_DISK
    LD      A, C
    JP      RT_NET_BPUT_STR
RT_BPS_DISK:
    LD      A, C
    LD      (RT_IO_LF), A
    PUSH    HL
    EX      DE, HL
    CALL    RT_IO_FINDH
    POP     DE
    RET     Z
    LD      A, B
    LD      (RT_IO_H), A
    PUSH    DE
    LD      HL, 0
RT_BPS_LN:
    LD      A, (DE)
    OR      A
    JR      Z, RT_BPS_WR
    INC     DE
    INC     HL
    JR      RT_BPS_LN
RT_BPS_WR:
    POP     DE
    LD      A, H
    OR      L
    JR      Z, RT_BPS_LF
    LD      A, (RT_IO_H)
    LD      B, A
    LD      C, DOS_WRITE
    CALL    RT_DOS2_CALL
RT_BPS_LF:
    LD      A, (RT_IO_LF)
    OR      A
    RET     Z
    LD      A, 0Ah
    LD      (RT_IO_BYTE), A
    LD      A, (RT_IO_H)
    LD      B, A
    LD      DE, RT_IO_BYTE
    LD      HL, 1
    LD      C, DOS_WRITE
    JP      RT_DOS2_CALL

; RT_EOF: HL = canal -> HL = FFFFh (TRUE) o 0000h (FALSE)
RT_EOF:
    LD      A, H
    OR      A
    JR      NZ, RT_EOF_DISK
    BIT     7, L
    JP      NZ, RT_NET_EOF
RT_EOF_DISK:
    CALL    RT_IO_FINDH
    JR      Z, RT_EOF_TRUE
    LD      A, B
    LD      (RT_IO_H), A
    LD      A, 1
    LD      DE, 0
    LD      HL, 0
    LD      C, DOS_SEEK
    CALL    RT_DOS2_CALL
    PUSH    DE
    PUSH    HL
    LD      A, (RT_IO_H)
    LD      B, A
    LD      A, 2
    LD      DE, 0
    LD      HL, 0
    LD      C, DOS_SEEK
    CALL    RT_DOS2_CALL
    LD      (RT_IO_ELO), HL
    LD      (RT_IO_EHI), DE
    POP     HL
    POP     DE
    PUSH    DE
    PUSH    HL
    LD      A, (RT_IO_H)
    LD      B, A
    XOR     A
    LD      C, DOS_SEEK
    CALL    RT_DOS2_CALL
    POP     HL
    POP     DE
    LD      BC, (RT_IO_ELO)
    OR      A
    SBC     HL, BC
    EX      DE, HL
    LD      BC, (RT_IO_EHI)
    SBC     HL, BC
    JR      NC, RT_EOF_TRUE
    LD      HL, 0000h
    RET
RT_EOF_TRUE:
    LD      HL, 0FFFFh
    RET

; RT_EXT: HL = canal -> HL = tamano disco o bytes RX disponibles en socket red
RT_EXT:
    LD      A, H
    OR      A
    JR      NZ, RT_EXT_DISK
    BIT     7, L
    JP      NZ, RT_NET_EXT
RT_EXT_DISK:
    CALL    RT_IO_FINDH
    JR      Z, RT_EXT_Z
    LD      A, B
    LD      (RT_IO_H), A
    LD      A, 1
    LD      DE, 0
    LD      HL, 0
    LD      C, DOS_SEEK
    CALL    RT_DOS2_CALL
    PUSH    DE
    PUSH    HL
    LD      A, (RT_IO_H)
    LD      B, A
    LD      A, 2
    LD      DE, 0
    LD      HL, 0
    LD      C, DOS_SEEK
    CALL    RT_DOS2_CALL
    LD      (RT_IO_ELO), HL
    POP     HL
    POP     DE
    LD      A, (RT_IO_H)
    LD      B, A
    XOR     A
    LD      C, DOS_SEEK
    CALL    RT_DOS2_CALL
    LD      HL, (RT_IO_ELO)
    RET
RT_EXT_Z:
    LD      HL, 0
    RET

RT_GETPTR:
    CALL    RT_IO_FINDH
    JR      Z, RT_GP_Z
    LD      A, 1
    LD      DE, 0
    LD      HL, 0
    LD      C, DOS_SEEK
    JP      RT_DOS2_CALL
RT_GP_Z:
    LD      HL, 0
    RET

RT_PUTPTR:
    PUSH    HL
    EX      DE, HL
    CALL    RT_IO_FINDH
    POP     HL
    RET     Z
    LD      DE, 0
    XOR     A
    LD      C, DOS_SEEK
    JP      RT_DOS2_CALL

RT_IO_HANDLES:      DEFB 0FFh, 0FFh, 0FFh, 0FFh, 0FFh, 0FFh, 0FFh
RT_IO_H:            DEFB 0
RT_IO_BYTE:         DEFB 0
RT_IO_LF:           DEFB 0
RT_IO_ELO:          DEFW 0
RT_IO_EHI:          DEFW 0
RT_IO_PATH:         DEFS 66, 0
