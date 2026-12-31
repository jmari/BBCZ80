; ==============================================================================
; runtime.asm - Runtime nucleo para programas compilados con bbc2z80.py v0.7
; Plataforma:   MSX1 / MSX2 / MSX2+ (MSX-DOS 2 / Nextor)
; Ensamblador:  z88dk-z80asm (ORG 0100h, genera .COM ejecutable)
; Soporta:      GRX.LIB (150), SOUND.LIB (151), PPI.LIB (152), AGX.LIB (153),
;               TTX.LIB (154, MODE &87/&88 con parpadeo R#2 en H.TIMI)
; ==============================================================================

BDOS_ENTRY          EQU 0005h
DOS_CONOUT          EQU 02h
DOS_PRSTR           EQU 09h
DOS_TERM            EQU 62h

CALSLT              EQU 001Ch
CHGMOD              EQU 005Fh
CHSNS               EQU 009Ch
CHGET               EQU 009Fh
JIFFY_ADDR          EQU 0FC9Eh
EXPTBL              EQU 0FCC1h
LINL40              EQU 0F3AEh
RG2SAV              EQU 0F3E1h
RG9SAV              EQU 0FFE8h
SCRMOD              EQU 0FCAFh

EXTBIO_HOOK         EQU 0FFCAh
HOKVLD              EQU 0FB20h
HTIMI_HOOK          EQU 0FD9Fh
NEWKEY_BASE         EQU 0FBE5h
RAMAD0              EQU 0F341h
RAMAD1              EQU 0F342h
SLTTBL              EQU 0FCC5h

DEV_GRX             EQU 150
DEV_SOUND           EQU 151
DEV_PPI             EQU 152
DEV_AGX             EQU 153
DEV_TTX             EQU 154

TTX_MODE_PROG       EQU 87h         ; MODE &87 (135): Teletexto progresivo
TTX_MODE_IL         EQU 88h         ; MODE &88 (136): Teletexto entrelazado

TICK_CHANNELS_P1    EQU 4054h       ; Direccion fija en SOUND.LIB (soundbios.asm)
MAPPER_DEV_ID       EQU 4
MAPPER_FUNC_GET     EQU 2
PUT_P1_OFFSET       EQU 1Eh
GET_P1_OFFSET       EQU 21h

; ------------------------------------------------------------------------------
; RT_INIT: comprueba drivers requeridos e instala hook H.TIMI (SOUND / TTX)
; ------------------------------------------------------------------------------
RT_INIT:
    ; Sondear GRX.LIB siempre (pasivo si REQ_GRX=0, fatal si REQ_GRX=1 y falta)
    LD      D, DEV_GRX
    CALL    RT_CHECK_DRV
    LD      (RT_HAS_GRX), A
    OR      A
    JR      NZ, RT_INIT_CHK_SND
    LD      A, REQ_GRX
    OR      A
    JR      Z, RT_INIT_CHK_SND
    LD      DE, RT_MSG_NO_GRX
    JP      RT_FATAL_MSG

RT_INIT_CHK_SND:
    LD      A, REQ_SOUND
    OR      A
    JR      Z, RT_INIT_CHK_TTX
    LD      D, DEV_SOUND
    CALL    RT_CHECK_DRV
    OR      A
    JR      NZ, RT_INIT_SND_OK
    LD      DE, RT_MSG_NO_SND
    JP      RT_FATAL_MSG
RT_INIT_SND_OK:
    LD      A, L
    LD      (RT_SND_SEG), A
    CALL    RT_INIT_MAPPER
    JR      C, RT_INIT_CHK_TTX
    LD      A, 1
    LD      (RT_HAS_SND), A

RT_INIT_CHK_TTX:
    LD      A, REQ_TTX
    OR      A
    JR      Z, RT_INIT_CHK_IRQ
    LD      D, DEV_TTX
    CALL    RT_CHECK_DRV
    LD      (RT_HAS_TTX), A
    OR      A
    JR      NZ, RT_INIT_CHK_IRQ
    LD      DE, RT_MSG_NO_TTX
    JP      RT_FATAL_MSG

RT_INIT_CHK_IRQ:
    LD      A, (RT_HAS_SND)
    LD      HL, RT_HAS_TTX
    OR      (HL)
    CALL    NZ, RT_HOOK_IRQ

RT_INIT_CHK_PPI:
    LD      A, REQ_PPI
    OR      A
    JR      Z, RT_INIT_CHK_AGX
    LD      D, DEV_PPI
    CALL    RT_CHECK_DRV
    OR      A
    JR      NZ, RT_INIT_CHK_AGX
    LD      DE, RT_MSG_NO_PPI
    JP      RT_FATAL_MSG

RT_INIT_CHK_AGX:
    LD      A, REQ_AGX
    OR      A
    RET     Z
    LD      D, DEV_AGX
    CALL    RT_CHECK_DRV
    OR      A
    RET     NZ
    LD      DE, RT_MSG_NO_AGX
    JP      RT_FATAL_MSG

RT_CHECK_DRV:
    PUSH    IX
    PUSH    IY
    PUSH    DE
    LD      E, 0
    XOR     A
    LD      HL, 0000h
    CALL    EXTBIO_HOOK
    POP     DE
    POP     IY
    POP     IX
    CP      D
    LD      A, 0
    RET     NZ
    INC     A
    RET

RT_FATAL_MSG:
    LD      C, DOS_PRSTR
    CALL    BDOS_ENTRY
    LD      B, 1
    LD      C, DOS_TERM
    CALL    BDOS_ENTRY

RT_EXIT:
    CALL    RT_IO_SHUT_ALL
    LD      A, (TTX_ACTIVE)
    OR      A
    CALL    NZ, RT_TTX_LEAVE
    CALL    RT_UNHOOK_IRQ
    LD      B, 0
    LD      C, DOS_TERM
    CALL    BDOS_ENTRY

; ------------------------------------------------------------------------------
; RT_INIT_MAPPER: obtiene tabla de saltos del Memory Mapper MSX-DOS 2
; Salida: Carry = 0 OK, Carry = 1 no disponible
; ------------------------------------------------------------------------------
RT_INIT_MAPPER:
    LD      A, (HOKVLD)
    BIT     0, A
    JR      Z, RT_IM_FAIL
    XOR     A
    LD      HL, 0000h
    LD      D, MAPPER_DEV_ID
    LD      E, MAPPER_FUNC_GET
    PUSH    IX
    PUSH    IY
    CALL    EXTBIO_HOOK
    POP     IY
    POP     IX
    OR      A
    JR      Z, RT_IM_FAIL
    LD      A, H
    OR      L
    JR      Z, RT_IM_FAIL
    LD      (RT_MAPPER_TBL), HL
    OR      A
    RET
RT_IM_FAIL:
    SCF
    RET

; ------------------------------------------------------------------------------
; Hook H.TIMI compartido: parpadeo hardware R#2 (TTX MODE &87) + audio SOUND.LIB
; ------------------------------------------------------------------------------
RT_HOOK_IRQ:
    DI
    LD      HL, HTIMI_HOOK
    LD      DE, RT_OLD_HTIMI
    LD      BC, 5
    LDIR

    LD      A, 0F7h                 ; RST 30h (CALLF inter-slot a Pagina 0)
    LD      (HTIMI_HOOK), A
    LD      A, (RAMAD0)
    LD      (HTIMI_HOOK + 1), A
    LD      HL, RT_IRQ_ISR
    LD      (HTIMI_HOOK + 2), HL
    LD      A, 0C9h                 ; RET
    LD      (HTIMI_HOOK + 4), A
    LD      A, 1
    LD      (RT_IRQ_ON), A
    EI
    RET

RT_UNHOOK_IRQ:
    LD      A, (RT_IRQ_ON)
    OR      A
    RET     Z
    DI
    XOR     A
    LD      (RT_IRQ_ON), A
    LD      HL, RT_OLD_HTIMI
    LD      DE, HTIMI_HOOK
    LD      BC, 5
    LDIR
    EI
    RET

RT_IRQ_ISR:
    PUSH    AF
    PUSH    BC
    PUSH    DE
    PUSH    HL
    PUSH    IX
    PUSH    IY

    ; --- 1. Parpadeo hardware Teletexto MODE &87 (R#2: 1Fh <-> 3Fh) ---
    LD      A, (TTX_FLASH_EN)
    OR      A
    JR      Z, RT_ISR_TTX_DN
    LD      A, (SCRMOD)
    CP      7
    JR      NZ, RT_ISR_TTX_DN
    LD      A, (RG9SAV)
    AND     08h                     ; Si IL=1 (MODE &88), no tocar R#2
    JR      NZ, RT_ISR_TTX_DN
    LD      A, (TTX_FL_CNT)
    DEC     A
    LD      (TTX_FL_CNT), A
    JR      NZ, RT_ISR_TTX_DN
    LD      A, (TTX_FL_PH)
    XOR     01h
    LD      (TTX_FL_PH), A
    LD      A, 38                   ; Fase ON: 38 ticks (~0,76 s)
    LD      B, 1Fh                  ; Pagina 0
    JR      Z, RT_ISR_TTX_WR
    LD      A, 12                   ; Fase OFF: 12 ticks (~0,24 s)
    LD      B, 3Fh                  ; Pagina 1
RT_ISR_TTX_WR:
    LD      (TTX_FL_CNT), A
    LD      A, B
    LD      (RG2SAV), A
    OUT     (99h), A                ; H.TIMI ejecuta bajo DI; no altera R#15
    LD      A, 82h                  ; VDP R#2
    OUT     (99h), A
RT_ISR_TTX_DN:

    ; --- 2. Audio SCC+AY (solo si SOUND.LIB esta activo) ---
    LD      A, (RT_HAS_SND)
    OR      A
    JR      Z, RT_ISR_SKIP

    IN      A, (0A8h)
    RRCA
    RRCA
    AND     03h
    LD      B, A
    LD      A, (RAMAD1)
    LD      C, A
    AND     03h
    CP      B
    JR      NZ, RT_ISR_SKIP

    BIT     7, C
    JR      Z, RT_ISR_GO
    LD      E, B
    LD      D, 0
    LD      HL, SLTTBL
    ADD     HL, DE
    LD      A, (HL)
    XOR     C
    AND     0Ch
    JR      NZ, RT_ISR_SKIP

RT_ISR_GO:
    CALL    RT_GET_P1
    PUSH    AF
    LD      A, (RT_SND_SEG)
    CALL    RT_PUT_P1
    CALL    TICK_CHANNELS_P1
    POP     AF
    CALL    RT_PUT_P1

RT_ISR_SKIP:
    POP     IY
    POP     IX
    POP     HL
    POP     DE
    POP     BC
    POP     AF
    JP      RT_OLD_HTIMI

RT_PUT_P1:
    PUSH    HL
    PUSH    DE
    PUSH    AF
    LD      HL, (RT_MAPPER_TBL)
    LD      DE, PUT_P1_OFFSET
    ADD     HL, DE
    POP     AF
    POP     DE
    EX      (SP), HL
    RET

RT_GET_P1:
    PUSH    HL
    PUSH    DE
    LD      HL, (RT_MAPPER_TBL)
    LD      DE, GET_P1_OFFSET
    ADD     HL, DE
    POP     DE
    EX      (SP), HL
    RET

; ------------------------------------------------------------------------------
; RT_VDU_BYTE: enruta salida VDU hacia TTX.LIB (154), GRX.LIB (150) o MSX-DOS 2
; Preserva BC, DE, HL, IX, IY; devuelve A intacto (requerido por POINT(x,y))
; ------------------------------------------------------------------------------
RT_VDU_BYTE:
    PUSH    BC
    PUSH    DE
    PUSH    HL
    PUSH    IX
    PUSH    IY
    LD      E, A

    ; 1. Esperando byte de modo tras VDU 22?
    LD      A, (TTX_WAIT_M)
    OR      A
    JR      NZ, RT_TTX_GOT_MODE

    ; 2. Consumiendo parametros de un comando VDU multi-byte (PLOT, VDU 23, TAB)?
    LD      A, (TTX_VDU_SKIP)
    OR      A
    JR      Z, RT_VDU_CHK_BYTE
    DEC     A
    LD      (TTX_VDU_SKIP), A
    LD      A, (TTX_ACTIVE)
    OR      A
    JR      NZ, RT_VDU_TO_TTX
    ; Si no hay GRX.LIB ni TTX activo, descartar parametros VDU multi-byte sin ensuciar consola
    LD      A, (RT_HAS_GRX)
    OR      A
    JR      Z, RT_VB_DONE
    JR      RT_VDU_TO_GRX

RT_VDU_CHK_BYTE:
    LD      A, E
    CP      22                      ; VDU 22 (MODE)?
    JR      Z, RT_VDU_HOLD_22
    CP      32                      ; Control VDU 0..31 con parametros?
    JR      NC, RT_VDU_DISPATCH
    LD      L, A
    LD      H, 0
    LD      BC, RT_VDU_ARGC
    ADD     HL, BC
    LD      A, (HL)
    LD      (TTX_VDU_SKIP), A
    OR      A
    JR      Z, RT_VDU_DISPATCH
    ; Comando multi-byte (ej. VDU 23, 31, 17, 18, 19, 25): si ni TTX ni GRX, ignorar
    LD      A, (TTX_ACTIVE)
    OR      A
    JR      NZ, RT_VDU_TO_TTX
    LD      A, (RT_HAS_GRX)
    OR      A
    JR      Z, RT_VB_DONE
    JR      RT_VDU_TO_GRX

RT_VDU_DISPATCH:
    LD      A, (TTX_ACTIVE)
    OR      A
    JR      NZ, RT_VDU_TO_TTX
    LD      A, (RT_HAS_GRX)
    OR      A
    JR      Z, RT_VB_DOS
RT_VDU_TO_GRX:
    LD      L, E
    LD      D, DEV_GRX
    LD      E, 1
    CALL    EXTBIO_HOOK
    JR      RT_VB_DONE

RT_VDU_TO_TTX:
    LD      L, E
    LD      D, DEV_TTX
    LD      E, 18                   ; FUNC_VDU_RAW_L (entrada rapida TTX.LIB)
    CALL    EXTBIO_HOOK
    JR      RT_VB_DONE

RT_VDU_HOLD_22:
    LD      A, 1
    LD      (TTX_WAIT_M), A
    JR      RT_VB_DONE

RT_VB_DOS:
    LD      C, DOS_CONOUT
    CALL    BDOS_ENTRY

RT_VB_DONE:
    POP     IY
    POP     IX
    POP     HL
    POP     DE
    POP     BC
    RET

; Segundo byte recibido tras VDU 22 (E = numero de modo)
RT_TTX_GOT_MODE:
    XOR     A
    LD      (TTX_WAIT_M), A
    LD      A, E
    CP      TTX_MODE_PROG           ; MODE &87 (135)?
    JR      Z, RT_TTX_ENT_P
    CP      TTX_MODE_IL             ; MODE &88 (136)?
    JR      Z, RT_TTX_ENT_I

    ; Cualquier otro MODE: salir de Teletexto si estaba activo
    LD      A, (TTX_ACTIVE)
    OR      A
    CALL    NZ, RT_TTX_LEAVE

RT_TTX_FWD_22:
    LD      A, (RT_HAS_GRX)
    OR      A
    JR      Z, RT_MODE_BIOS_FB
    PUSH    DE                      ; Guardar E = modo
    LD      L, 22
    LD      D, DEV_GRX
    LD      E, 1
    CALL    EXTBIO_HOOK
    POP     DE
    LD      L, E
    LD      D, DEV_GRX
    LD      E, 1
    CALL    EXTBIO_HOOK
    JP      RT_VB_DONE

; Fallback minimo MODE 0 / MODE 1 via ROM BIOS CHGMOD cuando no hay GRX.LIB
RT_MODE_BIOS_FB:
    LD      A, E
    CP      0
    JR      Z, RT_MBF_M0
    CP      1
    JP      NZ, RT_VB_DONE
    LD      A, 80
    JR      RT_MBF_GO
RT_MBF_M0:
    LD      A, 40
RT_MBF_GO:
    LD      (LINL40), A
    XOR     A
    LD      IX, CHGMOD
    LD      IY, (EXPTBL - 1)
    CALL    CALSLT
    EI
    JP      RT_VB_DONE

RT_TTX_ENT_P:
    LD      B, 0                    ; arg1 = 0 (SCREEN 7 progresivo)
    JR      RT_TTX_TRY_ENT
RT_TTX_ENT_I:
    LD      B, 1                    ; arg1 = 1 (SCREEN 7 entrelazado)

RT_TTX_TRY_ENT:
    LD      C, E                    ; C = 87h u 88h
    PUSH    BC
    PUSH    DE
    LD      D, DEV_TTX
    CALL    RT_CHECK_DRV
    POP     DE
    POP     BC
    OR      A
    JR      Z, RT_TTX_FWD_22        ; Si TTX.LIB no esta cargado, delegar

    ; Instalar hook H.TIMI si aun no estaba activo (ej. MODE variable)
    LD      A, (RT_IRQ_ON)
    OR      A
    JR      NZ, RT_TTX_DO_INIT
    PUSH    BC
    LD      A, 1
    LD      (RT_HAS_TTX), A
    CALL    RT_HOOK_IRQ
    POP     BC

RT_TTX_DO_INIT:
    XOR     A
    LD      (TTX_FLASH_EN), A
    LD      HL, RT_SCRAP
    LD      (HL), B                 ; arg1 = modo (0=prog, 1=IL)
    INC     HL
    LD      (HL), A
    INC     HL
    LD      (HL), A                 ; arg2 = 0 (charset UK)
    INC     HL
    LD      (HL), A

    PUSH    BC
    LD      HL, RT_SCRAP
    LD      D, DEV_TTX
    LD      E, 2                    ; FUNC_INIT
    CALL    EXTBIO_HOOK
    POP     BC

    XOR     A
    LD      (TTX_FL_PH), A
    LD      (TTX_VDU_SKIP), A
    LD      A, 38
    LD      (TTX_FL_CNT), A
    LD      A, C
    LD      (TTX_ACTIVE), A

    ; Habilitar parpadeo hardware R#2 solo en MODE &87 (B == 0)
    LD      A, B
    OR      A
    JP      NZ, RT_VB_DONE
    LD      A, 1
    LD      (TTX_FLASH_EN), A
    JP      RT_VB_DONE

; RT_TTX_LEAVE: salida limpia de Teletexto (apaga IL/EO en R#9, restaura R#2=1Fh)
RT_TTX_LEAVE:
    PUSH    BC
    PUSH    DE
    PUSH    HL
    PUSH    IX
    PUSH    IY
    XOR     A
    LD      (TTX_FLASH_EN), A
    LD      (TTX_ACTIVE), A
    LD      (TTX_WAIT_M), A
    LD      (TTX_VDU_SKIP), A
    LD      D, DEV_TTX
    LD      E, 3                    ; FUNC_EXIT
    LD      HL, RT_SCRAP
    CALL    EXTBIO_HOOK
    POP     IY
    POP     IX
    POP     HL
    POP     DE
    POP     BC
    RET

; RT_GET_MODE: devuelve modo actual en HL (87h/88h si Teletexto activo, si no SCRMOD)
RT_GET_MODE:
    LD      A, (TTX_ACTIVE)
    OR      A
    JR      NZ, RT_GM_RET
    LD      A, (SCRMOD)
RT_GM_RET:
    LD      L, A
    LD      H, 0
    RET

RT_PRINT_STR:
    LD      A, (HL)
    OR      A
    RET     Z
    CALL    RT_VDU_BYTE
    INC     HL
    JR      RT_PRINT_STR

RT_PRINT_CRLF:
    LD      A, 13
    CALL    RT_VDU_BYTE
    LD      A, 10
    JP      RT_VDU_BYTE

RT_PRINT_INT:
    BIT     7, H
    JR      Z, RT_PI_POS
    LD      A, '-'
    CALL    RT_VDU_BYTE
    CALL    RT_NEG_HL
RT_PI_POS:
    LD      C, 0
    LD      DE, 10000
    CALL    RT_PI_DIG
    LD      DE, 1000
    CALL    RT_PI_DIG
    LD      DE, 100
    CALL    RT_PI_DIG
    LD      DE, 10
    CALL    RT_PI_DIG
    LD      A, L
    ADD     A, '0'
    JP      RT_VDU_BYTE

RT_PI_DIG:
    XOR     A
RT_PI_SUB:
    OR      A
    SBC     HL, DE
    JR      C, RT_PI_END
    INC     A
    JR      RT_PI_SUB
RT_PI_END:
    ADD     HL, DE
    OR      A
    JR      NZ, RT_PI_EMIT
    LD      A, C
    OR      A
    RET     Z
    XOR     A
RT_PI_EMIT:
    LD      C, 1
    ADD     A, '0'
    JP      RT_VDU_BYTE

RT_PRINT_HEX:
    LD      C, 0
    LD      A, H
    RRCA
    RRCA
    RRCA
    RRCA
    CALL    RT_PH_NIB
    LD      A, H
    CALL    RT_PH_NIB
    LD      A, L
    RRCA
    RRCA
    RRCA
    RRCA
    CALL    RT_PH_NIB
    LD      C, 1
    LD      A, L
RT_PH_NIB:
    AND     0Fh
    JR      NZ, RT_PH_OUT
    INC     C
    DEC     C
    RET     Z
RT_PH_OUT:
    LD      C, 1
    CP      10
    JR      C, RT_PH_D
    ADD     A, 7
RT_PH_D:
    ADD     A, '0'
    JP      RT_VDU_BYTE

RT_MODE:
    PUSH    AF
    LD      A, 22
    CALL    RT_VDU_BYTE
    POP     AF
    JP      RT_VDU_BYTE

RT_CLS:
    LD      A, 12
    JP      RT_VDU_BYTE

RT_CSROFF:
    XOR     A
    JR      RT_CSR_SET
RT_CSRON:
    LD      A, 1
RT_CSR_SET:
    PUSH    AF
    LD      A, 23
    CALL    RT_VDU_BYTE
    LD      A, 1
    CALL    RT_VDU_BYTE
    POP     AF
    CALL    RT_VDU_BYTE
    LD      B, 7
RT_CSR_Z:
    XOR     A
    CALL    RT_VDU_BYTE
    DJNZ    RT_CSR_Z
    RET

RT_EXTBIO:
    PUSH    IX
    PUSH    IY
    LD      HL, RT_SCRAP
    XOR     A
    CALL    EXTBIO_HOOK
    POP     IY
    POP     IX
    RET

RT_ADVAL:
    LD      (RT_SCRAP), HL
    LD      D, DEV_PPI
    LD      E, 1
    CALL    RT_EXTBIO
    LD      HL, (RT_SCRAP + 2)
    RET

; RT_INKEY_ANY: HL = argumento de INKEY(n) -> despacha <0 (matriz) o >=0 (teclado BIOS)
RT_INKEY_ANY:
    BIT     7, H
    JR      NZ, RT_INKEY_NEG

; RT_INKEY_POS: HL = centesimas (0 = sondeo inmediato, >0 = espera con timeout)
; Usa ROM BIOS CHSNS (009Ch) + CHGET (009Fh) via CALSLT.
; Salida: HL = codigo ASCII/MSX (0..255), o 0FFFFh (-1) si no hay tecla.
RT_INKEY_POS:
    PUSH    IX
    PUSH    IY
    ; 1. Comprobar buffer de teclado inmediatamente
    CALL    RT_BIOS_CHSNS
    JR      NZ, RT_IKP_READ
    LD      A, H
    OR      L
    JR      Z, RT_IKP_NONE          ; INKEY(0): sin tecla -> -1 inmediato
    ; 2. Convertir centesimas (HL) a ticks ~50Hz (minimo 1 tick): ticks = (HL+1)/2
    INC     HL
    SRL     H
    RR      L
RT_IKP_WAIT:
    PUSH    HL
    LD      HL, JIFFY_ADDR
    LD      A, (HL)
RT_IKP_TICK:
    EI
    HALT
    CP      (HL)
    JR      Z, RT_IKP_TICK
    POP     HL
    CALL    RT_BIOS_CHSNS
    JR      NZ, RT_IKP_READ
    DEC     HL
    LD      A, H
    OR      L
    JR      NZ, RT_IKP_WAIT
RT_IKP_NONE:
    POP     IY
    POP     IX
    LD      HL, 0FFFFh
    RET
RT_IKP_READ:
    LD      IX, CHGET
    LD      IY, (EXPTBL - 1)
    CALL    CALSLT
    EI
    POP     IY
    POP     IX
    LD      L, A
    LD      H, 0
    RET

; RT_BIOS_CHSNS: consulta si hay tecla en buffer BIOS -> NZ si hay tecla, Z si vacio (preserva HL)
RT_BIOS_CHSNS:
    PUSH    HL
    LD      IX, CHSNS
    LD      IY, (EXPTBL - 1)
    CALL    CALSLT
    EI
    POP     HL
    RET

RT_INKEY_NEG:
    LD      A, H
    INC     A
    JR      NZ, RT_IK_FALSE
    LD      A, L
    OR      A
    JR      Z, RT_IK_FALSE
    BIT     7, A
    JR      Z, RT_IK_RAW
    CPL
    LD      E, A
    LD      D, 0
    LD      HL, RT_INKEY_TBL
    ADD     HL, DE
    LD      A, (HL)
    CP      0FFh
    JR      Z, RT_IK_FALSE
    JR      RT_IK_SCAN
RT_IK_RAW:
    NEG
    ADD     A, 7Fh
    CP      88
    JR      NC, RT_IK_FALSE
RT_IK_SCAN:
    LD      C, A
    AND     07h
    LD      E, A
    LD      D, 0
    LD      HL, RT_BIT_TBL
    ADD     HL, DE
    LD      B, (HL)
    LD      A, C
    RRCA
    RRCA
    RRCA
    AND     0Fh
    LD      E, A
    LD      HL, NEWKEY_BASE
    ADD     HL, DE
    LD      A, (HL)
    AND     B
    JR      NZ, RT_IK_FALSE
    LD      HL, 0FFFFh
    RET
RT_IK_FALSE:
    LD      HL, 0000h
    RET

RT_CALL_HL:
    JP      (HL)

RT_DATA_NEXT:
    LD      HL, (RT_DATA_PTR)
    LD      A, (HL)
    INC     HL
    LD      E, (HL)
    INC     HL
    LD      D, (HL)
    INC     HL
    LD      (RT_DATA_PTR), HL
    EX      DE, HL
    RET

RT_READ_INT:
    CALL    RT_DATA_NEXT
    RET

RT_NEG_HL:
    XOR     A
    SUB     L
    LD      L, A
    SBC     A, A
    SUB     H
    LD      H, A
    RET

RT_ABS16:
    BIT     7, H
    RET     Z
    JR      RT_NEG_HL

RT_SGN16:
    LD      A, H
    OR      L
    RET     Z
    BIT     7, H
    LD      HL, 1
    RET     Z
    LD      HL, 0FFFFh
    RET

RT_MUL16:
    LD      B, H
    LD      C, L
    LD      HL, 0
    LD      A, 16
RT_M16_LP:
    ADD     HL, HL
    SLA     C
    RL      B
    JR      NC, RT_M16_NA
    ADD     HL, DE
RT_M16_NA:
    DEC     A
    JR      NZ, RT_M16_LP
    RET

RT_DIVMOD16:
    LD      A, D
    OR      E
    JR      NZ, RT_DM_OK
    LD      HL, 0
    LD      DE, 0
    RET
RT_DM_OK:
    LD      A, H
    PUSH    AF
    XOR     D
    PUSH    AF
    BIT     7, H
    CALL    NZ, RT_NEG_HL
    BIT     7, D
    JR      Z, RT_DM_POSD
    EX      DE, HL
    CALL    RT_NEG_HL
    EX      DE, HL
RT_DM_POSD:
    LD      B, H
    LD      C, L
    LD      HL, 0
    LD      A, 16
RT_DM_LP:
    SLA     C
    RL      B
    ADC     HL, HL
    OR      A
    SBC     HL, DE
    JR      C, RT_DM_REST
    INC     C
    JR      RT_DM_NX
RT_DM_REST:
    ADD     HL, DE
RT_DM_NX:
    DEC     A
    JR      NZ, RT_DM_LP
    EX      DE, HL
    LD      H, B
    LD      L, C
    POP     AF
    BIT     7, A
    CALL    NZ, RT_NEG_HL
    POP     AF
    BIT     7, A
    RET     Z
    EX      DE, HL
    CALL    RT_NEG_HL
    EX      DE, HL
    RET

RT_DIV16:
    JP      RT_DIVMOD16

RT_MOD16:
    CALL    RT_DIVMOD16
    EX      DE, HL
    RET

RT_SAR16:
    LD      A, B
    OR      A
    RET     Z
RT_SAR_LP:
    SRA     H
    RR      L
    DJNZ    RT_SAR_LP
    RET

RT_SHL16:
    LD      A, B
    OR      A
    RET     Z
RT_SHL_LP:
    ADD     HL, HL
    DJNZ    RT_SHL_LP
    RET

RT_CMP_EQ:
    OR      A
    SBC     HL, DE
    LD      HL, 0FFFFh
    RET     Z
    INC     HL
    RET

RT_CMP_NE:
    OR      A
    SBC     HL, DE
    LD      HL, 0FFFFh
    RET     NZ
    INC     HL
    RET

RT_CMP_LT:
    CALL    RT_SCMP_CORE
    LD      HL, 0FFFFh
    RET     C
    INC     HL
    RET

RT_CMP_GE:
    CALL    RT_SCMP_CORE
    LD      HL, 0FFFFh
    RET     NC
    INC     HL
    RET

RT_CMP_GT:
    EX      DE, HL
    JR      RT_CMP_LT

RT_CMP_LE:
    EX      DE, HL
    JR      RT_CMP_GE

RT_SCMP_CORE:
    LD      A, H
    XOR     80h
    LD      H, A
    LD      A, D
    XOR     80h
    LD      D, A
    OR      A
    SBC     HL, DE
    RET

RT_VDU_ARGC:
    DEFB    0, 0, 0, 0, 0, 0, 0, 0
    DEFB    0, 0, 0, 0, 0, 0, 0, 0
    DEFB    0, 1, 2, 5, 0, 0, 1, 9
    DEFB    8, 5, 0, 0, 4, 4, 0, 2

RT_BIT_TBL:
    DEFB    01h, 02h, 04h, 08h, 10h, 20h, 40h, 80h

RT_INKEY_TBL:
    DEFB    30h, 31h, 0FFh, 0FFh, 0FFh, 0FFh, 0FFh, 0FFh, 0FFh, 0FFh, 0FFh, 0FFh, 0FFh, 0FFh, 0FFh, 0FFh
    DEFB    26h, 03h, 04h, 05h, 38h, 08h, 0FFh, 0Ah, 0Bh, 44h, 0FFh, 0FFh, 0FFh, 0FFh, 0FFh, 0FFh
    DEFB    0FFh, 2Ch, 1Ah, 29h, 07h, 1Eh, 09h, 00h, 0Ch, 46h, 0FFh, 0FFh, 0FFh, 0FFh, 0FFh, 0FFh
    DEFB    01h, 02h, 19h, 27h, 06h, 2Ah, 24h, 25h, 0Dh, 45h, 0FFh, 0FFh, 0FFh, 0FFh, 0FFh, 0FFh
    DEFB    33h, 16h, 2Dh, 1Bh, 2Eh, 1Fh, 20h, 11h, 10h, 3Fh, 0FFh, 0FFh, 0FFh, 0FFh, 0FFh, 0FFh
    DEFB    32h, 28h, 18h, 1Ch, 1Dh, 23h, 21h, 0Fh, 0Eh, 3Dh, 0FFh, 0FFh, 0FFh, 0FFh, 0FFh, 0FFh
    DEFB    3Bh, 2Fh, 40h, 2Bh, 17h, 22h, 12h, 13h, 14h, 41h, 42h, 43h, 0FFh, 0FFh, 0FFh, 0FFh
    DEFB    3Ah, 35h, 36h, 37h, 39h, 0FFh, 0FFh, 0FFh, 0Ch, 47h, 0FFh, 0FFh, 0FFh, 0FFh, 0FFh, 0FFh

RT_MSG_NO_GRX:      DEFM "Falta GRX.LIB (LD GRX.LIB)", 13, 10, "$"
RT_MSG_NO_SND:      DEFM "Falta SOUND.LIB (LD SOUND.LIB)", 13, 10, "$"
RT_MSG_NO_PPI:      DEFM "Falta PPI.LIB (LD PPI.LIB)", 13, 10, "$"
RT_MSG_NO_AGX:      DEFM "Falta AGX.LIB (LD AGX.LIB)", 13, 10, "$"
RT_MSG_NO_TTX:      DEFM "Falta TTX.LIB (LD TTX.LIB)", 13, 10, "$"

RT_HAS_GRX:         DEFB 0
RT_HAS_SND:         DEFB 0
RT_HAS_TTX:         DEFB 0
RT_IRQ_ON:          DEFB 0
RT_SND_SEG:         DEFB 0
RT_MAPPER_TBL:      DEFW 0
RT_OLD_HTIMI:       DEFS 5, 0
TTX_ACTIVE:         DEFB 0
TTX_WAIT_M:         DEFB 0
TTX_VDU_SKIP:       DEFB 0
TTX_FLASH_EN:       DEFB 0
TTX_FL_CNT:         DEFB 38
TTX_FL_PH:          DEFB 0
RT_DATA_PTR:        DEFW 0
RT_SCRAP:           DEFS 32, 0
