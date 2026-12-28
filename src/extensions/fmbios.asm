; ==============================================================================
; fmbios.asm (FM.LIB) - Driver de audio (MSX-MUSIC YM2413/OPLL + PSG AY-3-8910)
; Ensamblado objetivo: z88dk-z80asm (ORG 4000h, Pagina 1) para MSX-DOS 2
; Alineacion exacta de cabecera, API EXTBIO (ID=151, E=0..8) y TICK_CHANNELS_P1
; (4054h) con soundbios.asm (SOUND.LIB) para intercambio directo (drop-in).
; ==============================================================================

KFUNC           EQU 0F88Fh      ; Area de trabajo en Pagina 3 para nombre opcional
RDSLT           EQU 000Ch       ; BIOS: leer byte de slot (A=slot, HL=dir -> A)
WRSLT           EQU 0014h       ; BIOS: escribir byte en slot (A=slot, HL=dir, E=val)
ENASLT          EQU 0024h       ; BIOS: selecciona slot A en pagina H (40h=P1)
EXPTBL          EQU 0FCC1h      ; Tabla de slots expandidos (4 bytes: 0..3)
SLTTBL          EQU 0FCC5h      ; Copia de registros de subslot (4 bytes: 0..3)
HOKVLD          EQU 0FB20h      ; Flag de validacion Extended BIOS (bit 0)
EXTBIO          EQU 0FFCAh      ; Vector de salto Extended BIOS
GET_P1_OFFSET   EQU 21h         ; Offset GET_P1 en tabla del mapper DOS2

; Puertos del PSG (AY-3-8910 / YM2149) en MSX
AY_REG_PORT     EQU 0A0h        ; Seleccion de registro (0..15)
AY_WRITE_PORT   EQU 0A1h        ; Escritura en registro seleccionado
AY_READ_PORT    EQU 0A2h        ; Lectura de registro seleccionado

; Puertos del YM2413 (MSX-MUSIC / FM-PAC) y direcciones de deteccion en P1
OPLL_REG_PORT   EQU 7Ch         ; Seleccion de registro YM2413 (00h..38h)
OPLL_DATA_PORT  EQU 7Dh         ; Escritura de dato YM2413
OPLL_ID_ADDR    EQU 401Ch       ; Firma estandar "OPLL" (4 bytes en 401Ch..401Fh)
OPLL_EN_ADDR    EQU 7FF6h       ; Bit 0 = 1 habilita puertos 7Ch/7Dh

; Funciones expuestas mediante EXTBIO (D = DEVICE_ID = 151, E = funcion):
;   E = 0 : FUNC_PRESENCE  -> A = ID, BC = version, L = segmento en P1
;   E = 1 : FUNC_WRITE_FM  -> HL = 0000h..0038h: escribe reg YM2413 directo (A=val)
;                             HL = 9000h..9FFFh: puente compatible SCC -> OPLL ch 0..4
;                             Carry=0 OK / Carry=1 error (sin OPLL o dir invalida)
;   E = 2 : FUNC_READ_FM   -> Lee shadow YM2413 (0000h..0038h) o SCC (9880h..988Fh) en A
;                             (9800h..987Fh omitido: devuelve 0, Carry=0)
;                             Carry=0 OK / A=0FFh, Carry=1 error
;   E = 3 : FUNC_BBC_SOUND -> 4 palabras (8 bytes) en HL (ch, amp, pitch, dur)
;                             ch: 0 ruido (AY C), 1..3 AY, 4..8 FM 0..4 (eq SCC),
;                                 9..12 FM 5..8 (extra), bit 4 (&10) flush, 15 tempo/pausa
;   E = 4 : FUNC_BBC_ENVEL -> Guarda 14 bytes de envolvente BBC BASIC desde buffer en HL
;   E = 5 : FUNC_WRITE_AY  -> Escribe A en registro AY (C = 0..13)
;   E = 6 : FUNC_READ_AY   -> Lee registro AY (C = 0..13) en A
;   E = 7 : FUNC_SET_TEMPO -> A = divisor tempo (1..255; 0 = consultar actual), devuelve A
;   E = 8 : FUNC_FIFO_COUNT-> A = canal BBC (0..12), devuelve A = notas en cola (0..128)

MAX_ENVELOPES   EQU 64          ; 64 envolventes BBC BASIC
ENV_ENTRY_SIZE  EQU 14          ; 14 bytes por definicion de ENVELOPE
NUM_CHANS       EQU 12          ; 12 canales internos: 0..2 AY, 3..11 YM2413 (FM 0..8)
NUM_FM_CH       EQU 9           ; 9 canales melodicos YM2413
FIFO_MAX        EQU 128         ; 128 notas en cola por canal (potencia de 2)
FIFO_MASK       EQU 127         ; Mascara para indice circular (0..127)

    ORG 4000h

START_OF_DEVICE_HANDLER:
                JR      EXEC_FM_FUNCTION_ABS    ; +0  (4000h..4001h)
DEVICE_ID:      DEFB    151                     ; +2  (4002h) mismo ID que SOUND.LIB
DEVICE_NAME:    DEFM    "FM+AY  Audio Driver", 0 ; +3..+16h (20 bytes exactos)
DEVICE_VERSION: DEFW    0002h                   ; +17h..+18h (4017h..4018h)
EXEC_FM_FUNCTION_ABS:
                JP      EXEC_FM_FUNCTION        ; +19h..+1Bh (4019h..401Bh)

; Cabecera fija (401Ch..4053h = 56 bytes) para clavar TICK_CHANNELS_P1 en 4054h
OPLL_SLOT_ID:   DB 0FFh                         ; 401Ch (eq SCC_SLOT_ID)
OPLL_SEARCHED:  DB 0                            ; 401Dh (eq SCC_SEARCHED)
OPLL_CPU_R800:  DB 0                            ; 401Eh (0=Z80, 1=R800)
ORIG_P1_SLOT:   DB 0                            ; 401Fh (slot activo P1 guardado en banco 1)
SND_CH:         DB 0                            ; 4020h
SND_VOL:        DB 0                            ; 4021h
SND_FM_CH:      DB 0                            ; 4022h (eq SND_SCC_CH)
TMP_SLOT:       DB 0                            ; 4023h (temporal escaneo slots)
; Estado base de 12 canales (48 B exactos: 4024h..4053h -> TICK_CHANNELS_P1 = 4054h)
CH_DUR_LO:      DEFS NUM_CHANS, 0               ; 4024h..402Fh
CH_DUR_HI:      DEFS NUM_CHANS, 0               ; 4030h..403Bh
CH_VOL:         DEFS NUM_CHANS, 0               ; 403Ch..4047h
CH_ENV:         DEFS NUM_CHANS, 0               ; 4048h..4053h

; ------------------------------------------------------------------------------
; TICK_CHANNELS_P1  (Direccion EXACTA: 4054h, identica a soundbios.asm)
; Ejecutada por AUDIO_ISR_P0 con el segmento del driver ya activo en Pagina 1.
; Gestiona divisor de tempo, duraciones, cola FIFO (128 notas/ch) y envolventes
; BBC BASIC (ADSR + modulacion de tono en 3 secciones). NO toca Pagina 2.
; ------------------------------------------------------------------------------
TICK_CHANNELS_P1:
                LD      A, (SND_PAUSED)
                OR      A
                RET     NZ

                PUSH    IX

                LD      HL, TEMPO_CNT
                DEC     (HL)
                LD      A, 0
                JR      NZ, TCK_TEMPO_HOLD
                LD      A, (TEMPO_DIV)
                OR      A
                JR      NZ, TCK_TEMPO_RELOAD
                INC     A
TCK_TEMPO_RELOAD:
                LD      (HL), A
                LD      A, 1
TCK_TEMPO_HOLD:
                LD      (TCK_DO_DUR), A

                LD      B, 0                    ; B = canal (0..11)

TCK_LOOP:
                LD      E, B
                LD      D, 0
                LD      HL, CH_DUR_LO
                ADD     HL, DE
                LD      C, (HL)
                LD      HL, CH_DUR_HI
                ADD     HL, DE
                LD      A, (HL)
                OR      C
                JR      NZ, TCK_CHAN_ACTIVE

                LD      HL, CH_ENV_IDX
                ADD     HL, DE
                LD      A, (HL)
                CP      3
                JP      Z, TCK_ACTIVE_ENV
                JP      TCK_NEXT_CHAN

TCK_CHAN_ACTIVE:
                ; Duracion infinita (FFFFh): no decrementar nunca, solo envolvente
                LD      A, (HL)
                AND     C
                CP      0FFh
                JP      Z, TCK_ACTIVE_ENV

                LD      A, (TCK_DO_DUR)
                OR      A
                JP      Z, TCK_ACTIVE_ENV

                LD      A, C
                SUB     1
                LD      C, A
                LD      A, (HL)
                SBC     A, 0
                LD      (HL), A
                LD      HL, CH_DUR_LO
                ADD     HL, DE
                LD      (HL), C
                OR      C
                JP      NZ, TCK_ACTIVE_ENV

                LD      HL, FIFO_COUNT
                ADD     HL, DE
                LD      A, (HL)
                OR      A
                JR      NZ, TCK_POP_FIFO

                LD      HL, CH_ENV
                ADD     HL, DE
                LD      A, (HL)
                OR      A
                JR      Z, TCK_MUTE_CHAN
                LD      HL, CH_ENV_AMP
                ADD     HL, DE
                LD      A, (HL)
                OR      A
                JR      Z, TCK_MUTE_CHAN
                LD      HL, CH_ENV_IDX
                ADD     HL, DE
                LD      (HL), 3
                JP      TCK_ACTIVE_ENV

TCK_POP_FIFO:
                DEC     (HL)
                LD      HL, FIFO_TAIL
                ADD     HL, DE
                LD      C, (HL)
                LD      A, C
                INC     A
                AND     FIFO_MASK
                LD      (HL), A

                PUSH    BC
                LD      A, B
                LD      B, C
                CALL    FIFO_GET_PTR
                CALL    PLAY_NOTE_NOW
                POP     BC
                JP      TCK_NEXT_CHAN

TCK_MUTE_CHAN:
                LD      E, B
                LD      D, 0
                XOR     A
                LD      HL, CH_VOL
                ADD     HL, DE
                LD      (HL), A
                LD      C, NUM_CHANS
                LD      B, 0
                ADD     HL, BC                  ; CH_ENV[ch]
                LD      (HL), A
                LD      HL, CH_ENV_STEP
                ADD     HL, DE
                LD      (HL), A
                ADD     HL, BC                  ; CH_ENV_IDX[ch]
                LD      (HL), A
                ADD     HL, BC                  ; CH_ENV_AMP[ch]
                LD      (HL), A
                LD      B, E                    ; Restaurar B = canal

                LD      A, B
                CP      3
                JR      C, TCK_MUTE_AY
                SUB     3
                CALL    OPLL_KEY_OFF
                JR      TCK_MUTE_EXIT
TCK_MUTE_AY:
                LD      C, 0
                CALL    SET_HW_VOL
TCK_MUTE_EXIT:
                JP      TCK_NEXT_CHAN

TCK_ACTIVE_ENV:
                LD      E, B
                LD      D, 0
                LD      HL, CH_ENV
                ADD     HL, DE
                LD      A, (HL)
                OR      A
                JP      Z, TCK_NEXT_CHAN
                CP      MAX_ENVELOPES + 1
                JP      NC, TCK_NEXT_CHAN

                LD      HL, ENV_TABLE
                DEC     A
                JR      Z, TCK_ENV_READY
                LD      C, A
                LD      DE, ENV_ENTRY_SIZE
TCK_MUL_ENV:
                ADD     HL, DE
                DEC     C
                JR      NZ, TCK_MUL_ENV

TCK_ENV_READY:
                PUSH    HL
                POP     IX

                LD      E, B
                LD      D, 0
                LD      HL, CH_ENV_STEP
                ADD     HL, DE
                DEC     (HL)
                JP      NZ, TCK_NEXT_CHAN

                LD      A, (IX+1)
                AND     7Fh
                INC     A
                SRL     A
                JR      NZ, TCK_STEP_OK
                INC     A
TCK_STEP_OK:
                LD      (HL), A

                LD      HL, CH_ENV_IDX
                ADD     HL, DE
                LD      A, (HL)
                OR      A
                JR      Z, ENV_PHASE_ATK
                DEC     A
                JR      Z, ENV_PHASE_DEC
                DEC     A
                JP      Z, ENV_PHASE_SUS
                JP      ENV_PHASE_REL

ENV_PHASE_ATK:
                LD      C, (IX+8)
                LD      A, C
                OR      A
                JR      NZ, ENV_ATK_RUN
                LD      (HL), 1
                JR      ENV_PHASE_DEC
ENV_ATK_RUN:
                LD      L, (IX+12)              ; Target ALA (clamp a 126 en helper)
                CALL    ENV_STEP_AMP_TARGET
                JR      NC, ENV_APPLY_VOL
                LD      HL, CH_ENV_IDX
                ADD     HL, DE
                LD      (HL), 1
                JR      ENV_APPLY_VOL

ENV_PHASE_DEC:
                LD      C, (IX+9)
                LD      A, C
                OR      A
                JR      NZ, ENV_DEC_RUN
                LD      HL, CH_ENV_IDX
                ADD     HL, DE
                LD      (HL), 2
                JR      ENV_PHASE_SUS
ENV_DEC_RUN:
                LD      L, (IX+13)              ; Target ALD (clamp a 126 en helper)
                CALL    ENV_STEP_AMP_TARGET
                JR      NC, ENV_APPLY_VOL
                LD      HL, CH_ENV_IDX
                ADD     HL, DE
                LD      (HL), 2
                JR      ENV_APPLY_VOL

ENV_PHASE_SUS:
                LD      C, (IX+10)
                LD      A, C
                OR      A
                JR      Z, ENV_DO_PITCH
                LD      L, 0
                BIT     7, C
                JR      NZ, ENV_SUS_STEP
                LD      L, 126
ENV_SUS_STEP:
                CALL    ENV_STEP_AMP_TARGET
                JR      ENV_APPLY_VOL

ENV_PHASE_REL:
                LD      C, (IX+11)
                BIT     7, C
                JP      Z, TCK_MUTE_CHAN
                LD      L, 0
                CALL    ENV_STEP_AMP_TARGET
                OR      A
                JP      Z, TCK_MUTE_CHAN

ENV_APPLY_VOL:
                LD      HL, CH_ENV_AMP
                ADD     HL, DE
                LD      (HL), A
                SRL     A
                SRL     A
                SRL     A
                LD      C, A
                LD      HL, CH_VOL
                ADD     HL, DE
                CP      (HL)
                JP      Z, ENV_DO_PITCH
                LD      (HL), A
                LD      A, B
                CALL    SET_HW_VOL

ENV_DO_PITCH:
                LD      E, B
                LD      D, 0
                LD      HL, CH_P_SEC
                ADD     HL, DE
                LD      A, (HL)
                CP      3
                JP      Z, TCK_NEXT_CHAN
                CP      0FFh
                JR      NZ, ENV_P_LOADED
                XOR     A
                LD      (HL), A
                LD      HL, CH_P_CNT
                ADD     HL, DE
                LD      A, (IX+5)
                LD      (HL), A
                XOR     A

ENV_P_LOADED:
                LD      C, A
                PUSH    BC
                LD      B, 4                    ; Max 4 saltos (permite repetir 1 sola seccion)
ENV_P_FIND_SEC:
                LD      HL, CH_P_CNT
                ADD     HL, DE
                LD      A, (HL)
                OR      A
                JR      NZ, ENV_P_HAVE_STEP
                INC     C
                LD      A, C
                CP      1
                JR      Z, ENV_P_LOAD_PN2
                CP      2
                JR      Z, ENV_P_LOAD_PN3
                BIT     7, (IX+1)
                JR      NZ, ENV_P_STOP
                LD      C, 0
                LD      A, (IX+5)
                JR      ENV_P_STORE_PN
ENV_P_LOAD_PN2:
                LD      A, (IX+6)
                JR      ENV_P_STORE_PN
ENV_P_LOAD_PN3:
                LD      A, (IX+7)
ENV_P_STORE_PN:
                LD      (HL), A
                DJNZ    ENV_P_FIND_SEC
ENV_P_STOP:
                POP     BC
                LD      HL, CH_P_SEC
                ADD     HL, DE
                LD      (HL), 3
                JP      TCK_NEXT_CHAN

ENV_P_HAVE_STEP:
                DEC     (HL)
                LD      A, C
                POP     BC
                LD      HL, CH_P_SEC
                ADD     HL, DE
                LD      (HL), A
                OR      A
                JR      Z, ENV_GET_PI1
                DEC     A
                JR      Z, ENV_GET_PI2
                LD      C, (IX+4)
                JR      ENV_APPLY_PI
ENV_GET_PI1:
                LD      C, (IX+2)
                JR      ENV_APPLY_PI
ENV_GET_PI2:
                LD      C, (IX+3)

ENV_APPLY_PI:
                LD      A, C
                OR      A
                JP      Z, TCK_NEXT_CHAN
                LD      HL, CH_PITCH
                ADD     HL, DE
                LD      A, (HL)
                ADD     A, C
                LD      (HL), A
                LD      C, A
                LD      A, B
                CALL    SET_HW_PITCH

TCK_NEXT_CHAN:
                INC     B
                LD      A, B
                CP      NUM_CHANS
                JP      C, TCK_LOOP

                POP     IX
                RET

ENV_STEP_AMP_TARGET:
                LD      A, L
                CP      127
                JR      C, ESAT_TOK
                LD      A, 126
ESAT_TOK:
                LD      H, A
                PUSH    HL
                LD      HL, CH_ENV_AMP
                ADD     HL, DE
                LD      A, (HL)
                POP     HL
                BIT     7, C
                JR      NZ, ENV_STEP_NEG
                ADD     A, C
                CP      H
                JR      NC, ENV_HIT_TARGET
                CP      127
                JR      C, ENV_NO_HIT
                LD      A, 126
                SCF
                RET
ENV_STEP_NEG:
                ADD     A, C
                JR      C, ENV_NEG_NO_UF
                XOR     A
ENV_NEG_NO_UF:
                CP      H
                JR      Z, ENV_HIT_TARGET
                JR      C, ENV_HIT_TARGET
ENV_NO_HIT:
                OR      A
                RET
ENV_HIT_TARGET:
                LD      A, H
                SCF
                RET

; ------------------------------------------------------------------------------
; SET_HW_VOL: A = canal (0..2 AY, 3..11 YM2413), C = volumen (0..15)
; Preserva BC, DE, HL e IX. (Llamar siempre con DI activo)
; ------------------------------------------------------------------------------
SET_HW_VOL:
                PUSH    BC
                PUSH    DE
                PUSH    HL
                CP      3
                JR      NC, SET_FM_VOL
                ADD     A, 8
                OUT     (AY_REG_PORT), A
                LD      A, C
                AND     0Fh
                OUT     (AY_WRITE_PORT), A
                JR      SET_VOL_DONE
SET_FM_VOL:
                SUB     3                       ; fm_ch = 0..8
                CP      NUM_FM_CH
                JR      NC, SET_VOL_DONE
                LD      E, A
                LD      A, (OPLL_SLOT_ID)
                CP      0FFh
                JR      Z, SET_VOL_DONE
                LD      D, 0
                LD      HL, OPLL_REG_SHADOW + 30h
                ADD     HL, DE
                LD      A, (HL)
                AND     0F0h                    ; Preservar instrumento (nibble alto)
                LD      B, A
                LD      A, C
                CPL
                AND     0Fh                     ; 15 - vol (YM2413 invertido)
                OR      B
                LD      D, E
                LD      E, A
                LD      A, 30h
                ADD     A, D
                LD      D, A
                CALL    OPLL_WRITE
SET_VOL_DONE:
                POP     HL
                POP     DE
                POP     BC
                RET

; ------------------------------------------------------------------------------
; OPLL_KEY_OFF: Key-Off (bit 4=0) y atenuacion 0Fh en canal FM A (0..8)
; Preserva BC, DE, HL e IX. (DI activo)
; ------------------------------------------------------------------------------
OPLL_KEY_OFF:
                PUSH    BC
                PUSH    DE
                PUSH    HL
                CP      NUM_FM_CH
                JR      NC, OKO_DONE
                LD      C, A
                LD      A, (OPLL_SLOT_ID)
                CP      0FFh
                JR      Z, OKO_DONE
                LD      E, C
                LD      D, 0
                LD      HL, OPLL_REG_SHADOW + 20h
                ADD     HL, DE
                LD      A, (HL)
                AND     0EFh
                LD      E, A
                LD      A, 20h
                ADD     A, C
                LD      D, A
                CALL    OPLL_WRITE
                LD      A, C
                ADD     A, 3                    ; canal interno 3..11
                LD      C, 0                    ; vol=0 -> atenuacion 0Fh (conserva inst)
                CALL    SET_HW_VOL
OKO_DONE:
                POP     HL
                POP     DE
                POP     BC
                RET

; ------------------------------------------------------------------------------
; OPLL_SET_FREQ: Escribe L=FNUM_lo y H=(BLK<<1)|b8 en canal FM B (0..8)
; Preserva bits de control (4=Key-On, 5=Sustain) desde C (o OR 10h si Key-On).
; Entrada: B = fm_ch (0..8), L = FNUM_lo, H = (BLK<<1)|b8, A = mascara R20 (FFh=mantener shadow)
; Destruye: AF, D, E, HL (preserva B, C)
; ------------------------------------------------------------------------------
OPLL_SET_FREQ:
                PUSH    BC
                PUSH    HL
                LD      C, A                    ; C = modo (FFh mantener shadow, else OR bit4..5)
                LD      E, L
                LD      A, 10h
                ADD     A, B
                LD      D, A
                CALL    OPLL_WRITE              ; Escribe 10h+ch (preserva C)
                POP     HL
                LD      A, C
                CP      0FFh
                JR      NZ, OSF_EXPLICIT
                PUSH    HL
                LD      E, B
                LD      D, 0
                LD      HL, OPLL_REG_SHADOW + 20h
                ADD     HL, DE
                LD      A, (HL)
                AND     30h                     ; Mantener Key-On / Sustain previos
                POP     HL
OSF_EXPLICIT:
                OR      H
                LD      E, A
                LD      A, 20h
                ADD     A, B
                LD      D, A
                CALL    OPLL_WRITE
                POP     BC
                RET

; ------------------------------------------------------------------------------
; SET_HW_PITCH: A = canal (0..2 AY, 3..11 YM2413), C = pitch BBC (0..255)
; Preserva BC, DE, HL e IX. (DI activo)
; ------------------------------------------------------------------------------
SET_HW_PITCH:
                PUSH    BC
                PUSH    DE
                PUSH    HL
                LD      B, A
                CP      3
                JR      NC, SHP_FM
                LD      E, A
                LD      D, 0
                LD      HL, CH_IS_NOISE
                ADD     HL, DE
                LD      A, (HL)
                OR      A
                JR      Z, SHP_AY_TONE
                LD      A, 6
                OUT     (AY_REG_PORT), A
                LD      A, C
                AND     1Fh
                OUT     (AY_WRITE_PORT), A
                JR      SHP_DONE
SHP_AY_TONE:
                PUSH    BC
                LD      A, C
                CALL    PITCH_TO_AY_PERIOD
                POP     BC
                LD      A, B
                ADD     A, A
                OUT     (AY_REG_PORT), A
                LD      A, L
                OUT     (AY_WRITE_PORT), A
                LD      A, B
                ADD     A, A
                INC     A
                OUT     (AY_REG_PORT), A
                LD      A, H
                AND     0Fh
                OUT     (AY_WRITE_PORT), A
                JR      SHP_DONE
SHP_FM:
                SUB     3
                CP      NUM_FM_CH
                JR      NC, SHP_DONE
                LD      B, A
                LD      A, (OPLL_SLOT_ID)
                CP      0FFh
                JR      Z, SHP_DONE
                PUSH    BC
                LD      A, C
                CALL    PITCH_TO_OPLL
                POP     BC
                LD      A, 0FFh                 ; Mantener bits 4..5 de shadow
                CALL    OPLL_SET_FREQ
SHP_DONE:
                POP     HL
                POP     DE
                POP     BC
                RET

; ------------------------------------------------------------------------------
; DIV_PITCH_48 / PITCH_TO_AY_PERIOD / PITCH_TO_OPLL (BBC Micro: 48 pasos/octava)
; ------------------------------------------------------------------------------
DIV_PITCH_48:
                LD      B, 0
DP48_LP:
                CP      48
                RET     C
                SUB     48
                INC     B
                JR      DP48_LP

PITCH_TO_AY_PERIOD:
                CALL    DIV_PITCH_48
                LD      E, A
                LD      D, 0
                LD      HL, AY_OCT_LUT
                ADD     HL, DE
                ADD     HL, DE
                LD      E, (HL)
                INC     HL
                LD      D, (HL)
                EX      DE, HL
                LD      A, B
                OR      A
                RET     Z
PTAP_SH:
                SRL     H
                RR      L
                DJNZ    PTAP_SH
                RET     NC
                INC     HL
                RET

PITCH_TO_OPLL:
                CALL    DIV_PITCH_48
                LD      E, A
                LD      D, 0
                LD      HL, OPLL_OCT_LUT
                ADD     HL, DE
                ADD     HL, DE
                LD      E, (HL)
                INC     HL
                LD      A, (HL)
                SLA     B
                ADD     A, B
                LD      H, A
                LD      L, E
                RET

; ------------------------------------------------------------------------------
; OPLL_WRITE: Escribe dato E en registro D del YM2413 (espera calibrada Z80/R800)
; Actualiza OPLL_REG_SHADOW[D]. Destruye: AF (preserva BC, DE, HL, IX, IY).
; ------------------------------------------------------------------------------
OPLL_WRITE:
                PUSH    BC
                PUSH    HL
                LD      A, D
                CP      39h
                JR      NC, OW_NO_SHAD
                LD      H, 0
                LD      L, A
                PUSH    DE
                LD      DE, OPLL_REG_SHADOW
                ADD     HL, DE
                POP     DE
                LD      (HL), E
OW_NO_SHAD:
                POP     HL
                LD      A, D
                OUT     (OPLL_REG_PORT), A
                LD      A, (OPLL_WAIT_REG)
                LD      B, A
OW_W1:
                DJNZ    OW_W1
                LD      A, E
                OUT     (OPLL_DATA_PORT), A
                LD      A, (OPLL_WAIT_DAT)
                LD      B, A
OW_W2:
                DJNZ    OW_W2
                POP     BC
                RET

; ------------------------------------------------------------------------------
; Despachador principal EXTBIO (D = 151, E = 0..8)
; ------------------------------------------------------------------------------
EXEC_FM_FUNCTION:
                PUSH    AF
                LD      A, E
                CP      8
                JP      Z, FUNC_FIFO_COUNT
                CP      7
                JP      Z, FUNC_SET_TEMPO
                CP      6
                JP      Z, FUNC_READ_AY
                CP      5
                JP      Z, FUNC_WRITE_AY
                CP      4
                JP      Z, FUNC_BBC_ENVEL
                CP      3
                JP      Z, FUNC_BBC_SOUND
                CP      2
                JP      Z, FUNC_READ_FM
                CP      1
                JP      Z, FUNC_WRITE_FM
                OR      A
                JP      Z, FUNC_PRESENCE
                POP     AF
                RET

COPY_STR:
                LD      A, (HL)
                LDI
                AND     A
                JR      NZ, COPY_STR
                RET

; ------------------------------------------------------------------------------
; E = 0 : FUNC_PRESENCE
; ------------------------------------------------------------------------------
FUNC_PRESENCE:
                POP     AF
                PUSH    DE
                LD      HL, DEVICE_NAME
                LD      DE, KFUNC
                CALL    COPY_STR
                CALL    GET_P1_SEG              ; A = segmento activo en Pagina 1
                LD      L, A
                LD      H, 0
                POP     DE
                LD      A, (DEVICE_ID)
                LD      BC, (DEVICE_VERSION)
                OR      A
                RET
; ------------------------------------------------------------------------------
; GET_P1_SEG: Devuelve en A el segmento de RAM mapeado en Pagina 1 (MSX-DOS 2)
; Consulta EXTBIO (D=4, E=2) una sola vez y cachea GET_P1 (tabla+21h) en P1.
; Elimina la dependencia de mapper.asm sin tocar CSRSW ni reservar Pagina 3.
; Preserva: IX, IY. Destruye: AF, BC, DE, HL.
; ------------------------------------------------------------------------------
GET_P1_SEG:
                LD      HL, (MAPPER_GET_P1)
                LD      A, H
                OR      L
                JR      NZ, GP1_CALL
                LD      A, (HOKVLD)
                BIT     0, A
                JR      Z, GP1_FAIL
                PUSH    IX
                PUSH    IY
                XOR     A                       ; A = 0 requerido por MSX-DOS 2 EXTBIO
                LD      HL, 0000h
                LD      DE, 0402h               ; D = 4 (Mapper), E = 2 (Get jump table)
                CALL    EXTBIO
                POP     IY
                POP     IX
                OR      A
                JR      Z, GP1_FAIL
                LD      A, H
                OR      L
                JR      Z, GP1_FAIL
                LD      DE, GET_P1_OFFSET       ; 21h = GET_P1 en la tabla del mapper
                ADD     HL, DE
                LD      (MAPPER_GET_P1), HL
GP1_CALL:
                JP      (HL)                    ; GET_P1 devuelve segmento P1 en A y RET
GP1_FAIL:
                XOR     A
                RET


; ------------------------------------------------------------------------------
; E = 1 : FUNC_WRITE_FM (0000h..0038h directo OPLL | 9000h..9FFFh puente SCC)
; ------------------------------------------------------------------------------
FUNC_WRITE_FM:
                PUSH    HL
                CALL    ENSURE_OPLL_SLOT
                JP      C, FW_ERR
                LD      A, I
                PUSH    AF
                DI
                POP     BC
                POP     HL
                POP     AF
                PUSH    AF
                PUSH    HL
                PUSH    BC

                LD      D, A                    ; D = valor
                LD      A, H
                OR      A
                JR      NZ, FW_CHK_SCC
                LD      A, L
                CP      39h
                JP      NC, FW_BAD_ADDR
                LD      E, D
                LD      D, A
                CALL    OPLL_WRITE
                JP      FW_OK

FW_CHK_SCC:
                CP      90h
                JP      C, FW_BAD_ADDR
                CP      0A0h
                JP      NC, FW_BAD_ADDR
                CP      98h
                JP      NZ, FW_OK
                LD      A, L
                CP      80h
                JP      C, FW_OK                ; 9800h..987Fh: ondas (no-op OK)
                CP      90h
                JP      NC, FW_OK
                SUB     80h                     ; 00h..0Fh
                LD      C, A
                LD      B, D
                LD      E, A
                LD      D, 0
                LD      HL, SCC_REG_SHADOW
                ADD     HL, DE
                LD      (HL), B
                LD      A, C
                CP      0Ah
                JR      C, FW_SCC_FREQ
                CP      0Fh
                JR      C, FW_SCC_VOL
                ; 988Fh -> Key-On/Off FM 0..4
                LD      C, 0
FW_EN_LP:
                LD      E, C
                LD      D, 0
                LD      HL, OPLL_REG_SHADOW + 20h
                ADD     HL, DE
                LD      A, (HL)
                BIT     0, B
                JR      Z, FW_EN_OFF
                OR      10h
                JR      FW_EN_WR
FW_EN_OFF:
                AND     0EFh
FW_EN_WR:
                LD      E, A
                LD      A, 20h
                ADD     A, C
                LD      D, A
                CALL    OPLL_WRITE
                SRL     B
                INC     C
                LD      A, C
                CP      5
                JR      C, FW_EN_LP
                JR      FW_OK

FW_SCC_VOL:
                SUB     0Ah
                LD      C, B
                ADD     A, 3
                CALL    SET_HW_VOL
                JR      FW_OK

FW_SCC_FREQ:
                SRL     A                       ; ch = 0..4
                LD      B, A
                ADD     A, A
                LD      E, A
                LD      D, 0
                LD      HL, SCC_REG_SHADOW
                ADD     HL, DE
                LD      E, (HL)
                INC     HL
                LD      A, (HL)
                AND     0Fh
                LD      D, A
                CALL    SCC_DIV_TO_OPLL         ; HL = packed FNUM/BLK
                LD      A, 0FFh
                CALL    OPLL_SET_FREQ

FW_OK:
                LD      D, 0                    ; 0 = OK (Carry=0)
                JR      FW_RESTORE
FW_BAD_ADDR:
                LD      D, 1                    ; 1 = error (Carry=1)
FW_RESTORE:
                POP     AF                      ; Restaura IFF2 en P/V
                JP      PO, FW_NEI
                EI
FW_NEI:
                POP     HL
                POP     AF                      ; Restaura A del llamador
                RR      D                       ; Carry = bit 0 de D (no altera A)
                RET

FW_ERR:
                POP     HL
                POP     AF
                SCF
                RET

; ------------------------------------------------------------------------------
; E = 2 : FUNC_READ_FM (shadow YM2413 0000h..0038h | SCC 9880h..988Fh)
; ------------------------------------------------------------------------------
FUNC_READ_FM:
                POP     AF
                PUSH    HL
                CALL    ENSURE_OPLL_SLOT
                JR      C, FR_ERR
                POP     HL                      ; Restaurar HL (destruido en 1a deteccion)
                PUSH    HL
                LD      A, H
                OR      A
                JR      NZ, FR_CHK_SCC
                LD      A, L
                CP      39h
                JR      NC, FR_ERR
                LD      DE, OPLL_REG_SHADOW
                LD      H, 0
                JR      FR_LOAD
FR_CHK_SCC:
                CP      90h
                JR      C, FR_ERR
                CP      0A0h
                JR      NC, FR_ERR
                CP      98h
                JR      NZ, FR_ZERO
                LD      A, L
                CP      80h
                JR      C, FR_ZERO
                CP      90h
                JR      NC, FR_ZERO
                SUB     80h
                LD      L, A
                LD      H, 0
                LD      DE, SCC_REG_SHADOW
FR_LOAD:
                ADD     HL, DE
                LD      A, (HL)
                POP     HL
                OR      A
                RET
FR_ZERO:
                POP     HL
                XOR     A
                RET
FR_ERR:
                POP     HL
                LD      A, 0FFh
                SCF
                RET

; ------------------------------------------------------------------------------
; SCC_DIV_TO_OPLL: divisor SCC 12-bit (DE) -> L=FNUM_lo, H=(BLK<<1)|b8
; Preserva: B (si se necesita), C. (aqui preserva BC)
; ------------------------------------------------------------------------------
SCC_DIV_TO_OPLL:
                PUSH    BC
                INC     DE
                LD      A, D
                OR      A
                JR      NZ, SDTO_N0
                LD      A, E
                CP      16
                JR      C, SDTO_MAX
SDTO_N0:
                LD      B, 3
SDTO_SHR:
                LD      A, D
                CP      2
                JR      C, SDTO_SHL
                SRL     D
                RR      E
                DEC     B
                JP      M, SDTO_MIN
                JR      SDTO_SHR
SDTO_SHL:
                LD      A, D
                OR      A
                JR      NZ, SDTO_DIV
                SLA     E
                RL      D
                INC     B
                LD      A, B
                CP      8
                JR      C, SDTO_SHL
SDTO_MAX:
                LD      HL, 0FFFh
                POP     BC
                RET
SDTO_MIN:
                LD      HL, 0120h               ; blk=0, fnum=288 (27.31 Hz)
                POP     BC
                RET
SDTO_DIV:
                PUSH    BC                      ; Guardar blk
                LD      BC, 0                   ; BC = cociente q
                LD      HL, 0120h               ; rem = 147456 >> 9 = 288
                LD      A, 10
SDTO_DLP:
                PUSH    AF
                OR      A
                SBC     HL, DE
                JR      NC, SDTO_SET1
                ADD     HL, DE
                OR      A
                JR      SDTO_SHQ
SDTO_SET1:
                SCF
SDTO_SHQ:
                RL      C
                RL      B
                ADD     HL, HL
                POP     AF
                DEC     A
                JR      NZ, SDTO_DLP
                OR      A
                SBC     HL, DE
                LD      L, C
                LD      H, B
                JR      C, SDTO_NORD
                INC     HL
SDTO_NORD:
                POP     BC                      ; B = blk
                LD      A, H
                CP      2
                JR      C, SDTO_PACK
                SRL     H
                RR      L
                JR      NC, SDTO_BUP
                INC     HL
SDTO_BUP:
                INC     B
                LD      A, B
                CP      8
                JR      NC, SDTO_MAX
SDTO_PACK:
                LD      A, B
                RLCA
                OR      H
                LD      H, A
                POP     BC
                RET

; ------------------------------------------------------------------------------
; FIFO_GET_PTR: HL = FIFO_BUF + (canal * 1024) + (indice * 8)
; ------------------------------------------------------------------------------
FIFO_GET_PTR:
                LD      L, B
                LD      H, 0
                ADD     HL, HL
                ADD     HL, HL
                ADD     HL, HL
                ADD     A, A
                ADD     A, A
                OR      H
                LD      H, A
                LD      DE, FIFO_BUF
                ADD     HL, DE
                RET

; ------------------------------------------------------------------------------
; E = 3 : FUNC_BBC_SOUND (API identica a soundbios.asm)
; ------------------------------------------------------------------------------
FUNC_BBC_SOUND:
                POP     AF
                PUSH    HL
                LD      A, (HL)
                AND     0Fh
                CP      15
                JP      Z, BBC_SET_TEMPO_CMD
                OR      A
                JR      NZ, BBC_CHK_NOT_NOISE
                LD      A, 3
BBC_CHK_NOT_NOISE:
                DEC     A
                CP      NUM_CHANS
                JP      NC, SOUND_IGNORE_CH0
                LD      C, A
                LD      B, 0
                LD      A, I
                PUSH    AF
                DI
                BIT     4, (HL)
                JR      Z, FIFO_CHECK_BUSY
                XOR     A
                LD      HL, FIFO_HEAD
                ADD     HL, BC
                LD      DE, NUM_CHANS
                LD      (HL), A
                ADD     HL, DE                  ; FIFO_TAIL[ch]
                LD      (HL), A
                ADD     HL, DE                  ; FIFO_COUNT[ch]
                LD      (HL), A
                JR      BBC_SND_PLAY_NOW
FIFO_CHECK_BUSY:
                LD      HL, CH_DUR_LO
                ADD     HL, BC
                LD      A, (HL)
                LD      HL, CH_DUR_HI
                ADD     HL, BC
                OR      (HL)
                JR      Z, BBC_SND_PLAY_NOW
                LD      HL, FIFO_COUNT
                ADD     HL, BC
                LD      A, (HL)
                CP      FIFO_MAX
                JR      NC, BBC_SND_DONE
                INC     (HL)
                LD      HL, FIFO_HEAD
                ADD     HL, BC
                LD      B, (HL)
                LD      A, B
                INC     A
                AND     FIFO_MASK
                LD      (HL), A
                LD      A, C
                CALL    FIFO_GET_PTR
                EX      DE, HL
                POP     AF
                POP     HL
                PUSH    HL
                PUSH    AF
                LD      BC, 8
                LDIR
                JR      BBC_SND_DONE
BBC_SND_PLAY_NOW:
                POP     AF
                POP     HL
                PUSH    HL
                PUSH    AF
                CALL    PLAY_NOTE_NOW
                JR      C, BBC_SND_ERR
BBC_SND_DONE:
                LD      D, 0
                JR      BBC_SND_EXIT
BBC_SND_ERR:
                LD      D, 1
BBC_SND_EXIT:
                POP     AF
                JP      PO, BBC_SND_NEI
                EI
BBC_SND_NEI:
                POP     HL
                XOR     A
                RR      D                       ; Carry = bit 0 de D
                RET     NC
                DEC     A                       ; A = 0FFh (preserva Carry=1)
                RET

BBC_SET_TEMPO_CMD:
                INC     HL
                INC     HL
                LD      A, (HL)
                OR      A
                JR      Z, BBC_PAUSE_CMD
                LD      (TEMPO_DIV), A
                LD      (TEMPO_CNT), A
                POP     HL
                XOR     A
                RET

BBC_PAUSE_CMD:
                INC     HL
                INC     HL
                LD      A, (HL)
                OR      A
                JR      Z, BBC_DO_RESUME
                LD      A, 1
BBC_DO_RESUME:
                LD      B, A
                LD      A, I
                PUSH    AF
                DI
                LD      A, B
                LD      (SND_PAUSED), A
                CALL    APPLY_PAUSE_VOL
                POP     AF
                JP      PO, BBC_PAUSE_NO_EI
                EI
BBC_PAUSE_NO_EI:
                POP     HL
                XOR     A
                RET

APPLY_PAUSE_VOL:
                LD      D, A
                LD      B, 0
APV_LOOP:
                LD      A, D
                OR      A
                LD      C, 0
                JR      NZ, APV_SET
                LD      E, B
                LD      HL, CH_VOL
                ADD     HL, DE
                LD      C, (HL)
APV_SET:
                LD      A, B
                CALL    SET_HW_VOL
                INC     B
                LD      A, B
                CP      NUM_CHANS
                JR      C, APV_LOOP
                RET

PLAY_NOTE_NOW:
                PUSH    HL
                XOR     A
                LD      (SND_IS_NOISE), A
                LD      A, (HL)
                AND     0Fh
                OR      A
                JR      NZ, BBC_NOT_NOISE
                LD      A, 1
                LD      (SND_IS_NOISE), A
                LD      A, 3
BBC_NOT_NOISE:
                DEC     A
                CP      NUM_CHANS
                JP      NC, SOUND_IGNORE_CH0
                LD      (SND_CH), A
                LD      C, A
                LD      B, 0
                PUSH    HL
                XOR     A
                LD      HL, CH_DUR_LO
                ADD     HL, BC
                LD      (HL), A
                LD      DE, NUM_CHANS
                ADD     HL, DE                  ; CH_DUR_HI[ch]
                LD      (HL), A
                LD      A, C
                CP      3
                JR      NC, PNN_NO_NOISE_WR
                LD      HL, CH_IS_NOISE
                ADD     HL, BC
                LD      A, (SND_IS_NOISE)
                LD      (HL), A
PNN_NO_NOISE_WR:
                POP     HL
                INC     HL
                INC     HL
                LD      C, (HL)
                INC     HL
                LD      B, (HL)
                ; B = amp_hi
                BIT     7, B
                JR      Z, AMP_NON_NEGATIVE
                LD      A, C
                NEG
                CP      16
                JR      C, FIXED_VOL_OK
                LD      A, 15
FIXED_VOL_OK:
                LD      (SND_VOL), A
                XOR     A
                JR      STORE_ENV_STATE
AMP_NON_NEGATIVE:
                LD      A, B
                OR      C
                JR      NZ, AMP_IS_ENVELOPE
                XOR     A
                LD      (SND_VOL), A
                JR      STORE_ENV_STATE
AMP_IS_ENVELOPE:
                LD      A, B
                OR      A
                JR      NZ, ENV_IDX_OOR         ; AMP >= 256 -> fuera de rango
                LD      A, C
                CP      MAX_ENVELOPES + 1
                JR      C, ENV_IDX_VALID
ENV_IDX_OOR:
                LD      A, 15
                LD      (SND_VOL), A
                XOR     A
                JR      STORE_ENV_STATE
ENV_IDX_VALID:
                PUSH    AF
                XOR     A
                LD      (SND_VOL), A
                POP     AF
STORE_ENV_STATE:
                PUSH    HL
                LD      (TMP_ENV), A
                LD      D, A
                LD      A, (SND_CH)
                LD      C, A
                LD      B, 0
                LD      HL, CH_VOL
                ADD     HL, BC
                LD      A, (SND_VOL)
                LD      (HL), A
                LD      A, D
                LD      DE, NUM_CHANS
                ADD     HL, DE                  ; CH_ENV[ch]
                LD      (HL), A
                LD      HL, CH_ENV_STEP
                ADD     HL, BC
                LD      (HL), 1
                XOR     A
                ADD     HL, DE                  ; CH_ENV_IDX[ch]
                LD      (HL), A
                ADD     HL, DE                  ; CH_ENV_AMP[ch]
                LD      (HL), A
                LD      HL, CH_P_SEC
                ADD     HL, BC
                LD      (HL), 0FFh
                ADD     HL, DE                  ; CH_P_CNT[ch]
                LD      (HL), A
                POP     HL
                INC     HL
                LD      E, (HL)
                INC     HL
                LD      D, (HL)
                PUSH    HL
                LD      A, (SND_CH)
                LD      C, A
                LD      B, 0
                LD      HL, CH_PITCH
                ADD     HL, BC
                LD      (HL), E
                POP     HL
                INC     HL
                LD      C, (HL)
                INC     HL
                LD      B, (HL)
                LD      A, B
                OR      C
                JR      NZ, CHECK_INF_DUR
                XOR     A
                LD      (SND_VOL), A
                LD      (SND_DUR_LO), A
                LD      (SND_DUR_HI), A
                LD      (TMP_ENV), A
                LD      A, (SND_CH)
                LD      C, A
                LD      B, 0
                LD      HL, CH_VOL
                ADD     HL, BC
                LD      (HL), 0                 ; Limpia CH_VOL/CH_ENV para PAUSE/RESUME
                LD      BC, NUM_CHANS
                ADD     HL, BC
                LD      (HL), 0
                JR      ROUTE_CHANNEL
CHECK_INF_DUR:
                BIT     7, B                    ; Cualquier duracion negativa (-1..) -> infinita
                JR      Z, CALC_TICKS_50HZ
                LD      HL, 0FFFFh
                JR      SAVE_TICKS_TEMP
CALC_TICKS_50HZ:
                LD      H, B
                LD      L, C
                ADD     HL, HL
                SRL     B
                RR      C
                ADD     HL, BC
                LD      A, H
                OR      L
                JR      NZ, SAVE_TICKS_TEMP
                INC     HL
SAVE_TICKS_TEMP:
                LD      (SND_DUR_LO), HL
ROUTE_CHANNEL:
                POP     HL
                LD      A, (SND_CH)
                CP      3
                JR      C, SOUND_TO_AY
                JP      SOUND_TO_FM
SOUND_IGNORE_CH0:
                POP     HL
                XOR     A
                RET

SOUND_TO_AY:
                PUSH    HL
                LD      A, (SND_IS_NOISE)
                OR      A
                JR      NZ, SOUND_TO_AY_NOISE
                LD      A, E
                CALL    PITCH_TO_AY_PERIOD
                LD      A, (SND_CH)
                ADD     A, A
                LD      C, A
                LD      A, L
                CALL    WRITE_AY_REG
                INC     C
                LD      A, H
                AND     0Fh
                CALL    WRITE_AY_REG
                LD      A, (SND_CH)
                ADD     A, 8
                LD      C, A
                LD      A, (SND_VOL)
                AND     0Fh
                CALL    WRITE_AY_REG
                LD      C, 7
                CALL    READ_AY_REG
                LD      E, A
                LD      A, (SND_CH)
                LD      B, A
                INC     B
                LD      A, 01h
AY_SHIFT_TONE:
                DEC     B
                JR      Z, AY_TONE_BIT_OK
                RLCA
                JR      AY_SHIFT_TONE
AY_TONE_BIT_OK:
                LD      D, A
                CPL
                AND     E
                LD      E, A
                LD      A, D
                RLCA
                RLCA
                RLCA
                OR      E
                AND     0BFh
                OR      80h
                CALL    WRITE_AY_REG
                JR      AY_COMMIT_AND_EXIT
SOUND_TO_AY_NOISE:
                LD      C, 6
                LD      A, E
                AND     1Fh
                CALL    WRITE_AY_REG
                LD      C, 10
                LD      A, (SND_VOL)
                AND     0Fh
                CALL    WRITE_AY_REG
                LD      C, 7
                CALL    READ_AY_REG
                AND     0DFh
                OR      04h
                AND     0BFh
                OR      80h
                CALL    WRITE_AY_REG
AY_COMMIT_AND_EXIT:
                CALL    COMMIT_CHANNEL_DUR
                POP     HL
                XOR     A
                RET

SOUND_TO_FM:
                PUSH    HL
                SUB     3
                LD      (SND_FM_CH), A
                PUSH    DE
                CALL    ENSURE_OPLL_SLOT
                POP     DE
                JR      C, SOUND_NO_FM
                LD      A, (SND_FM_CH)
                PUSH    DE
                CALL    OPLL_KEY_OFF
                POP     DE
                LD      HL, (SND_DUR_LO)
                LD      A, H
                OR      L
                JR      Z, FM_COMMIT_EXIT
                LD      A, (SND_VOL)
                LD      HL, TMP_ENV
                OR      (HL)
                JR      Z, FM_COMMIT_EXIT
                LD      A, E
                CALL    PITCH_TO_OPLL
                PUSH    HL
                LD      A, (SND_VOL)
                LD      C, A
                LD      A, (SND_CH)
                CALL    SET_HW_VOL
                POP     HL
                LD      A, (SND_FM_CH)
                LD      B, A
                LD      A, 10h                  ; Key-On = 1
                CALL    OPLL_SET_FREQ
FM_COMMIT_EXIT:
                CALL    COMMIT_CHANNEL_DUR
                POP     HL
                XOR     A
                RET
SOUND_NO_FM:
                POP     HL
                LD      A, 0FFh
                SCF
                RET

COMMIT_CHANNEL_DUR:
                LD      A, (SND_CH)
                LD      C, A
                LD      B, 0
                LD      HL, CH_DUR_LO
                ADD     HL, BC
                LD      A, (SND_DUR_LO)
                LD      (HL), A
                LD      C, NUM_CHANS
                ADD     HL, BC                  ; CH_DUR_HI[ch]
                LD      A, (SND_DUR_HI)
                LD      (HL), A
                RET

FUNC_BBC_ENVEL:
                POP     AF
                PUSH    HL
                LD      A, (HL)
                OR      A
                JR      Z, ENV_ERR
                CP      MAX_ENVELOPES + 1
                JR      NC, ENV_ERR
                DEC     A
                LD      HL, ENV_TABLE
                OR      A
                JR      Z, ENV_DEST_READY
                LD      B, A
                LD      DE, ENV_ENTRY_SIZE
ENV_ADDR_LOOP:
                ADD     HL, DE
                DJNZ    ENV_ADDR_LOOP
ENV_DEST_READY:
                EX      DE, HL
                POP     HL
                PUSH    HL
                LD      BC, ENV_ENTRY_SIZE
                LDIR
                POP     HL
                XOR     A
                RET
ENV_ERR:
                POP     HL
                LD      A, 0FFh
                SCF
                RET

FUNC_WRITE_AY:
                POP     AF
                LD      B, A
                LD      A, C
                CP      7
                LD      A, B
                JR      NZ, DO_WRITE_AY
                AND     0BFh
                OR      80h
DO_WRITE_AY:
                LD      B, A
                LD      A, I
                PUSH    AF
                DI
                LD      A, B
                CALL    WRITE_AY_REG
                POP     AF
                JP      PO, W_AY_EXIT
                EI
W_AY_EXIT:
                XOR     A
                RET

FUNC_READ_AY:
                POP     AF
                LD      A, I
                PUSH    AF
                DI
                CALL    READ_AY_REG
                LD      B, A
                POP     AF
                JP      PO, R_AY_EXIT
                EI
R_AY_EXIT:
                LD      A, B
                OR      A
                RET

FUNC_SET_TEMPO:
                POP     AF
                OR      A
                JR      Z, TEMPO_READ_ONLY
                LD      (TEMPO_DIV), A
                LD      (TEMPO_CNT), A
TEMPO_READ_ONLY:
                LD      A, (TEMPO_DIV)
                OR      A
                RET

FUNC_FIFO_COUNT:
                POP     AF
                PUSH    DE
                PUSH    HL
                AND     0Fh
                OR      A
                JR      NZ, FFC_NOT0
                LD      A, 3
FFC_NOT0:
                DEC     A
                CP      NUM_CHANS
                JR      NC, FFC_ERR
                LD      E, A
                LD      D, 0
                LD      HL, FIFO_COUNT
                ADD     HL, DE
                LD      A, (HL)
                POP     HL
                POP     DE
                OR      A
                RET
FFC_ERR:
                POP     HL
                POP     DE
                XOR     A
                SCF
                RET

WRITE_AY_REG:
                PUSH    AF
                LD      A, C
                AND     0Fh
                OUT     (AY_REG_PORT), A
                POP     AF
                OUT     (AY_WRITE_PORT), A
                RET

READ_AY_REG:
                LD      A, C
                AND     0Fh
                OUT     (AY_REG_PORT), A
                IN      A, (AY_READ_PORT)
                RET

ENSURE_OPLL_SLOT:
                LD      A, (OPLL_SEARCHED)
                OR      A
                JR      NZ, CHK_OPLL_SLOT
                CALL    FIND_OPLL_SLOT
                LD      A, 1
                LD      (OPLL_SEARCHED), A
CHK_OPLL_SLOT:
                LD      A, (OPLL_SLOT_ID)
                CP      0FFh
                JR      Z, NO_OPLL_SLOT
                OR      A
                RET
NO_OPLL_SLOT:
                SCF
                RET

FIND_OPLL_SLOT:
                LD      A, I
                PUSH    AF
                PUSH    IX
                PUSH    IY
                DI

                ; Guardar slot real activo en P1 (0A8h/EXPTBL/SLTTBL) en RAM de P1
                CALL    GET_CUR_SLOT_P1
                LD      (ORIG_P1_SLOT), A

                ; Detectar R800 (MULUW HL,BC = ED C3; NOP en Z80)
                LD      HL, 2
                LD      BC, 3
                DB      0EDh, 0C3h
                LD      A, L
                SUB     2
                JR      Z, FOS_Z80
                LD      A, 1
                LD      (OPLL_CPU_R800), A
                LD      A, 24
                LD      (OPLL_WAIT_REG), A
                LD      A, 110
                LD      (OPLL_WAIT_DAT), A
                JR      FOS_SCAN
FOS_Z80:
                XOR     A
                LD      (OPLL_CPU_R800), A
                LD      A, 2
                LD      (OPLL_WAIT_REG), A
                LD      A, 10                   ; Seguro en Z80 3.58 MHz y MSX2+ 5.37 MHz
                LD      (OPLL_WAIT_DAT), A
FOS_SCAN:
                LD      B, 0
FOS_PRIM:
                LD      HL, EXPTBL
                LD      E, B
                LD      D, 0
                ADD     HL, DE
                BIT     7, (HL)
                JR      NZ, FOS_EXP
                LD      A, B
                CALL    TEST_SLOT_OPLL
                JR      NC, FOS_FOUND
                JR      FOS_NEXT
FOS_EXP:
                LD      C, 0
FOS_SEC:
                LD      A, C
                RLCA
                RLCA
                AND     0Ch
                OR      B
                OR      80h
                CALL    TEST_SLOT_OPLL
                JR      NC, FOS_FOUND
                INC     C
                LD      A, C
                CP      4
                JR      C, FOS_SEC
FOS_NEXT:
                INC     B
                LD      A, B
                CP      4
                JR      C, FOS_PRIM
                LD      A, 0FFh
                LD      (OPLL_SLOT_ID), A
                LD      D, 1                    ; 1 = no encontrado (Carry=1)
                JR      FOS_EXIT
FOS_FOUND:
                LD      (OPLL_SLOT_ID), A
                LD      HL, OPLL_EN_ADDR
                CALL    STK_RDSLT
                CP      0FFh                    ; Bus flotante (7FF6h W/O en clones)?
                JR      NZ, FOS_EN_MASK
                XOR     A
FOS_EN_MASK:
                AND     0EFh                    ; Bit 4=0 (no deshabilitar ROM FM-PAC)
                OR      01h                     ; Bit 0=1 (habilitar puertos 7Ch/7Dh)
                LD      E, A
                LD      A, (OPLL_SLOT_ID)
                LD      HL, OPLL_EN_ADDR
                CALL    STK_WRSLT
                LD      D, 0Eh
                LD      E, 0
                CALL    OPLL_WRITE
                LD      HL, OPLL_USER_PATCH
                LD      D, 0
FOS_PATCH:
                LD      E, (HL)
                CALL    OPLL_WRITE
                INC     HL
                INC     D
                LD      A, D
                CP      8
                JR      C, FOS_PATCH
                LD      C, 0
FOS_MUTE:
                LD      A, C
                CALL    OPLL_KEY_OFF
                INC     C
                LD      A, C
                CP      NUM_FM_CH
                JR      C, FOS_MUTE
                LD      D, 0                    ; 0 = OK (Carry=0)
FOS_EXIT:
                POP     IY
                POP     IX
                POP     AF
                JP      PO, FOS_NEI
                EI
FOS_NEI:
                RR      D                       ; Carry = bit 0 de D
                RET

TEST_SLOT_OPLL:
                LD      HL, ORIG_P1_SLOT
                CP      (HL)                    ; Saltar nuestro propio slot RAM en P1
                JR      Z, TSO_NO_EARLY
                PUSH    BC
                LD      (TMP_SLOT), A
                LD      HL, SIG_OPLL
                LD      DE, OPLL_ID_ADDR        ; 401Ch..401Fh ("OPLL")
                LD      B, 4
TSO_LP:
                PUSH    BC
                PUSH    DE
                PUSH    HL
                LD      A, (TMP_SLOT)
                EX      DE, HL
                CALL    STK_RDSLT
                POP     HL
                CP      (HL)
                POP     DE
                POP     BC
                JR      NZ, TSO_FAIL
                INC     HL
                INC     DE
                DJNZ    TSO_LP
                LD      A, (TMP_SLOT)
                POP     BC
                OR      A                       ; Carry = 0 (YM2413 confirmado)
                RET
TSO_FAIL:
                POP     BC
TSO_NO_EARLY:
                SCF
                RET

; ------------------------------------------------------------------------------
; GET_CUR_SLOT_P1: Lee el Slot ID actualmente mapeado en Pagina 1 (4000h..7FFFh)
; Salida: A = Slot ID (00h..03h o 80h|sub<<2|pri). Destruye: AF, BC, HL.
; ------------------------------------------------------------------------------
GET_CUR_SLOT_P1:
                IN      A, (0A8h)
                RRCA
                RRCA
                AND     03h
                LD      C, A
                LD      B, 0
                LD      HL, EXPTBL
                ADD     HL, BC
                BIT     7, (HL)
                LD      A, C
                RET     Z
                LD      HL, SLTTBL
                ADD     HL, BC
                LD      A, (HL)
                AND     0Ch                     ; Bits 3..2 ya corresponden a P1
                OR      80h
                OR      C
                RET

; ------------------------------------------------------------------------------
; STK_RDSLT / STK_WRSLT: Acceso inter-slot a Pagina 1 via trampolin efimero
; de 18 bytes en la pila (SP). 0 bytes reservados en Pagina 3.
; Invoca RDSLT (000Ch) o WRSLT (0014h) y restaura ORIG_P1_SLOT via ENASLT (0024h).
; Llamar siempre con DI activo. Destruye: BC, DE, HL, F (A = dato leido).
; ------------------------------------------------------------------------------
STK_RDSLT:
                LD      C, RDSLT                ; 0Ch
                JR      STK_SLOT_OP
STK_WRSLT:
                LD      C, WRSLT                ; 14h
STK_SLOT_OP:
                PUSH    AF                      ; [S0-2] A=slot
                PUSH    DE                      ; [S0-4] E=valor (WRSLT)
                PUSH    HL                      ; [S0-6] HL=dir en P1
                LD      HL, 0FFEEh              ; -18: reserva 18 B efimeros en pila
                ADD     HL, SP
                LD      SP, HL                  ; SP = S0-24 (base trampolin)
                EX      DE, HL                  ; DE = base trampolin
                LD      A, C                    ; A = 0Ch (RDSLT) o 14h (WRSLT)
                LD      HL, TRAMP_TMPL
                LD      BC, 18
                LDIR                            ; Copia 18 B al bloque en pila
                LD      HL, 1
                ADD     HL, SP                  ; HL = trampolin+1 (lo de CALL)
                LD      (HL), A                 ; Parchea 000Ch o 0014h
                LD      DE, 5
                ADD     HL, DE                  ; HL = trampolin+6 (imm8 LD A,n)
                LD      A, (ORIG_P1_SLOT)
                LD      (HL), A                 ; Parchea ORIG_P1_SLOT
                LD      HL, 18
                ADD     HL, SP                  ; HL = S0-6 (HL_orig)
                LD      C, (HL)
                INC     HL
                LD      B, (HL)                 ; BC = HL_orig
                INC     HL
                LD      E, (HL)                 ; E = E_orig
                INC     HL
                INC     HL
                INC     HL
                LD      A, (HL)                 ; A = slot destino
                LD      HL, 0
                ADD     HL, SP                  ; HL = S0-24 (base trampolin)
                PUSH    HL                      ; Apilar direccion de entrada
                LD      H, B
                LD      L, C                    ; HL = HL_orig
                RET                             ; Salta al trampolin en pila

STK_CLEANUP:
                LD      HL, 24                  ; 18 B trampolin + 6 B args
                ADD     HL, SP
                LD      SP, HL                  ; Restaura SP = S0 sin alterar A
                RET

TRAMP_TMPL:
                DEFB    0CDh, 0Ch, 00h          ; +0:  CALL RDSLT/WRSLT (parcheado en +1)
                DEFB    0F3h                    ; +3:  DI
                DEFB    0F5h                    ; +4:  PUSH AF
                DEFB    3Eh, 00h                ; +5:  LD A, ORIG_P1_SLOT (parcheado en +6)
                DEFB    26h, 40h                ; +7:  LD H, 40h (Pagina 1)
                DEFB    0CDh, 24h, 00h          ; +9:  CALL ENASLT
                DEFB    0F3h                    ; +12: DI
                DEFB    0F1h                    ; +13: POP AF
                DEFB    0C3h                    ; +14: JP STK_CLEANUP
                DEFW    STK_CLEANUP             ; +15..+16
                DEFB    00h                     ; +17: NOP (alineado 18 B)

SIG_OPLL:           DEFM "OPLL"
OPLL_USER_PATCH:    DB 21h, 21h, 1Ch, 15h, 0F0h, 0F0h, 0Ah, 0Ah

; YM2413 (3.579545 MHz) 1 octava (48x2 = 96 B): [FNUM_lo, (BLK<<1)|b8]
OPLL_OCT_LUT:
                DB      41h,05h, 46h,05h, 4Ah,05h, 4Fh,05h, 54h,05h, 59h,05h, 5Eh,05h, 63h,05h    ; r= 0.. 7
                DB      68h,05h, 6Dh,05h, 73h,05h, 78h,05h, 7Eh,05h, 83h,05h, 89h,05h, 8Eh,05h    ; r= 8..15
                DB      94h,05h, 9Ah,05h, 0A0h,05h, 0A6h,05h, 0ACh,05h, 0B3h,05h, 0B9h,05h, 0BFh,05h    ; r=16..23
                DB      0C6h,05h, 0CCh,05h, 0D3h,05h, 0DAh,05h, 0E1h,05h, 0E8h,05h, 0EFh,05h, 0F6h,05h    ; r=24..31
                DB      0FDh,05h, 02h,07h, 06h,07h, 0Ah,07h, 0Eh,07h, 12h,07h, 16h,07h, 1Ah,07h    ; r=32..39
                DB      1Eh,07h, 22h,07h, 26h,07h, 2Bh,07h, 2Fh,07h, 33h,07h, 38h,07h, 3Ch,07h    ; r=40..47

; AY-3-8910 / SCC (111860.78 Hz) 1 octava (48x2 = 96 B): [TP_lo, TP_hi]
AY_OCT_LUT:
                DB      97h,03h, 8Ah,03h, 7Dh,03h, 70h,03h, 64h,03h, 57h,03h, 4Bh,03h, 3Fh,03h    ; r= 0.. 7
                DB      33h,03h, 27h,03h, 1Ch,03h, 10h,03h, 05h,03h, 0FAh,02h, 0EFh,02h, 0E4h,02h    ; r= 8..15
                DB      0DAh,02h, 0CFh,02h, 0C5h,02h, 0BBh,02h, 0B1h,02h, 0A7h,02h, 9Dh,02h, 93h,02h    ; r=16..23
                DB      8Ah,02h, 81h,02h, 77h,02h, 6Eh,02h, 65h,02h, 5Dh,02h, 54h,02h, 4Bh,02h    ; r=24..31
                DB      43h,02h, 3Bh,02h, 33h,02h, 2Ah,02h, 23h,02h, 1Bh,02h, 13h,02h, 0Bh,02h    ; r=32..39
                DB      04h,02h, 0FCh,01h, 0F5h,01h, 0EEh,01h, 0E7h,01h, 0E0h,01h, 0D9h,01h, 0D2h,01h    ; r=40..47

MAPPER_GET_P1:      DEFW 0              ; Puntero cacheado a GET_P1 (tabla+21h)
SND_DUR_LO:         DB 0
SND_DUR_HI:         DB 0
SND_IS_NOISE:       DB 0
OPLL_WAIT_REG:      DB 2
OPLL_WAIT_DAT:      DB 10
TMP_ENV:            DB 0
TEMPO_DIV:          DB 1
SND_PAUSED:         DB 0
TEMPO_CNT:          DB 1
TCK_DO_DUR:         DB 0

CH_ENV_STEP:        DEFS NUM_CHANS, 0
CH_ENV_IDX:         DEFS NUM_CHANS, 0
CH_ENV_AMP:         DEFS NUM_CHANS, 0
CH_PITCH:           DEFS NUM_CHANS, 0
CH_IS_NOISE:        DEFS 3, 0                   ; Solo canales AY 0..2 pueden ser ruido
CH_P_SEC:           DEFS NUM_CHANS, 0
CH_P_CNT:           DEFS NUM_CHANS, 0
FIFO_HEAD:          DEFS NUM_CHANS, 0
FIFO_TAIL:          DEFS NUM_CHANS, 0
FIFO_COUNT:         DEFS NUM_CHANS, 0
OPLL_REG_SHADOW:    DEFS 39h, 0
SCC_REG_SHADOW:     DEFS 10h, 0

ENV_TABLE:          DEFS MAX_ENVELOPES * ENV_ENTRY_SIZE, 0
FIFO_BUF:           DEFS NUM_CHANS * FIFO_MAX * 8, 0

END_OF_DEVICE_HANDLER:
