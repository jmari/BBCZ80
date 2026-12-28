; ==============================================================================
; soundbios.asm (SOUND.LIB) - Driver de audio (Konami SCC + PSG AY-3-8910)
; Ensamblado objetivo: z88dk-z80asm (ORG 4000h, Pagina 1) para MSX-DOS 2
; ==============================================================================

KFUNC           EQU 0F88Fh      ; Area de trabajo en Pagina 3 para nombre opcional
ENASLT          EQU 0024h       ; BIOS: A = SlotID (Fxxx), H = Pagina (80h = P2)
EXPTBL          EQU 0FCC1h      ; Tabla de slots expandidos (4 bytes: 0..3)
SLTTBL          EQU 0FCC5h      ; Subslots activos por slot primario (4 bytes)
RAMAD2          EQU 0F343h      ; Slot de RAM de MSX-DOS 2 para Pagina 2
HOKVLD          EQU 0FB20h      ; Flag de validacion Extended BIOS (bit 0)
EXTBIO          EQU 0FFCAh      ; Vector de salto Extended BIOS
GET_P1_OFFSET   EQU 21h         ; Offset GET_P1 en tabla del mapper DOS2

; Puertos del PSG (AY-3-8910 / YM2149) en MSX
AY_REG_PORT     EQU 0A0h        ; Seleccion de registro (0..15)
AY_WRITE_PORT   EQU 0A1h        ; Escritura en registro seleccionado
AY_READ_PORT    EQU 0A2h        ; Lectura de registro seleccionado

; Direcciones del SCC en Pagina 2 (8000h..BFFFh)
SCC_BANK0       EQU 9000h       ; Seleccion de banco / control en P2
SCC_DATA        EQU 9800h       ; Formas de onda (9800h..987Fh) / ventana SCC
SCC_REG_FREQ    EQU 9880h       ; Frecuencias de 12 bits (2 bytes por canal)
SCC_REG_VOL     EQU 988Ah       ; Volumenes de 4 bits (1 byte por canal)
SCC_REG_ENABLE  EQU 988Fh       ; Habilitacion de canales A..E (bits 0..4)

; Funciones expuestas mediante EXTBIO (D = DEVICE_ID = 151, E = funcion):
;   E = 0 : FUNC_PRESENCE  -> A = ID, BC = version, L = segmento en P1
;   E = 1 : FUNC_WRITE_SCC -> Escribe A en direccion SCC (HL), Carry=0 OK / 1 error
;   E = 2 : FUNC_READ_SCC  -> Lee byte desde direccion SCC (HL) en A, Carry=0 OK / 1 error
;   E = 3 : FUNC_BBC_SOUND -> Lee 4 palabras (8 bytes) desde buffer en HL (ch, amp, pitch, dur)
;                             Canal 15 = tempo (SOUND 15, div, 0, 0) o pausa (SOUND 15, 0, 1/0, 0)
;   E = 4 : FUNC_BBC_ENVEL -> Guarda 14 bytes de envolvente BBC BASIC desde buffer en HL
;   E = 5 : FUNC_WRITE_AY  -> Escribe A en registro AY (C = 0..13)
;   E = 6 : FUNC_READ_AY   -> Lee registro AY (C = 0..13) en A
;   E = 7 : FUNC_SET_TEMPO -> A = divisor tempo (1..255; 0 = consultar actual), devuelve A
;   E = 8 : FUNC_FIFO_COUNT-> A = canal BBC (0..8), devuelve A = notas en cola (0..128)

MAX_ENVELOPES   EQU 64          ; 64 envolventes 
ENV_ENTRY_SIZE  EQU 14
NUM_CHANS       EQU 8
ENV_ENTRY_BYTES EQU 14          ; 14 bytes por definicion de ENVELOPE
FIFO_MAX        EQU 128         ; 128 notas en cola por canal (potencia de 2)
FIFO_MASK       EQU 127         ; Mascara para indice circular (0..127)

    ORG 4000h

START_OF_DEVICE_HANDLER:
                JR      EXEC_SCC_FUNCTION_ABS   ; +0 (4000h..4001h)
DEVICE_ID:      DEFB    151                     ; +2 (4002h)
DEVICE_NAME:    DEFM    "SCC+AY Audio Driver", 0 ; +3..+16h (20 bytes)
DEVICE_VERSION: DEFW    0002h                   ; +17h..+18h (4017h..4018h)
EXEC_SCC_FUNCTION_ABS:
                JP      EXEC_SCC_FUNCTION       ; +19h..+1Bh (4019h..401Bh)

; Variables internas del driver (fijas en cabecera para no desplazar TICK_CHANNELS_P1)
SCC_SLOT_ID:    DB 0FFh                         ; 401Ch
SCC_SEARCHED:   DB 0                            ; 401Dh
SAVED_SLOT_P2:  DB 0                            ; 401Eh
SCC_READ_TEMP:  DB 0                            ; 401Fh
SND_CH:         DB 0                            ; 4020h
SND_VOL:        DB 0                            ; 4021h
SND_SCC_CH:     DB 0                            ; 4022h
SND_AMP_HI:     DB 0                            ; 4023h

; Estado por canal (8 canales: 0..2 AY, 3..7 SCC) -> 4024h..4053h (48 bytes)
CH_DUR_LO:      DEFS NUM_CHANS, 0               ; Duracion restante (byte bajo, 0 = inactivo)
CH_DUR_HI:      DEFS NUM_CHANS, 0               ; Duracion restante (byte alto)
CH_VOL:         DEFS NUM_CHANS, 0               ; Volumen hardware actual (0..15)
CH_ENV:         DEFS NUM_CHANS, 0               ; N envolvente activa (0 = ninguna, 1..MAX_ENVELOPES)
CH_ENV_STEP:    DEFS NUM_CHANS, 0               ; Contador de ticks hasta el siguiente paso de envolvente
CH_ENV_IDX:     DEFS NUM_CHANS, 0               ; Fase ADSR actual (0=Atk, 1=Dec, 2=Sus, 3=Rel)

; ------------------------------------------------------------------------------
; TICK_CHANNELS_P1  (Direccion EXACTA: 4054h, alineada con fmbios.asm)
; Ejecutada por AUDIO_ISR_P0 con el segmento del driver ya activo en Pagina 1.
; Gestiona divisor de tempo, cuenta atras de duracion, cola FIFO (128 notas/ch)
; y envolventes BBC BASIC completas (ADSR + modulacion de tono en 3 secciones).
; Preserva IX, IY y el estado de Pagina 1; restaura Pagina 2 (RAMAD2) si toca SCC.
; ------------------------------------------------------------------------------
TICK_CHANNELS_P1:
                LD      A, (SND_PAUSED)
                OR      A
                RET     NZ                      ; En pausa: congelar duraciones, FIFO y envolventes

                PUSH    IX

                ; Pre-escalador de tempo global para duraciones y cola FIFO
                ; (las envolventes siguen corriendo a 50 Hz en cada interrupcion)
                LD      HL, TEMPO_CNT
                DEC     (HL)
                LD      A, 0
                JR      NZ, TCK_TEMPO_HOLD
                LD      A, (TEMPO_DIV)
                OR      A
                JR      NZ, TCK_TEMPO_RELOAD
                INC     A                       ; Proteccion contra divisor 0 -> 1
TCK_TEMPO_RELOAD:
                LD      (HL), A
                LD      A, 1                    ; 1 = este tick decrementa duracion
TCK_TEMPO_HOLD:
                LD      (TCK_DO_DUR), A

                LD      B, 0                    ; B = indice de canal (0..7)

TCK_LOOP:
                ; Leer duracion restante de 16 bits: CH_DUR_LO(B) / CH_DUR_HI(B)
                LD      E, B
                LD      D, 0
                LD      HL, CH_DUR_LO
                ADD     HL, DE
                LD      C, (HL)                 ; C = dur_lo

                LD      HL, CH_DUR_HI
                ADD     HL, DE
                LD      A, (HL)                 ; A = dur_hi
                OR      C
                JR      NZ, TCK_CHAN_ACTIVE

                ; Duracion == 0: comprobar si esta en fase RELEASE (CH_ENV_IDX == 3)
                LD      HL, CH_ENV_IDX
                ADD     HL, DE
                LD      A, (HL)
                CP      3
                JP      Z, TCK_ACTIVE_ENV       ; Sigue en Release hasta llegar a vol 0
                JP      TCK_NEXT_CHAN           ; Canal completamente inactivo

TCK_CHAN_ACTIVE:
                ; Duracion infinita (FFFFh): no decrementar nunca, solo envolvente
                LD      A, (HL)
                AND     C
                CP      0FFh
                JP      Z, TCK_ACTIVE_ENV

                ; Si en este tick no toca descontar duracion por TEMPO_DIV, solo envolvente
                LD      A, (TCK_DO_DUR)
                OR      A
                JP      Z, TCK_ACTIVE_ENV

                ; Decrementar duracion de 16 bits sin alterar B (indice de canal)
                LD      A, C
                SUB     1                       ; Actualiza Carry si dur_lo era 0
                LD      C, A                    ; C = nuevo dur_lo
                LD      A, (HL)                 ; A = dur_hi original (HL = CH_DUR_HI + B)
                SBC     A, 0                    ; A = nuevo dur_hi
                LD      (HL), A                 ; Guarda dur_hi

                LD      HL, CH_DUR_LO
                ADD     HL, DE
                LD      (HL), C                 ; Guarda dur_lo

                ; Si sigue > 0 tras decrementar, procesar envolvente
                OR      C
                JP      NZ, TCK_ACTIVE_ENV

                ; --- Fin de nota: comprobar si hay siguiente nota en la cola FIFO ---
                LD      HL, FIFO_COUNT
                ADD     HL, DE
                LD      A, (HL)
                OR      A
                JR      NZ, TCK_POP_FIFO        ; Hay nota en cola -> lanzarla ya

                ; Cola vacia: si usa envolvente y amplitud > 0, entrar en RELEASE (fase 3)
                LD      HL, CH_ENV
                ADD     HL, DE
                LD      A, (HL)
                OR      A
                JR      Z, TCK_MUTE_CHAN        ; Sin envolvente -> silenciar directo

                LD      HL, CH_ENV_AMP
                ADD     HL, DE
                LD      A, (HL)
                OR      A
                JR      Z, TCK_MUTE_CHAN        ; Ya estaba en 0 -> silenciar directo

                LD      HL, CH_ENV_IDX
                ADD     HL, DE
                LD      (HL), 3                 ; Fase 3 = RELEASE
                JP      TCK_ACTIVE_ENV

TCK_POP_FIFO:
                ; --- Sacar siguiente nota de FIFO y reproducirla ---
                DEC     (HL)                    ; FIFO_COUNT[ch]--
                LD      HL, FIFO_TAIL
                ADD     HL, DE
                LD      C, (HL)                 ; C = indice TAIL actual (0..127)
                LD      A, C
                INC     A
                AND     FIFO_MASK
                LD      (HL), A                 ; FIFO_TAIL[ch] = (TAIL + 1) & 127

                PUSH    BC                      ; Guarda B (indice de canal del bucle)
                LD      A, B                    ; A = canal (0..7)
                LD      B, C                    ; B = indice TAIL (0..127)
                CALL    FIFO_GET_PTR            ; HL = puntero a los 8 bytes en FIFO_BUF
                CALL    PLAY_NOTE_NOW           ; Lanza la siguiente nota (DI ya activo)
                POP     BC                      ; Restaura B (indice de canal)
                JP      TCK_NEXT_CHAN

TCK_MUTE_CHAN:
                ; --- Silenciar canal y limpiar estado de envolvente ---
                LD      E, B
                LD      D, 0
                XOR     A
                LD      HL, CH_VOL
                ADD     HL, DE
                LD      (HL), A

                LD      HL, CH_ENV
                ADD     HL, DE
                LD      (HL), A

                LD      HL, CH_ENV_STEP
                ADD     HL, DE
                LD      (HL), A

                LD      HL, CH_ENV_IDX
                ADD     HL, DE
                LD      (HL), A

                LD      HL, CH_ENV_AMP
                ADD     HL, DE
                LD      (HL), A

                LD      A, B                    ; A = canal (0..7)
                LD      C, 0                    ; C = volumen 0
                CALL    SET_HW_VOL
                JP      TCK_NEXT_CHAN

; ------------------------------------------------------------------------------
; Motor completo de ENVELOPE BBC BASIC (ADSR + modulacion de tono en 3 secciones)
; Entrada: B = canal (0..7)
; Estructura de (IX+0..13):
;   +0: N     +1: T (bits 0..6 = paso 1/100s, bit 7 = 1 sin repeticion de tono)
;   +2: PI1   +3: PI2   +4: PI3   (incremento de tono con signo por paso)
;   +5: PN1   +6: PN2   +7: PN3   (numero de pasos por seccion de tono)
;   +8: AA    +9: AD    +10: AS   +11: AR  (variacion de amplitud por paso)
;   +12: ALA  +13: ALD            (niveles objetivo Attack y Decay, 0..126)
; ------------------------------------------------------------------------------
TCK_ACTIVE_ENV:
                LD      E, B
                LD      D, 0
                LD      HL, CH_ENV
                ADD     HL, DE
                LD      A, (HL)                 ; A = envolvente (0 = fija, 1..MAX_ENVELOPES)
                OR      A
                JP      Z, TCK_NEXT_CHAN
                CP      MAX_ENVELOPES + 1
                JP      NC, TCK_NEXT_CHAN       ; Ignora indices fuera de rango

                ; Calcular direccion en ENV_TABLE: ENV_TABLE + (env - 1) * 14
                LD      HL, ENV_TABLE
                DEC     A                       ; Z=1 si era la envolvente 1
                JR      Z, TCK_ENV_READY

                LD      C, A
                LD      DE, ENV_ENTRY_BYTES
TCK_MUL_ENV:
                ADD     HL, DE
                DEC     C
                JR      NZ, TCK_MUL_ENV

TCK_ENV_READY:
                PUSH    HL
                POP     IX                      ; IX = puntero a los 14 bytes de la envolvente

                ; Temporizador de paso T (1/100s -> ticks a 50Hz: ((T & 7Fh) + 1) >> 1, min 1)
                LD      E, B
                LD      D, 0
                LD      HL, CH_ENV_STEP
                ADD     HL, DE
                DEC     (HL)
                JP      NZ, TCK_NEXT_CHAN       ; Aun no toca ejecutar paso de envolvente

                ; Recargar CH_ENV_STEP desde (IX+1)
                LD      A, (IX+1)
                AND     7Fh
                INC     A
                SRL     A                       ; Convierte 1/100s -> ticks de 20ms (50Hz)
                JR      NZ, TCK_STEP_OK
                INC     A                       ; Minimo 1 tick
TCK_STEP_OK:
                LD      (HL), A

                ; ==============================================================
                ; A) ENVOLVENTE DE AMPLITUD ADSR (escala BBC 0..126 -> HW 0..15)
                ; ==============================================================
                LD      HL, CH_ENV_IDX
                ADD     HL, DE
                LD      A, (HL)                 ; A = fase actual (0=Atk, 1=Dec, 2=Sus, 3=Rel)
                OR      A
                JR      Z, ENV_PHASE_ATK
                DEC     A
                JR      Z, ENV_PHASE_DEC
                DEC     A
                JP      Z, ENV_PHASE_SUS
                JP      ENV_PHASE_REL

; --- Fase 0: ATTACK (AA hacia ALA) ---
ENV_PHASE_ATK:
                LD      C, (IX+8)               ; C = AA (con signo)
                LD      A, C
                OR      A
                JR      NZ, ENV_ATK_RUN
                ; AA == 0 -> pasar directo a Decay
                LD      (HL), 1
                JR      ENV_PHASE_DEC
ENV_ATK_RUN:
                LD      A, (IX+12)              ; Target = ALA (0..126)
                CP      127
                JR      C, ENV_ATK_T_OK
                LD      A, 126
ENV_ATK_T_OK:
                LD      L, A                    ; L = target ALA
                CALL    ENV_STEP_AMP_TARGET     ; A = nueva amp; Carry=1 si alcanzo target
                JP      NC, ENV_APPLY_VOL
                LD      HL, CH_ENV_IDX
                ADD     HL, DE
                LD      (HL), 1                 ; Pasa a fase 1 (Decay)
                JP      ENV_APPLY_VOL

; --- Fase 1: DECAY (AD hacia ALD) ---
ENV_PHASE_DEC:
                LD      C, (IX+9)               ; C = AD (con signo)
                LD      A, C
                OR      A
                JR      NZ, ENV_DEC_RUN
                ; AD == 0 -> pasar directo a Sustain
                LD      HL, CH_ENV_IDX
                ADD     HL, DE
                LD      (HL), 2
                JR      ENV_PHASE_SUS
ENV_DEC_RUN:
                LD      A, (IX+13)              ; Target = ALD (0..126)
                CP      127
                JR      C, ENV_DEC_T_OK
                LD      A, 126
ENV_DEC_T_OK:
                LD      L, A                    ; L = target ALD
                CALL    ENV_STEP_AMP_TARGET     ; A = nueva amp; Carry=1 si alcanzo target
                JP      NC, ENV_APPLY_VOL
                LD      HL, CH_ENV_IDX
                ADD     HL, DE
                LD      (HL), 2                 ; Pasa a fase 2 (Sustain)
                JP      ENV_APPLY_VOL

; --- Fase 2: SUSTAIN (AS mientras dura la nota) ---
ENV_PHASE_SUS:
                LD      C, (IX+10)              ; C = AS (con signo, normalmente <= 0)
                LD      A, C
                OR      A
                JP      Z, ENV_DO_PITCH         ; AS == 0 -> volumen constante
                LD      L, 0                    ; Target limite inferior = 0
                BIT     7, C
                JR      NZ, ENV_SUS_STEP
                LD      L, 126                  ; Si AS > 0, limite superior = 126
ENV_SUS_STEP:
                CALL    ENV_STEP_AMP_TARGET     ; A = nueva amp (0..126)
                JP      ENV_APPLY_VOL

; --- Fase 3: RELEASE (AR tras acabar duracion hasta llegar a 0) ---
ENV_PHASE_REL:
                LD      C, (IX+11)              ; C = AR (con signo, debe ser < 0)
                BIT     7, C
                JP      Z, TCK_MUTE_CHAN        ; AR >= 0 -> silenciar inmediato (evita cuelgue)
                LD      L, 0                    ; Target = 0
                CALL    ENV_STEP_AMP_TARGET     ; A = nueva amp (0..126)
                OR      A
                JP      Z, TCK_MUTE_CHAN        ; Llego a 0 -> fin de Release, apagar canal

ENV_APPLY_VOL:
                ; Guardar amplitud interna (0..126) y aplicar volumen HW (amp >> 3 = 0..15)
                LD      HL, CH_ENV_AMP
                ADD     HL, DE
                LD      (HL), A
                SRL     A
                SRL     A
                SRL     A                       ; A = volumen hardware (0..15)
                LD      C, A
                LD      HL, CH_VOL
                ADD     HL, DE
                CP      (HL)                    ; Solo escribir al chip si cambio el volumen
                JP      Z, ENV_DO_PITCH
                LD      (HL), A
                LD      A, B                    ; A = canal (0..7)
                CALL    SET_HW_VOL

                ; ==============================================================
                ; B) MODULACION DE TONO (PI1..PI3, PN1..PN3 y bit 7 de T)
                ; ==============================================================
ENV_DO_PITCH:
                LD      E, B
                LD      D, 0
                LD      HL, CH_P_SEC
                ADD     HL, DE
                LD      A, (HL)                 ; A = seccion actual (0..2, 3=fin, FFh=inicio)
                CP      3
                JP      Z, TCK_NEXT_CHAN        ; Modulacion de tono detenida (sin repeticion)

                CP      0FFh
                JR      NZ, ENV_P_LOADED
                ; Primera ejecucion: inicializar seccion 0 con PN1
                XOR     A
                LD      (HL), A                 ; CH_P_SEC[ch] = 0
                LD      HL, CH_P_CNT
                ADD     HL, DE
                LD      A, (IX+5)               ; PN1
                LD      (HL), A
                XOR     A                       ; A = seccion 0

ENV_P_LOADED:
                ; Buscar seccion activa con PN > 0 (max 4 saltos para repetir 1 seccion)
                LD      C, A                    ; C = seccion actual (0..2)
                PUSH    BC                      ; Guarda B (canal) y C (seccion)
                LD      B, 4                    ; Max 4 saltos (permite repetir 1 sola seccion)

ENV_P_FIND_SEC:
                LD      HL, CH_P_CNT
                ADD     HL, DE
                LD      A, (HL)                 ; A = pasos restantes en seccion C
                OR      A
                JR      NZ, ENV_P_HAVE_STEP     ; Quedan pasos en esta seccion

                ; Seccion agotada -> pasar a la siguiente
                INC     C
                LD      A, C
                CP      1
                JR      Z, ENV_P_LOAD_PN2
                CP      2
                JR      Z, ENV_P_LOAD_PN3

                ; Fin de seccion 3: comprobar bit 7 de T (1 = no repetir, 0 = repetir)
                BIT     7, (IX+1)
                JR      NZ, ENV_P_STOP
                LD      C, 0
                LD      A, (IX+5)               ; Recargar PN1
                JR      ENV_P_STORE_PN

ENV_P_LOAD_PN2:
                LD      A, (IX+6)               ; PN2
                JR      ENV_P_STORE_PN
ENV_P_LOAD_PN3:
                LD      A, (IX+7)               ; PN3
ENV_P_STORE_PN:
                LD      (HL), A                 ; Guarda nuevo CH_P_CNT[ch]
                DJNZ    ENV_P_FIND_SEC

                ; Todas las secciones tienen PN == 0 -> detener modulacion de tono
ENV_P_STOP:
                POP     BC                      ; Restaura B = canal
                LD      HL, CH_P_SEC
                ADD     HL, DE
                LD      (HL), 3                 ; 3 = detenida
                JP      TCK_NEXT_CHAN

ENV_P_HAVE_STEP:
                ; Decrementar pasos restantes y guardar seccion activa
                DEC     (HL)                    ; CH_P_CNT[ch]--
                LD      A, C                    ; A = seccion activa (0, 1 o 2)
                POP     BC                      ; Restaura B = canal
                LD      HL, CH_P_SEC
                ADD     HL, DE
                LD      (HL), A                 ; Guarda CH_P_SEC[ch]

                ; Leer incremento PI correspondiente: IX+2 (sec 0), IX+3 (sec 1), IX+4 (sec 2)
                OR      A
                JR      Z, ENV_GET_PI1
                DEC     A
                JR      Z, ENV_GET_PI2
                LD      C, (IX+4)               ; PI3
                JR      ENV_APPLY_PI
ENV_GET_PI1:
                LD      C, (IX+2)               ; PI1
                JR      ENV_APPLY_PI
ENV_GET_PI2:
                LD      C, (IX+3)               ; PI2

ENV_APPLY_PI:
                LD      A, C
                OR      A
                JP      Z, TCK_NEXT_CHAN        ; PI == 0 -> no cambia el tono

                ; Sumar PI (con signo, mod 256 como en BBC Micro) al pitch actual del canal
                LD      HL, CH_PITCH
                ADD     HL, DE
                LD      A, (HL)
                ADD     A, C
                LD      (HL), A                 ; Guarda nuevo pitch (0..255)
                LD      C, A                    ; C = nuevo pitch
                LD      A, B                    ; A = canal (0..7)
                CALL    SET_HW_PITCH

TCK_NEXT_CHAN:
                INC     B
                LD      A, B
                CP      NUM_CHANS
                JP      C, TCK_LOOP

                POP     IX
                RET

; ------------------------------------------------------------------------------
; ENV_STEP_AMP_TARGET: Aplica un paso con signo C a CH_ENV_AMP[DE] hacia target L
; Entrada: DE = canal (0..7), C = delta con signo (-127..127), L = target (0..126)
; Salida:  A = nueva amplitud (0..126), Carry = 1 si alcanzo/supero target, 0 si no
; Preserva: B, DE, IX
; ------------------------------------------------------------------------------
ENV_STEP_AMP_TARGET:
                LD      H, L                    ; H = target (0..126)
                PUSH    HL                      ; Guarda target en pila
                LD      HL, CH_ENV_AMP
                ADD     HL, DE
                LD      A, (HL)                 ; A = amplitud actual (0..126)
                POP     HL                      ; H = target (0..126)

                BIT     7, C
                JR      NZ, ENV_STEP_NEG

                ; --- Delta positivo (> 0) ---
                ADD     A, C                    ; A <= 126 + 127 = 253 (sin overflow)
                CP      H                       ; A >= target?
                JR      NC, ENV_HIT_TARGET
                CP      127
                JR      C, ENV_NO_HIT
                LD      A, 126
                SCF
                RET

ENV_STEP_NEG:
                ; --- Delta negativo (< 0) ---
                ADD     A, C                    ; Carry=0 indica underflow (< 0)
                JR      C, ENV_NEG_NO_UF
                XOR     A                       ; Clamp a 0
ENV_NEG_NO_UF:
                CP      H                       ; A <= target?
                JR      Z, ENV_HIT_TARGET
                JR      C, ENV_HIT_TARGET

ENV_NO_HIT:
                OR      A                       ; Carry = 0 (aun no alcanzo target)
                RET

ENV_HIT_TARGET:
                LD      A, H                    ; Fija exactamente en target
                SCF                             ; Carry = 1 (alcanzo target)
                RET

; ------------------------------------------------------------------------------
; SET_HW_VOL
; Entrada: A = canal (0..2 AY, 3..7 SCC), C = volumen (0..15)
; Preserva BC, DE, HL e IX.
; ------------------------------------------------------------------------------
SET_HW_VOL:
                PUSH    BC
                PUSH    DE
                PUSH    HL

                CP      3
                JR      NC, SET_SCC_VOL

                ; --- AY-3-8910: registros 8, 9, 10 -> puertos A0h / A1h ---
                ADD     A, 8
                OUT     (AY_REG_PORT), A
                LD      A, C
                AND     0Fh
                OUT     (AY_WRITE_PORT), A
                JR      SET_VOL_DONE

SET_SCC_VOL:
                SUB     3                       ; A = canal SCC (0..4)
                CP      5
                JR      NC, SET_VOL_DONE

                LD      L, A
                LD      H, 0
                LD      DE, SCC_REG_VOL         ; 988Ah..988Eh
                ADD     HL, DE

                LD      A, (SCC_SLOT_ID)
                CP      0FFh
                JR      Z, SET_VOL_DONE

                ; Mapear SCC en Pagina 2 (ENASLT en 0024h es valido en MSX-DOS 2)
                PUSH    BC
                PUSH    HL
                LD      H, 80h
                CALL    ENASLT
                DI                              ; Asegurar interrupciones cerradas tras BIOS
                POP     HL
                POP     BC

                ; Activar ventana de registros SCC y escribir volumen
                LD      A, 3Fh
                LD      (SCC_BANK0), A
                LD      A, C
                AND     0Fh
                LD      (HL), A

                ; Restaurar directamente la RAM de MSX-DOS 2 en Pagina 2
                LD      A, (RAMAD2)
                LD      H, 80h
                CALL    ENASLT
                DI

SET_VOL_DONE:
                POP     HL
                POP     DE
                POP     BC
                RET

; ------------------------------------------------------------------------------
; SET_HW_PITCH
; Actualiza frecuencia hardware (AY tono, AY ruido R#6 o SCC) desde la ISR.
; Entrada: A = canal (0..2 AY, 3..7 SCC), C = pitch (0..255)
; Preserva BC, DE, HL e IX. (Llamar siempre con DI activo)
; ------------------------------------------------------------------------------
SET_HW_PITCH:
                PUSH    BC
                PUSH    DE
                PUSH    HL

                LD      B, A                    ; B = canal (0..7)
                CP      3
                JP      NC, SHP_SCC

                ; --- AY-3-8910: comprobar si este canal esta en modo ruido ---
                LD      E, A
                LD      D, 0
                LD      HL, CH_IS_NOISE
                ADD     HL, DE
                LD      A, (HL)
                OR      A
                JR      Z, SHP_AY_TONE

                ; Ruido -> Registro 6 (5 bits: 0..31)
                LD      A, 6
                OUT     (AY_REG_PORT), A
                LD      A, C
                AND     1Fh
                OUT     (AY_WRITE_PORT), A
                JP      SHP_DONE

SHP_AY_TONE:
                ; Periodo AY exacto escala BBC Micro (f = 440 * 2^((P-89)/48))
                PUSH    BC
                LD      A, C
                CALL    PITCH_TO_AY_PERIOD
                POP     BC

SHP_AY_WRITE:
                ; Canal B (0..2) -> registros (B*2) y (B*2 + 1)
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
                JP      SHP_DONE

SHP_SCC:
                SUB     3                       ; A = canal SCC (0..4)
                CP      5
                JP      NC, SHP_DONE
                LD      B, A                    ; B = canal SCC (0..4)

                LD      A, (SCC_SLOT_ID)
                CP      0FFh
                JP      Z, SHP_DONE

                ; Divisor SCC exacto escala BBC Micro: div = TP_AY - 1 (base 111860.78 Hz)
                PUSH    BC
                LD      A, C
                CALL    PITCH_TO_AY_PERIOD
                POP     BC
                DEC     HL

SHP_SCC_MAP:
                EX      DE, HL                  ; DE = divisor SCC de 12 bits
                LD      A, B
                ADD     A, A                    ; canal SCC * 2
                LD      L, A
                LD      H, 0
                LD      BC, SCC_REG_FREQ        ; 9880h
                ADD     HL, BC                  ; HL = SCC_REG_FREQ + (ch * 2)

                PUSH    DE                      ; Guarda divisor SCC
                PUSH    HL                      ; Guarda direccion registro SCC
                LD      A, (SCC_SLOT_ID)
                LD      H, 80h
                CALL    ENASLT
                DI
                POP     HL                      ; HL = SCC_REG_FREQ + (ch * 2)
                POP     DE                      ; DE = divisor SCC

                LD      A, 3Fh
                LD      (SCC_BANK0), A
                LD      (HL), E
                INC     HL
                LD      A, D
                AND     0Fh
                LD      (HL), A

                LD      A, (RAMAD2)
                LD      H, 80h
                CALL    ENASLT
                DI

SHP_DONE:
                POP     HL
                POP     DE
                POP     BC
                RET

; ------------------------------------------------------------------------------
; Despachador principal EXTBIO
; ------------------------------------------------------------------------------
EXEC_SCC_FUNCTION:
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
                JP      Z, FUNC_READ_SCC
                CP      1
                JP      Z, FUNC_WRITE_SCC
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

; Variables auxiliares (detras de TICK_CHANNELS_P1 para no alterar 4054h)
MAPPER_GET_P1:      DEFW 0              ; Puntero cacheado a GET_P1 (tabla+21h)
SND_DUR_LO:         DB 0
SND_DUR_HI:         DB 0
SCC_EN_MIRROR:      DB 0                ; Copia en RAM de SCC_REG_ENABLE (988Fh es W/O)

; Variables de tempo, pausa, envolvente completa y control FIFO
TEMPO_DIV:          DB 1                ; Divisor de tempo (1 = 50Hz normal, >1 mas lento)
SND_PAUSED:         DB 0                ; 0 = reproduciendo, 1 = en pausa
TEMPO_CNT:          DB 1                ; Contador actual del divisor de tempo
TCK_DO_DUR:         DB 0                ; Flag temporal de tick de duracion en ISR
CH_ENV_AMP:         DEFS NUM_CHANS, 0   ; Amplitud interna ADSR (0..126) por canal
CH_PITCH:           DEFS NUM_CHANS, 0   ; Pitch actual (0..255) para modulacion de tono
CH_IS_NOISE:        DEFS NUM_CHANS, 0   ; 1 si canal reproduce ruido (ch 0), 0 si tono
CH_P_SEC:           DEFS NUM_CHANS, 0   ; Seccion de tono activa (0..2, 3=fin, FFh=inicio)
CH_P_CNT:           DEFS NUM_CHANS, 0   ; Pasos restantes en seccion de tono activa
FIFO_HEAD:          DEFS NUM_CHANS, 0   ; Indice de escritura por canal (0..127)
FIFO_TAIL:          DEFS NUM_CHANS, 0   ; Indice de lectura por canal (0..127)
FIFO_COUNT:         DEFS NUM_CHANS, 0   ; Notas pendientes por canal (0..128)

; ------------------------------------------------------------------------------
; E = 0 : FUNC_PRESENCE
; Salida: A = DEVICE_ID (151)
;         BC = DEVICE_VERSION
;         L = Segmento activo actualmente en Pagina 1 (el del driver)
; ------------------------------------------------------------------------------
FUNC_PRESENCE:
                POP     AF
                PUSH    DE

                LD      HL, DEVICE_NAME
                LD      DE, KFUNC
                CALL    COPY_STR

                CALL    GET_P1_SEG              ; A = segmento actual en Pagina 1
                LD      L, A
                LD      H, 0

                POP     DE
                LD      A, (DEVICE_ID)
                LD      BC, (DEVICE_VERSION)
                OR      A                       ; Carry = 0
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
; E = 1 : FUNC_WRITE_SCC
; Entrada: HL = Direccion SCC (9000h..9FFFh), A = Valor (apilado en EXEC_SCC_FUNCTION)
; Salida:  Carry = 0 si OK, Carry = 1 si no hay SCC
; ------------------------------------------------------------------------------
FUNC_WRITE_SCC:
                ; AF original del llamador YA esta en [SP] por EXEC_SCC_FUNCTION
                PUSH    HL

                CALL    ENSURE_SCC_SLOT
                JR      C, SKIP_SCC_WRITE

                LD      A, I
                DI
                EX      AF, AF'                 ; Guarda IFF2 en AF' sin tocar la pila

                LD      A, (SCC_SLOT_ID)
                LD      H, 080h
                CALL    ENASLT
                DI

                LD      A, 3Fh
                LD      (SCC_BANK0), A

                POP     HL                      ; Direccion destino SCC
                POP     AF                      ; Recupera A original del llamador
                LD      (HL), A

                PUSH    AF
                LD      A, (RAMAD2)
                LD      H, 080h
                CALL    ENASLT
                DI

                EX      AF, AF'
                JP      PO, WRITE_SCC_NO_EI
                EI
WRITE_SCC_NO_EI:
                POP     AF
                OR      A                       ; Carry = 0
                RET

SKIP_SCC_WRITE:
                POP     HL
                POP     AF                      ; Limpia el PUSH AF de EXEC_SCC_FUNCTION
                SCF
                RET

; ------------------------------------------------------------------------------
; E = 2 : FUNC_READ_SCC
; Entrada: HL = Direccion SCC (9800h..987Fh)
; Salida:  A = Byte leido desde (HL), Carry = 0 si OK; A = 0FFh, Carry = 1 si error
; ------------------------------------------------------------------------------
FUNC_READ_SCC:
                POP     AF
                PUSH    HL                      ; Guarda HL para leer y devolver intacto

                CALL    ENSURE_SCC_SLOT
                JR      C, SKIP_SCC_READ

                LD      A, I
                PUSH    AF                      ; [SP] = IFF2, [SP+2] = HL
                DI

                LD      A, (SCC_SLOT_ID)
                LD      H, 080h
                CALL    ENASLT
                DI

                LD      A, 3Fh
                LD      (SCC_BANK0), A

                POP     AF                      ; Extrae IFF2 temporalmente
                POP     HL                      ; Recupera HL = direccion SCC
                PUSH    HL                      ; Conserva HL para el llamador
                PUSH    AF                      ; Reapila IFF2

                LD      A, (HL)
                LD      (SCC_READ_TEMP), A

                LD      A, (RAMAD2)
                LD      H, 080h
                CALL    ENASLT
                DI

                POP     AF
                JP      PO, READ_SCC_NO_EI
                EI
READ_SCC_NO_EI:
                POP     HL
                LD      A, (SCC_READ_TEMP)
                OR      A
                RET

SKIP_SCC_READ:
                POP     HL
                LD      A, 0FFh
                SCF
                RET

; ------------------------------------------------------------------------------
; FIFO_GET_PTR: Calcula puntero al slot de 8 bytes en FIFO_BUF (FIFO_MAX = 128)
; Entrada: A = canal interno (0..7), B = indice en cola (0..127)
; Salida:  HL = FIFO_BUF + (canal * 1024) + (indice * 8)
; Destruye: AF, DE
; ------------------------------------------------------------------------------
FIFO_GET_PTR:
                LD      L, B
                LD      H, 0
                ADD     HL, HL                  ; * 2
                ADD     HL, HL                  ; * 4
                ADD     HL, HL                  ; * 8 (0000h..03F8h)

                ADD     A, A                    ; canal * 2
                ADD     A, A                    ; canal * 4 (00h..1Ch)
                OR      H                       ; Combina canal*1024 con indice*8
                LD      H, A                    ; HL = 0000h..1FF8h

                LD      DE, FIFO_BUF
                ADD     HL, DE
                RET

; ------------------------------------------------------------------------------
; E = 3 : FUNC_BBC_SOUND (Estandar BBC BASIC con cola FIFO 128/ch, flush y tempo)
; Entrada: HL = Puntero a SCRAP (4 palabras = 8 bytes en little-endian):
;          +0..+1: channel (BBC: 0 ruido, 1..3 AY, 4..8 SCC; bit 4 = &10 flush; 15 = tempo)
;          +2..+3: amplitude (-15..0 volumen fijo; 1..MAX_ENVELOPES envolvente; o tempo en ch 15)
;          +4..+5: pitch (0..255)
;          +6..+7: duration (0 = silencia, 1..254 = 1/20s, -1/FFFFh = infinita)
; Salida:  A = 0, Carry = 0 si OK; A = 0FFh, Carry = 1 si error SCC
; ------------------------------------------------------------------------------
SND_IS_NOISE:   DB      0                       ; 0 = Tono normal, 1 = Ruido (Canal 0)

FUNC_BBC_SOUND:
                POP     AF                      ; Limpia el PUSH AF del despachador
                PUSH    HL                      ; Guarda puntero original a SCRAP

                ; 1. Determinar canal interno (0..7) o comando especial de tempo (15)
                LD      A, (HL)
                AND     0Fh                     ; Ignora nibbles altos de control (&10 flush)
                CP      15                      ; Canal 15 = comando especial TEMPO?
                JP      Z, BBC_SET_TEMPO_CMD

                OR      A                       ; Canal == 0 (Ruido)?
                JR      NZ, BBC_CHK_NOT_NOISE
                LD      A, 3                    ; Canal 0 comparte slot interno 2 (Canal C)
BBC_CHK_NOT_NOISE:
                DEC     A                       ; Convierte 1..8 -> 0..7
                CP      NUM_CHANS
                JP      NC, SOUND_IGNORE_CH0    ; Fuera de rango (> 8)

                LD      C, A                    ; C = canal interno (0..7)
                LD      B, 0

                ; Proteger comprobacion FIFO / reproduccion frente a H.TIMI
                LD      A, I
                PUSH    AF                      ; [SP] = IFF2, [SP+2] = SCRAP (HL)
                DI

                ; Comprobar bit 4 (&10 = FLUSH) del primer byte de SCRAP
                BIT     4, (HL)
                JR      Z, FIFO_CHECK_BUSY

                ; --- FLUSH: vaciar cola del canal y reproducir al instante ---
                XOR     A
                LD      HL, FIFO_HEAD
                ADD     HL, BC
                LD      (HL), A
                LD      HL, FIFO_TAIL
                ADD     HL, BC
                LD      (HL), A
                LD      HL, FIFO_COUNT
                ADD     HL, BC
                LD      (HL), A
                JR      BBC_SND_PLAY_NOW

FIFO_CHECK_BUSY:
                ; Esta el canal sonando ahora mismo? (CH_DUR_LO | CH_DUR_HI != 0)
                LD      HL, CH_DUR_LO
                ADD     HL, BC
                LD      A, (HL)
                LD      HL, CH_DUR_HI
                ADD     HL, BC
                OR      (HL)
                JR      Z, BBC_SND_PLAY_NOW     ; Duracion == 0 -> canal libre, sonar ya

                ; --- Canal ocupado: intentar encolar los 8 bytes de SCRAP en FIFO ---
                LD      HL, FIFO_COUNT
                ADD     HL, BC
                LD      A, (HL)
                CP      FIFO_MAX
                JR      NC, BBC_SND_DONE        ; Cola llena (128 notas): descartar sin colgar

                INC     (HL)                    ; FIFO_COUNT[ch]++
                LD      HL, FIFO_HEAD
                ADD     HL, BC
                LD      B, (HL)                 ; B = indice HEAD actual (0..127)
                LD      A, B
                INC     A
                AND     FIFO_MASK
                LD      (HL), A                 ; FIFO_HEAD[ch] = (HEAD + 1) & 127

                LD      A, C                    ; A = canal (0..7), B = HEAD anterior
                CALL    FIFO_GET_PTR            ; HL = destino en FIFO_BUF
                EX      DE, HL                  ; DE = destino en FIFO_BUF
                POP     AF                      ; Extrae IFF2 temporalmente
                POP     HL                      ; HL = SCRAP original
                PUSH    HL                      ; Conserva SCRAP en pila
                PUSH    AF                      ; Reapila IFF2
                LD      BC, 8
                LDIR                            ; Copia 8 bytes de SCRAP a la cola FIFO
                JR      BBC_SND_DONE

BBC_SND_PLAY_NOW:
                POP     AF                      ; Extrae IFF2 temporalmente
                POP     HL                      ; HL = SCRAP original
                PUSH    HL                      ; Conserva SCRAP en pila
                PUSH    AF                      ; Reapila IFF2
                CALL    PLAY_NOTE_NOW           ; Reproduce inmediatamente (DI ya activo)
                JR      C, BBC_SND_ERR

BBC_SND_DONE:
                POP     AF                      ; Restaura IFF2 original
                JP      PO, BBC_SND_NO_EI
                EI
BBC_SND_NO_EI:
                POP     HL                      ; Restaura HL = SCRAP
                XOR     A                       ; A = 0, Carry = 0
                RET

BBC_SND_ERR:
                POP     AF                      ; Restaura IFF2 original
                JP      PO, BBC_SND_ERR_NO_EI
                EI
BBC_SND_ERR_NO_EI:
                POP     HL                      ; Restaura HL = SCRAP
                LD      A, 0FFh
                SCF                             ; Carry = 1
                RET

BBC_SET_TEMPO_CMD:
                INC     HL
                INC     HL                      ; Apunta al 2o parametro (+2 = tempo; 0 = PAUSE/RESUME)
                LD      A, (HL)
                OR      A
                JR      Z, BBC_PAUSE_CMD
                LD      (TEMPO_DIV), A
                LD      (TEMPO_CNT), A
                POP     HL                      ; Restaura HL = SCRAP
                XOR     A                       ; A = 0, Carry = 0
                RET

BBC_PAUSE_CMD:
                INC     HL
                INC     HL                      ; Apunta al 3er parametro (+4 = 1 PAUSE, 0 RESUME)
                LD      A, (HL)
                OR      A
                JR      Z, BBC_DO_RESUME
                LD      A, 1
BBC_DO_RESUME:
                LD      B, A                    ; B = nuevo estado (0 = resume, 1 = pause)
                LD      A, I
                PUSH    AF                      ; Guardar IFF2
                DI
                LD      A, B
                LD      (SND_PAUSED), A
                CALL    APPLY_PAUSE_VOL         ; A = 1 silencia HW, A = 0 restaura CH_VOL
                POP     AF
                JP      PO, BBC_PAUSE_NO_EI
                EI
BBC_PAUSE_NO_EI:
                POP     HL                      ; Restaura HL = SCRAP
                XOR     A                       ; A = 0, Carry = 0
                RET

; ------------------------------------------------------------------------------
; APPLY_PAUSE_VOL: Silencia hardware (A=1) o restaura CH_VOL[0..7] (A=0)
; Llamar siempre con DI activo. Preserva IX.
; ------------------------------------------------------------------------------
APPLY_PAUSE_VOL:
                LD      D, A                    ; D = 1 (mute) o 0 (restore)
                LD      B, 0                    ; B = canal interno (0..7)
APV_LOOP:
                LD      A, D
                OR      A
                LD      C, 0
                JR      NZ, APV_SET
                LD      E, B                    ; D == 0 aqui -> DE = canal (0..7)
                LD      HL, CH_VOL
                ADD     HL, DE
                LD      C, (HL)                 ; C = volumen guardado del canal
APV_SET:
                LD      A, B
                CALL    SET_HW_VOL              ; Preserva BC, DE, HL e IX
                INC     B
                LD      A, B
                CP      NUM_CHANS
                JR      C, APV_LOOP
                RET

; ------------------------------------------------------------------------------
; PLAY_NOTE_NOW: Decodifica y dispara 8 bytes de nota (desde SCRAP o FIFO_BUF)
; Entrada: HL = puntero a los 8 bytes de la nota (LLAMAR SIEMPRE CON DI ACTIVO)
; Salida:  A = 0, Carry = 0 si OK; A = 0FFh, Carry = 1 si error SCC. Preserva HL.
; ------------------------------------------------------------------------------
PLAY_NOTE_NOW:
                PUSH    HL                      ; Guarda puntero original a la nota

                ; 1. Leer canal estilo BBC (+0): 0 -> Ruido (en Canal C), 1..3 -> AY, 4..8 -> SCC
                XOR     A
                LD      (SND_IS_NOISE), A       ; Por defecto: modo tono
                LD      A, (HL)
                AND     0Fh                     ; Ignora nibbles altos de control (&10 flush)
                OR      A                       ; Canal == 0?
                JR      NZ, BBC_NOT_NOISE
                LD      A, 1
                LD      (SND_IS_NOISE), A       ; Activa flag de ruido
                LD      A, 3                    ; Reutiliza slot interno 2 (Canal C)
BBC_NOT_NOISE:
                DEC     A                       ; Convierte 1..8 -> 0..7
                CP      NUM_CHANS
                JP      NC, SOUND_IGNORE_CH0    ; Fuera de rango (> 8)
                LD      (SND_CH), A

                ; Desactivar canal en la ISR (duracion = 0) ANTES de tocar tablas/hardware.
                LD      C, A
                LD      B, 0
                PUSH    HL
                XOR     A
                LD      HL, CH_DUR_LO
                ADD     HL, BC
                LD      (HL), A
                LD      HL, CH_DUR_HI
                ADD     HL, BC
                LD      (HL), A
                LD      HL, CH_IS_NOISE
                ADD     HL, BC
                LD      A, (SND_IS_NOISE)
                LD      (HL), A
                POP     HL

                ; 2. Leer amplitud / envolvente con signo (+2..+3)
                INC     HL
                INC     HL
                LD      C, (HL)                 ; C = amp low
                INC     HL
                LD      B, (HL)                 ; B = amp high
                LD      A, B
                LD      (SND_AMP_HI), A

                ; Decodificar segun convencion BBC BASIC:
                BIT     7, B
                JR      Z, AMP_NON_NEGATIVE

                ; --- Caso negativo (-1..-15): Volumen fijo = -C, sin envolvente ---
                LD      A, C
                NEG                             ; -15 (F1h) -> +15 (0Fh)
                CP      16
                JR      C, FIXED_VOL_OK
                LD      A, 15
FIXED_VOL_OK:
                LD      (SND_VOL), A
                XOR     A                       ; Envolvente = 0 (ninguna)
                JR      STORE_ENV_STATE

AMP_NON_NEGATIVE:
                ; --- Caso >= 0: 0 = silencio; 1..MAX_ENVELOPES = n de envolvente ---
                LD      A, B
                OR      C
                JR      NZ, AMP_IS_ENVELOPE
                XOR     A                       ; Amp == 0 -> volumen 0, envolvente 0
                LD      (SND_VOL), A
                JR      STORE_ENV_STATE

AMP_IS_ENVELOPE:
                LD      A, B
                OR      A
                JR      NZ, ENV_IDX_OOR         ; AMP >= 256 -> fuera de rango
                LD      A, C                    ; Indice de envolvente (1..MAX_ENVELOPES)
                CP      MAX_ENVELOPES + 1
                JR      C, ENV_IDX_VALID
ENV_IDX_OOR:
                LD      A, 15                   ; Si pasa de rango, tratar como vol max fijo
                LD      (SND_VOL), A
                XOR     A
                JR      STORE_ENV_STATE
ENV_IDX_VALID:
                PUSH    AF
                XOR     A                       ; Con envolvente ADSR: arranca en 0 (Attack en 1er tick)
                LD      (SND_VOL), A
                POP     AF                      ; A = n envolvente (1..MAX_ENVELOPES)

STORE_ENV_STATE:
                ; Guardar CH_ENV, CH_VOL e inicializar estado ADSR + modulacion de tono
                PUSH    HL
                LD      E, A                    ; E = n envolvente (0 o 1..MAX_ENVELOPES)
                LD      A, (SND_CH)
                LD      C, A
                LD      B, 0

                LD      HL, CH_ENV
                ADD     HL, BC
                LD      (HL), E

                LD      HL, CH_VOL
                ADD     HL, BC
                LD      A, (SND_VOL)
                LD      (HL), A

                LD      HL, CH_ENV_STEP
                ADD     HL, BC
                LD      (HL), 1                 ; 1 = dispara el 1er paso de envolvente en el proximo tick

                XOR     A
                LD      HL, CH_ENV_IDX
                ADD     HL, BC
                LD      (HL), A                 ; Fase 0 = Attack

                LD      HL, CH_ENV_AMP
                ADD     HL, BC
                LD      (HL), A                 ; Amplitud interna ADSR inicial = 0

                LD      HL, CH_P_CNT
                ADD     HL, BC
                LD      (HL), A                 ; Contador de pasos de tono = 0

                LD      HL, CH_P_SEC
                ADD     HL, BC
                LD      (HL), 0FFh              ; FFh = cargar PN1 en el primer paso de envolvente
                POP     HL

                ; 3. Leer pitch (+4..+5) en DE y guardar pitch inicial en CH_PITCH[ch]
                INC     HL
                LD      E, (HL)                 ; E = pitch low
                INC     HL
                LD      D, (HL)                 ; D = pitch high

                PUSH    HL
                LD      A, (SND_CH)
                LD      C, A
                LD      B, 0
                LD      HL, CH_PITCH
                ADD     HL, BC
                LD      (HL), E                 ; Guarda pitch inicial (0..255) para envolvente de tono
                POP     HL

                ; 4. Leer duracion (+6..+7) y convertir de 1/20s a ticks (50 Hz = x2.5)
                INC     HL
                LD      C, (HL)                 ; C = dur low
                INC     HL
                LD      B, (HL)                 ; B = dur high

                LD      A, B
                OR      C
                JR      NZ, CHECK_INF_DUR

                ; Duracion == 0 -> silenciar inmediatamente y limpiar CH_VOL/CH_ENV
                XOR     A
                LD      (SND_VOL), A
                LD      (SND_DUR_LO), A
                LD      (SND_DUR_HI), A
                LD      A, (SND_CH)
                LD      C, A
                LD      B, 0
                LD      HL, CH_VOL
                ADD     HL, BC
                LD      (HL), 0
                LD      HL, CH_ENV
                ADD     HL, BC
                LD      (HL), 0
                JR      ROUTE_CHANNEL

CHECK_INF_DUR:
                BIT     7, B                    ; Cualquier duracion negativa (-1..) -> infinita
                JR      Z, CALC_TICKS_50HZ
                LD      HL, 0FFFFh              ; Infinita real (no se decrementa en ISR)
                JR      SAVE_TICKS_TEMP

CALC_TICKS_50HZ:
                ; Ticks = BC * 2 + (BC / 2)  (20 unidades BBC = 50 ticks PAL = 1.0 s)
                LD      H, B
                LD      L, C
                ADD     HL, HL                  ; HL = dur * 2
                SRL     B
                RR      C                       ; BC = dur / 2
                ADD     HL, BC                  ; HL = dur * 2.5
                LD      A, H
                OR      L
                JR      NZ, SAVE_TICKS_TEMP
                INC     HL                      ; Minimo 1 tick si dur > 0

SAVE_TICKS_TEMP:
                LD      (SND_DUR_LO), HL        ; Guarda SND_DUR_LO y SND_DUR_HI juntos

ROUTE_CHANNEL:
                POP     HL                      ; Restaura HL = puntero a la nota

                ; Enrutar segun canal interno: 0..2 -> PSG AY-3-8910, 3..7 -> SCC
                LD      A, (SND_CH)
                CP      3
                JR      C, SOUND_TO_AY
                JP      SOUND_TO_SCC

SOUND_IGNORE_CH0:
                POP     HL
                XOR     A
                RET

; --- Enrutamiento a PSG AY-3-8910 (canales internos 0..2 -> AY A..C) ---
SOUND_TO_AY:
                PUSH    HL                      ; Conserva HL (nota)

                ; Es canal 0 (Ruido)?
                LD      A, (SND_IS_NOISE)
                OR      A
                JR      NZ, SOUND_TO_AY_NOISE

                ; Periodo AY exacto escala BBC Micro (f = 440 * 2^((P-89)/48))
                LD      A, E
                CALL    PITCH_TO_AY_PERIOD

AY_PERIOD_READY:
                ; Guardar estado actual de IFF2 antes de tocar registros
                LD      A, I
                PUSH    AF                      ; P/V = IFF2 actual

                ; Frecuencia de 12 bits: canal 0 -> reg 0/1, canal 1 -> reg 2/3, canal 2 -> reg 4/5
                LD      A, (SND_CH)
                ADD     A, A
                LD      C, A
                LD      A, L
                CALL    WRITE_AY_REG
                INC     C
                LD      A, H
                AND     0Fh
                CALL    WRITE_AY_REG

                ; Volumen inicial: registros 8, 9, 10
                LD      A, (SND_CH)
                ADD     A, 8
                LD      C, A
                LD      A, (SND_VOL)
                AND     0Fh
                CALL    WRITE_AY_REG

                ; Registro 7: activar TONO del canal (bit=0) y desactivar RUIDO (bit+3=1)
                LD      C, 7
                CALL    READ_AY_REG
                LD      E, A                    ; E = valor actual de R#7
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
                LD      D, A                    ; D = mascara de tono (01h, 02h o 04h)
                CPL
                AND     E                       ; Bit de tono a 0 (activa tono)
                LD      E, A
                LD      A, D
                RLCA
                RLCA
                RLCA                            ; Mascara de ruido (08h, 10h o 20h)
                OR      E                       ; Bit de ruido a 1 (limpia ruido en este canal)
                AND     0BFh                    ; MSX obligatorio: Bit 6 = 0 (Port A entrada)
                OR      80h                     ; MSX obligatorio: Bit 7 = 1 (Port B salida)
                CALL    WRITE_AY_REG
                JR      AY_COMMIT_AND_EXIT

; --- Rama de Ruido (Canal 0 -> salida Canal C del AY) ---
SOUND_TO_AY_NOISE:
                LD      A, I
                PUSH    AF                      ; P/V = IFF2 actual (misma pila que rama tono)

                ; 1. Periodo de ruido -> Registro 6 (0 = agudo, 31 = grave)
                LD      C, 6
                LD      A, E                    ; Byte bajo de pitch (DE)
                AND     1Fh                     ; 5 bits (0..31)
                CALL    WRITE_AY_REG

                ; 2. Volumen inicial en Canal C -> Registro 10
                LD      C, 10
                LD      A, (SND_VOL)
                AND     0Fh
                CALL    WRITE_AY_REG

                ; 3. Registro 7: activar Ruido C (bit 5=0) y desactivar Tono C (bit 2=1)
                LD      C, 7
                CALL    READ_AY_REG
                AND     0DFh                    ; Bit 5 = 0 (Activa Ruido C)
                OR      04h                     ; Bit 2 = 1 (Desactiva Tono C)
                AND     0BFh                    ; MSX obligatorio: Bit 6 = 0
                OR      80h                     ; MSX obligatorio: Bit 7 = 1
                CALL    WRITE_AY_REG

AY_COMMIT_AND_EXIT:
                ; Activar cuenta atras para la ISR cargando CH_DUR_LO / CH_DUR_HI
                CALL    COMMIT_CHANNEL_DUR

                ; Restaurar pila y salir
                POP     AF
                JP      PO, AY_EXIT_NO_EI
AY_EXIT_NO_EI:
                POP     HL
                XOR     A
                RET


; --- Enrutamiento a Konami SCC (canales internos 3..7 -> SCC 0..4) ---
SOUND_TO_SCC:
                PUSH    HL                      ; Conserva HL (nota)

                SUB     3
                CP      5
                JR      C, SCC_CH_OK
                LD      A, 04h
SCC_CH_OK:
                LD      (SND_SCC_CH), A

                PUSH    DE                      ; Preservar DE (pitch) antes de buscar SCC
                CALL    ENSURE_SCC_SLOT
                POP     DE
                JP      C, SOUND_NO_SCC

                ; Divisor SCC exacto escala BBC Micro: div = TP_AY - 1 (base 111860.78 Hz)
                ; Calculado ANTES de mapear el SCC en Pagina 2 para minimizar tiempo mapeado
                LD      A, E
                CALL    PITCH_TO_AY_PERIOD
                DEC     HL

SCC_DIV_READY:
                ; Guardar estado de interrupciones y cerrar mientras Pagina 2 sea el SCC
                LD      A, I
                PUSH    AF                      ; Guarda IFF2 en P/V
                DI

                PUSH    HL                      ; Guarda divisor SCC de 12 bits
                LD      A, (SCC_SLOT_ID)
                LD      H, 080h
                CALL    ENASLT
                DI                              ; ENASLT puede hacer EI: volver a cerrar IRQ

                LD      A, 3Fh                  ; Activar ventana de registros SCC en 9800h
                LD      (SCC_BANK0), A

                POP     DE                      ; DE = divisor SCC de 12 bits

                ; Frecuencia SCC (12 bits): SCC_REG_FREQ + (ch * 2)
                LD      A, (SND_SCC_CH)
                ADD     A, A
                LD      C, A
                LD      B, 0
                LD      HL, SCC_REG_FREQ
                ADD     HL, BC
                LD      (HL), E
                INC     HL
                LD      A, D
                AND     0Fh
                LD      (HL), A

                ; Volumen SCC (0..15): SCC_REG_VOL + ch
                LD      A, (SND_SCC_CH)
                LD      C, A
                LD      B, 0
                LD      HL, SCC_REG_VOL
                ADD     HL, BC
                LD      A, (SND_VOL)
                AND     0Fh
                LD      (HL), A

                ; Habilitar canal usando espejo en RAM (988Fh es solo escritura en SCC)
                LD      A, (SND_SCC_CH)
                LD      B, A
                INC     B
                LD      A, 01h
SCC_EN_SHIFT:
                DEC     B
                JR      Z, SCC_EN_READY
                RLCA
                JR      SCC_EN_SHIFT
SCC_EN_READY:
                LD      C, A
                LD      A, (SCC_EN_MIRROR)
                OR      C
                LD      (SCC_EN_MIRROR), A
                LD      (SCC_REG_ENABLE), A

                ; Restaurar RAM de MSX-DOS 2 en Pagina 2 (RAMAD2 evita carrera con SAVED_SLOT_P2)
                LD      A, (RAMAD2)
                LD      H, 080h
                CALL    ENASLT
                DI

                ; Activar cuenta atras para la ISR
                CALL    COMMIT_CHANNEL_DUR

                ; Restaurar EI unicamente si estaba habilitado al entrar
                POP     AF
                JP      PO, SCC_EXIT_NO_EI
                EI
SCC_EXIT_NO_EI:
                POP     HL
                XOR     A
                RET

SOUND_NO_SCC:
                POP     HL
                LD      A, 0FFh
                SCF
                RET

; ------------------------------------------------------------------------------
; COMMIT_CHANNEL_DUR: Copia SND_DUR_LO/HI a CH_DUR_LO/HI del canal actual
; (Llamar con DI activo)
; ------------------------------------------------------------------------------
COMMIT_CHANNEL_DUR:
                LD      A, (SND_CH)
                LD      C, A
                LD      B, 0
                LD      HL, CH_DUR_LO
                ADD     HL, BC
                LD      A, (SND_DUR_LO)
                LD      (HL), A
                LD      HL, CH_DUR_HI
                ADD     HL, BC
                LD      A, (SND_DUR_HI)
                LD      (HL), A
                RET

; ------------------------------------------------------------------------------
; E = 4 : FUNC_BBC_ENVEL
; Entrada: HL = Puntero a SCRAP (14 bytes de definicion de envolvente)
; Salida:  A = 0, Carry = 0 si OK
;          A = 0FFh, Carry = 1 si numero de envolvente fuera de rango (1..MAX_ENVELOPES)
; ------------------------------------------------------------------------------
FUNC_BBC_ENVEL:
                POP     AF                      ; Limpia el PUSH AF del despachador
                PUSH    HL                      ; Guarda puntero original a SCRAP

                ; 1. Leer numero de envolvente desde byte +0 de SCRAP (1..MAX_ENVELOPES)
                LD      A, (HL)
                OR      A
                JR      Z, ENV_ERR
                CP      MAX_ENVELOPES + 1
                JR      NC, ENV_ERR

                ; 2. Calcular direccion destino en ENV_TABLE: ENV_TABLE + (env_num - 1) * 14
                DEC     A                       ; Indice base 0 (0..MAX_ENVELOPES-1)
                LD      HL, ENV_TABLE
                OR      A
                JR      Z, ENV_DEST_READY
                LD      B, A
                LD      DE, ENV_ENTRY_SIZE
ENV_ADDR_LOOP:
                ADD     HL, DE
                DJNZ    ENV_ADDR_LOOP

ENV_DEST_READY:
                LD      D, H
                LD      E, L                    ; DE = destino en ENV_TABLE (dentro del driver)
                POP     HL                      ; HL = origen en SCRAP (14 bytes)
                PUSH    HL                      ; Conserva HL para devolverlo intacto al llamador

                ; 3. Copiar los 14 bytes desde SCRAP (HL) a ENV_TABLE (DE)
                LD      BC, ENV_ENTRY_SIZE
                LDIR

                POP     HL                      ; Restaura HL = SCRAP
                XOR     A                       ; Carry = 0 (OK)
                RET

ENV_ERR:
                POP     HL                      ; Restaura HL = SCRAP y equilibra la pila
                LD      A, 0FFh
                SCF                             ; Carry = 1 (error)
                RET

; ------------------------------------------------------------------------------
; E = 5 : FUNC_WRITE_AY
; Entrada: C = registro AY (0..13), A = valor
; ------------------------------------------------------------------------------
FUNC_WRITE_AY:
                POP     AF                      ; Recupera A = valor a escribir
                LD      B, A
                LD      A, C
                CP      7
                LD      A, B
                JR      NZ, DO_WRITE_AY
                AND     0BFh                    ; Proteger bits E/S MSX en reg 7 (Bit6=0, Bit7=1)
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

; ------------------------------------------------------------------------------
; E = 6 : FUNC_READ_AY
; Entrada: C = registro AY (0..13)
; Salida:  A = valor leido
; ------------------------------------------------------------------------------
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

; ------------------------------------------------------------------------------
; E = 7 : FUNC_SET_TEMPO
; Entrada: A = nuevo divisor de tempo (1..255; 1 = 50Hz normal, >1 mas lento)
;          Si A = 0, no modifica el tempo y solo devuelve el valor actual.
; Salida:  A = valor actual de TEMPO_DIV, Carry = 0
; ------------------------------------------------------------------------------
FUNC_SET_TEMPO:
                POP     AF                      ; Recupera A original del llamador
                OR      A
                JR      Z, TEMPO_READ_ONLY
                LD      (TEMPO_DIV), A
                LD      (TEMPO_CNT), A
TEMPO_READ_ONLY:
                LD      A, (TEMPO_DIV)
                OR      A                       ; Carry = 0
                RET

; ------------------------------------------------------------------------------
; E = 8 : FUNC_FIFO_COUNT
; Entrada: A = canal BBC (0=ruido, 1..3=AY, 4..8=SCC)
; Salida:  A = notas en espera en la FIFO (0..128), Carry = 0 (Carry = 1 si invalido)
; ------------------------------------------------------------------------------
FUNC_FIFO_COUNT:
                POP     AF                      ; Recupera A = canal BBC
                PUSH    DE
                PUSH    HL
                AND     0Fh
                OR      A
                JR      NZ, FFC_NOT0
                LD      A, 3                    ; Canal 0 comparte slot interno 2
FFC_NOT0:
                DEC     A                       ; 1..8 -> 0..7
                CP      NUM_CHANS
                JR      NC, FFC_ERR
                LD      E, A
                LD      D, 0
                LD      HL, FIFO_COUNT
                ADD     HL, DE
                LD      A, (HL)
                POP     HL
                POP     DE
                OR      A                       ; Carry = 0
                RET
FFC_ERR:
                POP     HL
                POP     DE
                XOR     A
                SCF
                RET

; ------------------------------------------------------------------------------
; Rutinas auxiliares PSG (AY-3-8910)
; ------------------------------------------------------------------------------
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

; ------------------------------------------------------------------------------
; Rutinas auxiliares SCC y gestion de slots en Pagina 2
; ------------------------------------------------------------------------------
ENSURE_SCC_SLOT:
                LD      A, (SCC_SEARCHED)
                OR      A
                JR      NZ, CHECK_SAVED_SLOT

                CALL    FIND_SCC_SLOT
                LD      A, 1
                LD      (SCC_SEARCHED), A

CHECK_SAVED_SLOT:
                LD      A, (SCC_SLOT_ID)
                CP      0FFh
                JR      Z, NO_SCC_SLOT
                OR      A
                RET

NO_SCC_SLOT:
                SCF
                RET

GET_CURRENT_SLOT_P2:
                IN      A, (0A8h)
                RRCA
                RRCA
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
                RRCA                            ; 2 rotaciones: bits 5..4 (P2) -> bits 3..2
                RRCA
                AND     0Ch
                OR      80h
                OR      C
                RET

FIND_SCC_SLOT:
                LD      A, I
                PUSH    AF                      ; Proteger escaneo de slots frente a H.TIMI
                DI

                LD      B, 0
PRIM_LOOP:
                LD      HL, EXPTBL
                LD      E, B
                LD      D, 0
                ADD     HL, DE
                BIT     7, (HL)
                JR      NZ, EXP_SLOT_LOOP

                LD      A, B
                CALL    TEST_SLOT_HAS_SCC
                JR      NC, SCC_FOUND
                JR      NEXT_PRIM

EXP_SLOT_LOOP:
                LD      C, 0
SUB_LOOP:
                LD      A, C
                RLCA
                RLCA
                AND     0Ch
                OR      B
                OR      80h
                CALL    TEST_SLOT_HAS_SCC
                JR      NC, SCC_FOUND

                INC     C
                LD      A, C
                CP      4
                JR      C, SUB_LOOP

NEXT_PRIM:
                INC     B
                LD      A, B
                CP      4
                JR      C, PRIM_LOOP

                LD      A, (RAMAD2)
                LD      H, 080h
                CALL    ENASLT
                DI
                LD      A, 0FFh
                LD      (SCC_SLOT_ID), A

                POP     AF
                JP      PO, NO_SCC_EXIT
                EI
NO_SCC_EXIT:
                SCF
                RET

SCC_FOUND:
                LD      (SCC_SLOT_ID), A
                LD      A, 3Fh
                LD      (SCC_BANK0), A
                CALL    INIT_ALL_SCC_WAVES      ; Carga onda cuadrada inicial en los 4 bancos
                LD      A, (RAMAD2)
                LD      H, 080h
                CALL    ENASLT
                DI

                POP     AF
                JP      PO, SCC_FOUND_EXIT
                EI
SCC_FOUND_EXIT:
                OR      A
                RET

; ------------------------------------------------------------------------------
; TEST_SLOT_HAS_SCC
; Descarta RAM normal (comprobando que con 00h en 9000h NO sea escribible)
; y verifica que al poner 3Fh en 9000h SI aparezca la RAM de ondas en 9800h.
; ------------------------------------------------------------------------------
TEST_SLOT_HAS_SCC:
                ; 1. Jamas tocar ni probar el slot de RAM principal de Pagina 2
                LD      HL, RAMAD2
                CP      (HL)
                JR      Z, NOT_SCC_EARLY

                PUSH    BC
                PUSH    AF
                LD      H, 080h
                CALL    ENASLT
                DI

                ; Guardar bytes originales por si fuera otro expansor de RAM externo
                LD      A, (SCC_BANK0)
                LD      E, A
                LD      HL, SCC_DATA
                LD      D, (HL)

                ; 2. Con banco 00h en 9000h, en un SCC real 9800h es ROM (no escribible)
                XOR     A
                LD      (SCC_BANK0), A
                LD      A, D
                CPL
                LD      (HL), A
                CP      (HL)
                JR      Z, RESTORE_RAM_SLOT     ; Cambio: es RAM externa, NO un SCC

                ; 3. Activar ventana SCC (3Fh en 9000h): ahora 9800h DEBE ser escribible
                LD      A, 3Fh
                LD      (SCC_BANK0), A

                LD      A, 55h
                LD      (HL), A
                LD      A, (HL)
                CP      55h
                JR      NZ, NOT_SCC

                LD      A, 0AAh
                LD      (HL), A
                LD      A, (HL)
                CP      0AAh
                JR      NZ, NOT_SCC

                LD      (HL), D                 ; Restaurar primer byte de onda
                POP     AF                      ; Recupera A = Slot ID del SCC
                POP     BC
                OR      A                       ; Carry = 0 (SCC confirmado)
                RET

RESTORE_RAM_SLOT:
                LD      (HL), D
                LD      A, E
                LD      (SCC_BANK0), A
NOT_SCC:
                POP     AF
                POP     BC
NOT_SCC_EARLY:
                SCF
                RET

; ------------------------------------------------------------------------------
; INIT_ALL_SCC_WAVES: Inicializa los 4 bancos de onda SCC (9800h..987Fh) una
; sola vez al detectar el cartucho, sin sobrescribir ondas cargadas por usuario.
; ------------------------------------------------------------------------------
INIT_ALL_SCC_WAVES:
                LD      HL, SCC_DATA            ; 9800h (4 ondas x 32 bytes = 128 bytes)
                LD      C, 4
IAW_CH:
                LD      B, 16
IAW_POS:
                LD      (HL), 60
                INC     HL
                DJNZ    IAW_POS
                LD      B, 16
IAW_NEG:
                LD      (HL), -60
                INC     HL
                DJNZ    IAW_NEG
                DEC     C
                JR      NZ, IAW_CH
                RET

; ------------------------------------------------------------------------------
; Buffer circular FIFO al final del driver (8 canales * 128 slots * 8 B = 8 KB)
; Ubicado aqui para no desplazar TICK_CHANNELS_P1 (4054h) ni FUNC_PRESENCE.
; ------------------------------------------------------------------------------
; ------------------------------------------------------------------------------
; PITCH_TO_AY_PERIOD: Convierte pitch BBC (A=0..255) -> HL = periodo AY 12-bit
; (Para Konami SCC, usar DEC HL ya que f_SCC = 111860.78 / (div + 1))
; Destruye: AF, B, DE, HL
; ------------------------------------------------------------------------------
PITCH_TO_AY_PERIOD:
                LD      B, 0
DP48_LP:
                CP      48
                JR      C, DP48_OK
                SUB     48
                INC     B
                JR      DP48_LP
DP48_OK:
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

; AY-3-8910 / Konami SCC (111860.78 Hz) 1 octava BBC Micro (48x2 = 96 B)
AY_OCT_LUT:
                DB      97h,03h, 8Ah,03h, 7Dh,03h, 70h,03h, 64h,03h, 57h,03h, 4Bh,03h, 3Fh,03h    ; r= 0.. 7
                DB      33h,03h, 27h,03h, 1Ch,03h, 10h,03h, 05h,03h, 0FAh,02h, 0EFh,02h, 0E4h,02h    ; r= 8..15
                DB      0DAh,02h, 0CFh,02h, 0C5h,02h, 0BBh,02h, 0B1h,02h, 0A7h,02h, 9Dh,02h, 93h,02h    ; r=16..23
                DB      8Ah,02h, 81h,02h, 77h,02h, 6Eh,02h, 65h,02h, 5Dh,02h, 54h,02h, 4Bh,02h    ; r=24..31
                DB      43h,02h, 3Bh,02h, 33h,02h, 2Ah,02h, 23h,02h, 1Bh,02h, 13h,02h, 0Bh,02h    ; r=32..39
                DB      04h,02h, 0FCh,01h, 0F5h,01h, 0EEh,01h, 0E7h,01h, 0E0h,01h, 0D9h,01h, 0D2h,01h    ; r=40..47

ENV_TABLE:      DEFS MAX_ENVELOPES * ENV_ENTRY_SIZE, 0
FIFO_BUF:       DEFS NUM_CHANS * FIFO_MAX * 8, 0

END_OF_DEVICE_HANDLER:
