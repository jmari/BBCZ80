; ==============================================================================
; audiobios.asm - Driver de audio (Konami SCC + PSG AY-3-8910) para MSX-DOS 2
; Ensamblado objetivo: z88dk-z80asm (ORG 4000h, Pagina 1)
; ==============================================================================

KFUNC           EQU 0F88Fh      ; Area de trabajo en Pagina 3 para nombre opcional
ENASLT          EQU 0024h       ; BIOS: A = SlotID (Fxxx), H = Pagina (80h = P2)
EXPTBL          EQU 0FCC1h      ; Tabla de slots expandidos (4 bytes: 0..3)
SLTTBL          EQU 0FCC5h      ; Subslots activos por slot primario (4 bytes)
RAMAD2          EQU 0F343h      ; Slot de RAM de MSX-DOS 2 para Pagina 2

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
;   E = 4 : FUNC_BBC_ENVEL -> Guarda 14 bytes de envolvente desde buffer en HL
;   E = 5 : FUNC_WRITE_AY  -> Escribe A en registro AY (C = 0..13)
;   E = 6 : FUNC_READ_AY   -> Lee registro AY (C = 0..13) en A
;   E = 7 : FUNC_SET_TEMPO -> A = divisor tempo (1..255; 0 = consultar actual), devuelve A

MAX_ENVELOPES   EQU 8           ; (8 -> TICK_CHANNELS_P1 = 40C4h | 16 -> 4134h)
ENV_ENTRY_SIZE  EQU 14
NUM_CHANS       EQU 8
ENV_ENTRY_BYTES EQU 14          ; 14 bytes por definicion de ENVELOPE
FIFO_MAX        EQU 128           ; 4 notas en cola por canal (potencia de 2)
FIFO_MASK       EQU 127           ; Mascara para indice circular (0..3)

;---------------------FUNCIONES DEL MAPPER-------------------------------
    EXTERN INIT_MAPPER_POINTERS
    EXTERN GET_CURRENT_SEGMENT_P1
    PUBLIC MAPPER_JUMP_TABLE
    PUBLIC MAIN_SEGMENT

    ORG 4000h

START_OF_DEVICE_HANDLER:
                JR      EXEC_SCC_FUNCTION_ABS   ; +0 (4000h..4001h)
DEVICE_ID:      DEFB    151                     ; +2 (4002h)
DEVICE_NAME:    DEFM    "SCC+AY Audio Driver", 0 ; +3..+16h (20 bytes)
DEVICE_VERSION: DEFW    0001h                   ; +17h..+18h (4017h..4018h)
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
ENV_TABLE:      DEFS MAX_ENVELOPES * ENV_ENTRY_SIZE, 0 ; 4024h..4093h (si MAX_ENVELOPES=8)

; Estado por canal (8 canales: 0..2 AY, 3..7 SCC) -> 4094h..40C3h (48 bytes)
CH_DUR_LO:      DEFS NUM_CHANS, 0               ; Duracion restante (byte bajo, 0 = inactivo)
CH_DUR_HI:      DEFS NUM_CHANS, 0               ; Duracion restante (byte alto)
CH_VOL:         DEFS NUM_CHANS, 0               ; Volumen actual (0..15)
CH_ENV:         DEFS NUM_CHANS, 0               ; N envolvente activa (0 = ninguna, 1..MAX_ENVELOPES)
CH_ENV_STEP:    DEFS NUM_CHANS, 0               ; Contador de ticks del paso actual
CH_ENV_IDX:     DEFS NUM_CHANS, 0               ; Fase/paso actual dentro de la envolvente

; ------------------------------------------------------------------------------
; TICK_CHANNELS_P1  (Direccion exacta: 40C4h con MAX_ENVELOPES=8 | 4134h con 16)
; Ejecutada por AUDIO_ISR_P0 con el segmento del driver ya activo en Pagina 1.
; Gestiona divisor de tempo, cuenta atras de duracion, cola FIFO y envolventes.
; Preserva IX, IY y el estado de Pagina 1; restaura Pagina 2 (RAMAD2) si toca SCC.
; ------------------------------------------------------------------------------
TICK_CHANNELS_P1:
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
                JP      Z, TCK_NEXT_CHAN        ; Duracion 0 -> canal inactivo

                ; Si en este tick no toca descontar duracion por TEMPO_DIV, solo envolvente
                LD      A, (TCK_DO_DUR)
                OR      A
                JR      Z, TCK_ACTIVE_ENV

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

                ; Si llego a 0 tras decrementar (A = nuevo dur_hi, C = nuevo dur_lo)
                OR      C
                JR      NZ, TCK_ACTIVE_ENV

                ; --- Fin de nota: comprobar si hay siguiente nota en la cola FIFO ---
                LD      HL, FIFO_COUNT
                ADD     HL, DE
                LD      A, (HL)
                OR      A
                JR      Z, TCK_MUTE_CHAN        ; Cola vacia -> silenciar canal

                ; --- Sacar siguiente nota de FIFO y reproducirla ---
                DEC     (HL)                    ; FIFO_COUNT[ch]--
                LD      HL, FIFO_TAIL
                ADD     HL, DE
                LD      C, (HL)                 ; C = indice TAIL actual (0..3)
                LD      A, C
                INC     A
                AND     FIFO_MASK
                LD      (HL), A                 ; FIFO_TAIL[ch] = (TAIL + 1) & 3

                PUSH    BC                      ; Guarda B (indice de canal del bucle)
                LD      A, B                    ; A = canal (0..7)
                LD      B, C                    ; B = indice TAIL (0..3)
                CALL    FIFO_GET_PTR            ; HL = puntero a los 8 bytes en FIFO_BUF
                CALL    PLAY_NOTE_NOW           ; Lanza la siguiente nota (DI ya activo)
                POP     BC                      ; Restaura B (indice de canal)
                JR      TCK_NEXT_CHAN

TCK_MUTE_CHAN:
                ; --- Cola vacia: volumen a 0 y limpiar estado de envolvente ---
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

                LD      A, B                    ; A = canal (0..7)
                LD      C, 0                    ; C = volumen 0
                CALL    SET_HW_VOL
                JR      TCK_NEXT_CHAN

TCK_ACTIVE_ENV:
                ; --- Canal activo: comprobar si usa envolvente ---
                LD      HL, CH_ENV
                ADD     HL, DE
                LD      A, (HL)                 ; A = envolvente (0 = fija, 1..MAX_ENVELOPES)
                OR      A
                JR      Z, TCK_NEXT_CHAN
                CP      MAX_ENVELOPES + 1
                JR      NC, TCK_NEXT_CHAN       ; Ignora indices fuera de rango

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

                ; Avanzar contador de paso de envolvente (CH_ENV_STEP + B)
                LD      E, B
                LD      D, 0
                LD      HL, CH_ENV_STEP
                ADD     HL, DE
                INC     (HL)
                LD      A, (HL)
                CP      4                       ; Cada 4 ticks avanza 1 nivel
                JR      C, TCK_NEXT_CHAN
                LD      (HL), 0

                ; Decrementar volumen actual si > 0 (CH_VOL + B)
                LD      HL, CH_VOL
                ADD     HL, DE
                LD      A, (HL)
                OR      A
                JR      Z, TCK_APPLY_VOL
                DEC     A
                LD      (HL), A

TCK_APPLY_VOL:
                LD      C, A                    ; C = nuevo volumen (0..15)
                LD      A, B                    ; A = canal (0..7)
                CALL    SET_HW_VOL

TCK_NEXT_CHAN:
                INC     B
                LD      A, B
                CP      NUM_CHANS
                JP      C, TCK_LOOP

                POP     IX
                RET

; ------------------------------------------------------------------------------
; SET_HW_VOL
; Entrada: A = canal (0..2 AY, 3..7 SCC), C = volumen (0..15)
; Preserva BC, DE y HL.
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
; Despachador principal EXTBIO
; ------------------------------------------------------------------------------
EXEC_SCC_FUNCTION:
                PUSH    AF
                LD      A, E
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

; Variables auxiliares (detras de TICK_CHANNELS_P1 para no alterar 40C4h)
MAPPER_INITED:      DB 0
MAPPER_JUMP_TABLE:  DEFW 0
MAIN_SEGMENT:       DEFW 0              ; 2 bytes requerido por mapper.asm
SND_DUR_LO:         DB 0
SND_DUR_HI:         DB 0
SCC_EN_MIRROR:      DB 0                ; Copia en RAM de SCC_REG_ENABLE (988Fh es W/O)

; Variables de tempo y cola FIFO (detras de TICK_CHANNELS_P1 para no mover 40C4h)
TEMPO_DIV:          DB 1                ; Divisor de tempo (1 = 50Hz normal, >1 mas lento)
TEMPO_CNT:          DB 1                ; Contador actual del divisor de tempo
TCK_DO_DUR:         DB 0                ; Flag temporal de tick de duracion en ISR
FIFO_HEAD:          DEFS NUM_CHANS, 0   ; Indice de escritura por canal (0..3)
FIFO_TAIL:          DEFS NUM_CHANS, 0   ; Indice de lectura por canal (0..3)
FIFO_COUNT:         DEFS NUM_CHANS, 0   ; Notas pendientes por canal (0..4)

; ------------------------------------------------------------------------------
; E = 0 : FUNC_PRESENCE
; Salida: A = DEVICE_ID (151)
;         BC = DEVICE_VERSION
;         L = Segmento activo actualmente en Pagina 1 (el del driver)
; ------------------------------------------------------------------------------
FUNC_PRESENCE:
                POP     AF
                PUSH    DE

                ; Inicializar punteros del mapper una sola vez si hace falta
                LD      A, (MAPPER_INITED)
                OR      A
                JR      NZ, PRESENCE_MAPPER_OK
                CALL    INIT_MAPPER_POINTERS
                JR      C, PRESENCE_MAPPER_OK
                LD      A, 1
                LD      (MAPPER_INITED), A

PRESENCE_MAPPER_OK:
                LD      HL, DEVICE_NAME
                LD      DE, KFUNC
                CALL    COPY_STR

                CALL    GET_CURRENT_SEGMENT_P1  ; A = segmento actual en Pagina 1
                LD      L, A
                LD      H, 0

                POP     DE
                LD      A, (DEVICE_ID)
                LD      BC, (DEVICE_VERSION)
                OR      A                       ; Carry = 0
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
; FIFO_GET_PTR: Calcula puntero al slot de 8 bytes en FIFO_BUF
; Entrada: A = canal interno (0..7), B = indice en cola (0..3)
; Salida:  HL = FIFO_BUF + (canal * 32) + (indice * 8)
; Destruye: AF, DE
; ------------------------------------------------------------------------------
; ------------------------------------------------------------------------------
; FIFO_GET_PTR: Calcula puntero al slot de 8 bytes en FIFO_BUF (FIFO_MAX = 128)
; Entrada: A = canal interno (0..7), B = indice en cola (0..127)
; Salida:  HL = FIFO_BUF + (canal * 1024) + (indice * 8)
; Destruye: AF, DE
; ------------------------------------------------------------------------------
FIFO_GET_PTR:
                ; 1. HL = indice * 8  (0..1016 -> 0000h..03F8h, solo bits 1..0 en H)
                LD      L, B
                LD      H, 0
                ADD     HL, HL                  ; * 2
                ADD     HL, HL                  ; * 4
                ADD     HL, HL                  ; * 8

                ; 2. Sumar canal * 1024 en H (canal << 2 -> bits 4..2 de H)
                ADD     A, A                    ; canal * 2
                ADD     A, A                    ; canal * 4 (00h..1Ch)
                OR      H                       ; Combina bits 4..2 (canal) con bits 1..0 (indice)
                LD      H, A                    ; HL = 0000h..1FF8h

                ; 3. Sumar direccion base FIFO_BUF
                LD      DE, FIFO_BUF
                ADD     HL, DE
                RET
; ------------------------------------------------------------------------------
; E = 3 : FUNC_BBC_SOUND (Estandar BBC BASIC con cola FIFO y mascara &10 flush)
; Entrada: HL = Puntero a SCRAP (4 palabras = 8 bytes en little-endian):
;          +0..+1: channel (BBC: 0 ruido, 1..3 AY, 4..8 SCC; bit 4 = &10 flush)
;          +2..+3: amplitude (-15..0 volumen fijo; 1..MAX_ENVELOPES envolvente)
;          +4..+5: pitch (0..255)
;          +6..+7: duration (0 = silencia, 1..254 = 1/20s, -1/FFFFh = infinita)
; Salida:  A = 0, Carry = 0 si OK; A = 0FFh, Carry = 1 si error SCC
; ------------------------------------------------------------------------------
SND_IS_NOISE:   DB      0                       ; 0 = Tono normal, 1 = Ruido (Canal 0)

FUNC_BBC_SOUND:
                POP     AF                      ; Limpia el PUSH AF del despachador
                PUSH    HL                      ; Guarda puntero original a SCRAP

                ; 1. Determinar canal interno (0..7) sin tocar aun variables de reproduccion
                LD      A, (HL)               
                AND     0Fh                     ; Ignora nibbles altos de control (&10 flush)
                CP      15                      ; ¿Canal 15 = comando especial TEMPO?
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
                JR      NC, BBC_SND_DONE        ; Cola llena (4 notas): descartar sin colgar

                INC     (HL)                    ; FIFO_COUNT[ch]++
                LD      HL, FIFO_HEAD
                ADD     HL, BC
                LD      B, (HL)                 ; B = indice HEAD actual (0..3)
                LD      A, B
                INC     A
                AND     FIFO_MASK
                LD      (HL), A                 ; FIFO_HEAD[ch] = (HEAD + 1) & 3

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
                LD      A, C                    ; Indice de envolvente (1..MAX_ENVELOPES)
                CP      MAX_ENVELOPES + 1
                JR      C, ENV_IDX_VALID
                LD      A, 15                   ; Si pasa de rango, tratar como vol max fijo
                LD      (SND_VOL), A
                XOR     A
                JR      STORE_ENV_STATE
ENV_IDX_VALID:
                PUSH    AF
                LD      A, 15                   ; Volumen inicial de arranque para la envolvente
                LD      (SND_VOL), A
                POP     AF                      ; A = n envolvente (1..MAX_ENVELOPES)

STORE_ENV_STATE:
                ; Guardar CH_ENV, CH_VOL y resetear pasos para este canal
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

                XOR     A
                LD      HL, CH_ENV_STEP
                ADD     HL, BC
                LD      (HL), A
                LD      HL, CH_ENV_IDX
                ADD     HL, BC
                LD      (HL), A
                POP     HL

                ; 3. Leer pitch (+4..+5) en DE
                INC     HL
                LD      E, (HL)                 ; E = pitch low
                INC     HL
                LD      D, (HL)                 ; D = pitch high

                ; 4. Leer duracion (+6..+7) y convertir de 1/20s a ticks (50 Hz = x2.5)
                INC     HL
                LD      C, (HL)                 ; C = dur low
                INC     HL
                LD      B, (HL)                 ; B = dur high

                LD      A, B
                OR      C
                JR      NZ, CHECK_INF_DUR

                ; Duracion == 0 -> silenciar inmediatamente y dejar duracion en 0
                XOR     A
                LD      (SND_VOL), A
                LD      (SND_DUR_LO), A
                LD      (SND_DUR_HI), A
                JR      ROUTE_CHANNEL

CHECK_INF_DUR:
                LD      A, B
                AND     C
                CP      0FFh                    ; Duracion == -1 (FFFFh)?
                JR      NZ, CALC_TICKS_50HZ
                LD      HL, 0FFFFh              ; Casi infinita (~21 min a 50 Hz)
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
BBC_SET_TEMPO_CMD:
                INC     HL
                INC     HL                      ; Apunta al 2º parámetro (+2 = tempo)
                LD      A, (HL)
                OR      A
                JR      NZ, BBC_TEMPO_OK
                INC     A                       ; Si pasan 0, forzar mínimo 1
BBC_TEMPO_OK:
                LD      (TEMPO_DIV), A
                LD      (TEMPO_CNT), A
                POP     HL                      ; Restaura HL = SCRAP
                XOR     A                       ; A = 0, Carry = 0
                RET

; --- Enrutamiento a PSG AY-3-8910 (canales internos 0..2 -> AY A..C) ---
SOUND_TO_AY:
                PUSH    HL                      ; Conserva HL (nota)

                ; Es canal 0 (Ruido)?
                LD      A, (SND_IS_NOISE)
                OR      A
                JR      NZ, SOUND_TO_AY_NOISE

                ; Calcular periodo de 12 bits del AY a partir de DE
                LD      HL, 0300h
                LD      A, D
                OR      A
                JR      NZ, AY_PERIOD_READY
                LD      A, E
                CP      250
                JR      C, AY_CALC_OK
                LD      A, 250
AY_CALC_OK:
                LD      L, A
                LD      H, 0
                ADD     HL, HL                  ; HL = pitch * 2
                EX      DE, HL
                LD      HL, 600
                OR      A
                SBC     HL, DE                  ; HL = 600 - (pitch * 2)
                JR      NC, AY_PERIOD_READY
                LD      HL, 0020h               ; Limite minimo de periodo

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

                ; Convertir pitch (DE) a divisor SCC de 12 bits en 16 bits (sin overflow)
                ; ANTES de mapear el SCC en Pagina 2 para minimizar el tiempo mapeado
                LD      HL, 0080h
                LD      A, D
                OR      A
                JR      NZ, SCC_DIV_READY

                LD      A, E
                CP      250
                JR      C, SCC_PITCH_OK
                LD      A, 250
SCC_PITCH_OK:
                LD      L, A
                LD      H, 0
                LD      D, H
                LD      E, L                    ; DE = pitch (16 bits)
                ADD     HL, HL                  ; HL = pitch * 2
                ADD     HL, DE                  ; HL = pitch * 3 (en 16 bits, hasta 750)
                EX      DE, HL                  ; DE = pitch * 3
                LD      HL, 1000
                OR      A
                SBC     HL, DE                  ; HL = 1000 - (pitch * 3)
                JR      NC, SCC_DIV_READY
                LD      HL, 0040h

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

                CALL    INIT_CHANNEL_WAVE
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

INIT_CHANNEL_WAVE:
                LD      A, (SND_SCC_CH)
                CP      4                       ; Canales SCC 3 y 4 comparten onda en 9860h
                JR      C, WAVE_CH_OK
                LD      A, 3                    ; Evita desbordar sobre 9880h (frecuencias/vol)
WAVE_CH_OK:
                RLCA
                RLCA
                RLCA
                RLCA
                RLCA
                LD      C, A
                LD      B, 0
                LD      HL, SCC_DATA
                ADD     HL, BC

                LD      B, 16
WAVE_POS:
                LD      (HL), 60
                INC     HL
                DJNZ    WAVE_POS

                LD      B, 16
WAVE_NEG:
                LD      (HL), -60
                INC     HL
                DJNZ    WAVE_NEG
                RET

END_OF_DEVICE_HANDLER:

FIFO_BUF:           DEFS NUM_CHANS * FIFO_MAX * 8, 0 ; 8 canales * 128 slots * 8 bytes = 8192 bytes
