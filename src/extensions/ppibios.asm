; ==============================================================================
; ppibios.asm (PPI.LIB) - Driver de Perifericos MSX (Joystick, Arkanoid Vaus,
;                         Teclado Matricial NEWKEY y Raton MSX) para BBC BASIC
; Ensamblado objetivo: z88dk-z80asm (ORG 4000h, Pagina 1) cargado con ld.com
; ==============================================================================

KFUNC           EQU 0F8AFh      ; Area de trabajo en Pagina 3 para nombre opcional

; Puertos del PSG (AY-3-8910 / YM2149) en MSX
AY_REG_PORT     EQU 0A0h        ; Seleccion de registro (0..15)
AY_WRITE_PORT   EQU 0A1h        ; Escritura en registro seleccionado
AY_READ_PORT    EQU 0A2h        ; Lectura de registro seleccionado

; Variables BIOS MSX en Pagina 3
NEWKEY          EQU 0FBE5h      ; Matriz de teclado MSX (11 filas, logica negativa)

; Limites de coordenadas BBC BASIC para MOUSE
MOUSE_MAX_X     EQU 1279
MOUSE_MAX_Y     EQU 1023

; Funciones expuestas mediante EXTBIO (D = DEVICE_ID = 152, E = funcion):
;   E = 0 : FUNC_PRESENCE  -> A = 152, BC = version (0010h)
;   E = 1 : FUNC_BBC_ADVAL -> HL = SCRAP (+0..+1 canal -> +2..+3 resultado 16b)
;   E = 2 : FUNC_BBC_MOUSE -> HL = SCRAP (+0..+1 X, +2..+3 Y, +4..+5 botones)
;   E = 3 : FUNC_MOUSE_CFG -> HL = SCRAP (+0: 0=Puerto 1, 1=Puerto 2, 2=Centrar)
;   E = 4 : FUNC_READ_JOY  -> A = puerto (1 o 2) -> A = mascara 6 bits (0..63)
;   E = 5 : FUNC_READ_VAUS -> A = puerto (1 o 2), HL = SCRAP -> +2..+3 raw 16b

    ORG 4000h

START_OF_DEVICE_HANDLER:
                JR      EXEC_PPI_FUNCTION_ABS   ; +0 (4000h..4001h)
DEVICE_ID:      DEFB    152                     ; +2 (4002h) VDU=150, AUDIO=151
DEVICE_NAME:    DEFM    "BBC PPI Driver", 0     ; +3..+11h (15 bytes, < 16)
DEVICE_VERSION: DEFW    0012h                   ; +12h..+13h (Version 1.2)
EXEC_PPI_FUNCTION_ABS:
                JP      EXEC_PPI_FUNCTION       ; +14h..+16h

; ------------------------------------------------------------------------------
; Despachador principal EXTBIO
; ------------------------------------------------------------------------------
EXEC_PPI_FUNCTION:
                PUSH    AF
                LD      A, E
                OR      A
                JP      Z, FUNC_PRESENCE
                CP      1
                JP      Z, FUNC_BBC_ADVAL
                CP      2
                JP      Z, FUNC_BBC_MOUSE
                CP      3
                JP      Z, FUNC_MOUSE_CFG
                CP      4
                JP      Z, FUNC_READ_JOY
                CP      5
                JP      Z, FUNC_READ_VAUS
                POP     AF
                RET

COPY_STR:
                LD      A, (HL)
                LDI
                OR      A
                JR      NZ, COPY_STR
                RET

; ------------------------------------------------------------------------------
; E = 0 : FUNC_PRESENCE
; Salida: A = DEVICE_ID (152), BC = DEVICE_VERSION (0010h)
; ------------------------------------------------------------------------------
FUNC_PRESENCE:
                POP     AF
                PUSH    DE
                LD      HL, DEVICE_NAME
                LD      DE, KFUNC
                CALL    COPY_STR
                POP     DE
                LD      A, (DEVICE_ID)
                LD      BC, (DEVICE_VERSION)
                OR      A                       ; Carry = 0
                RET

; ------------------------------------------------------------------------------
; E = 1 : FUNC_BBC_ADVAL
; Entrada: HL = puntero a SCRAP en Pagina 0 (+0..+1 = canal n con signo)
; Salida:  (SCRAP+2..+3) = resultado 16 bits, HL = SCRAP, A = 0, Carry = 0
; ------------------------------------------------------------------------------
FUNC_BBC_ADVAL:
                POP     AF
                PUSH    HL                      ; Preservar puntero SCRAP
                LD      E, (HL)                 ; Canal byte bajo
                INC     HL
                LD      D, (HL)                 ; Canal byte alto
                EX      DE, HL                  ; HL = canal n (16 bits)
                CALL    PPI_ADVAL               ; HL = valor leido (16 bits)
                EX      DE, HL                  ; DE = resultado
                POP     HL                      ; HL = SCRAP
                PUSH    HL
                INC     HL
                INC     HL                      ; HL = SCRAP + 2
                LD      (HL), E
                INC     HL
                LD      (HL), D
                POP     HL                      ; Restaura HL = SCRAP
                XOR     A                       ; A = 0, Carry = 0
                RET

; ------------------------------------------------------------------------------
; E = 2 : FUNC_BBC_MOUSE
; Entrada: HL = puntero a SCRAP en Pagina 0
; Salida:  (SCRAP+0..+1) = X (0..1279)
;          (SCRAP+2..+3) = Y (0..1023)
;          (SCRAP+4..+5) = botones (4=Izq, 1=Der)
;          HL = SCRAP, A = 0, Carry = 0
; ------------------------------------------------------------------------------
FUNC_BBC_MOUSE:
                POP     AF
                PUSH    HL                      ; Preservar SCRAP
                CALL    PPI_READ_MOUSE
                POP     HL                      ; HL = SCRAP
                PUSH    HL
                LD      DE, (MOUSE_X)
                LD      (HL), E
                INC     HL
                LD      (HL), D
                INC     HL
                LD      DE, (MOUSE_Y)
                LD      (HL), E
                INC     HL
                LD      (HL), D
                INC     HL
                LD      A, (MOUSE_BTN)
                LD      (HL), A
                INC     HL
                LD      (HL), 0
                POP     HL                      ; Restaura HL = SCRAP
                XOR     A
                RET

; ------------------------------------------------------------------------------
; E = 3 : FUNC_MOUSE_CFG
; Entrada: HL = SCRAP (+0: 0 = Puerto 1, 1 = Puerto 2, 2 = Centrar 640,512)
; ------------------------------------------------------------------------------
FUNC_MOUSE_CFG:
                POP     AF
                LD      A, (HL)
                CALL    PPI_MOUSE_CFG_A
                XOR     A
                RET

; ------------------------------------------------------------------------------
; E = 4 : FUNC_READ_JOY (llamada directa ensamblador)
; Entrada: A = puerto (1 o 2)
; Salida:  A = mascara positiva 6 bits (1=Arr,2=Aba,4=Izq,8=Der,16=A,32=B)
; ------------------------------------------------------------------------------
FUNC_READ_JOY:
                POP     AF
                CALL    PSG_READ_JOY
                LD      A, L
                OR      A
                RET

; ------------------------------------------------------------------------------
; E = 5 : FUNC_READ_VAUS (llamada directa ensamblador)
; Entrada: A = puerto (1 o 2), HL = SCRAP
; Salida:  (SCRAP+2..+3) = raw 16b (bits 0..8 pos 0..511, bit 15 = boton)
; ------------------------------------------------------------------------------
FUNC_READ_VAUS:
                POP     AF
                PUSH    HL
                CALL    PSG_READ_VAUS
                EX      DE, HL
                POP     HL
                PUSH    HL
                INC     HL
                INC     HL
                LD      (HL), E
                INC     HL
                LD      (HL), D
                POP     HL
                XOR     A
                RET

; ==============================================================================
; PPI_ADVAL: Despachador de canales ADVAL(n) (compatibilidad 1:1 con ppi.bbc)
;   0         = Disparos combinados (b0=Esp, b1=J1A, b2=J2A, b3=J1B, b4=J2B)
;   1 / 2     = FNjoy(1) / FNjoy(2) -> 0..15 (1=Arr, 2=Aba, 4=Izq, 8=Der)
;   3 / 4     = Joy 1 / Joy 2 completo 6 bits (0..63: dirs + 16=A + 32=B)
;   5 / 6     = FNvaus(1) / FNvaus(2) -> 0..511 (actualiza VAUS_BTN1/2)
;   7 / 8     = FNvaus_btn P1 / P2 -> -1 (TRUE) o 0 (FALSE)
;   15 / 16   = Vaus P1 / P2 crudo (bits 0..8 pos, bit 15 boton)
;   20..24    = FNtrig(0..4) individual booleano (-1 / 0)
;   30..32    = Config raton: 30=Puerto 1, 31=Puerto 2, 32=Centrar (640,512)
;   -1..-11   = FNkeyrow(0..10): fila completa NEWKEY invertida (0..255)
;   -100..-187= FNkey(r, b): n = -(100 + r*8 + b) -> -1 (TRUE) o 0 (FALSE)
; Entrada: HL = canal n (16 bits con signo)
; Salida:  HL = valor leido (16 bits)
; ==============================================================================
PPI_ADVAL:
                BIT     7, H
                JP      NZ, PA_NEG
                LD      A, H
                OR      A
                JP      NZ, PA_ZERO

                LD      A, L
                OR      A
                JP      Z, PA_TRIGS             ; 0: Disparos combinados
                CP      1
                JP      Z, PA_JOY1              ; 1: FNjoy(1)
                CP      2
                JP      Z, PA_JOY2              ; 2: FNjoy(2)
                CP      3
                JP      Z, PA_RAW1              ; 3: Joy 1 6 bits
                CP      4
                JP      Z, PA_RAW2              ; 4: Joy 2 6 bits
                CP      5
                JP      Z, PA_VAUS1             ; 5: FNvaus(1)
                CP      6
                JP      Z, PA_VAUS2             ; 6: FNvaus(2)
                CP      7
                JP      Z, PA_VBTN1             ; 7: FNvaus_btn P1
                CP      8
                JP      Z, PA_VBTN2             ; 8: FNvaus_btn P2
                CP      10
                JP      Z, PA_RAW1              ; 10: Alias Joy 1 6 bits (0..63)
                CP      11
                JP      Z, PA_RAW2              ; 11: Alias Joy 2 6 bits (0..63)
                CP      12
                JP      Z, PA_VBTNS             ; 12: Botones Vaus (b0=P1, b1=P2)
                CP      15
                JP      Z, PA_VRAW1             ; 15: Vaus P1 crudo
                CP      16
                JP      Z, PA_VRAW2             ; 16: Vaus P2 crudo
                CP      20
                JP      Z, PA_TRG0              ; 20: FNtrig(0) Espacio
                CP      21
                JP      Z, PA_TRG1              ; 21: FNtrig(1) J1-A
                CP      22
                JP      Z, PA_TRG2              ; 22: FNtrig(2) J2-A
                CP      23
                JP      Z, PA_TRG3              ; 23: FNtrig(3) J1-B
                CP      24
                JP      Z, PA_TRG4              ; 24: FNtrig(4) J2-B
                CP      30
                JP      Z, PA_MCFG0             ; 30: Raton Puerto 1
                CP      31
                JP      Z, PA_MCFG1             ; 31: Raton Puerto 2
                CP      32
                JP      Z, PA_MCFG2             ; 32: Centrar raton

PA_ZERO:
                LD      HL, 0
                RET

PA_TRUE:
                LD      HL, 0FFFFh              ; -1 (TRUE en BBC BASIC)
                RET

; --- Canales negativos: teclado matricial via NEWKEY (0FBE5h) ---
PA_NEG:
                LD      A, H
                INC     A                       ; Solo valido H = FFh (-1..-256)
                JR      NZ, PA_ZERO
                LD      A, L
                OR      A                       ; -256 -> 0
                JR      Z, PA_ZERO
                NEG                             ; A = 1..255 (-n)
                CP      12
                JR      C, PA_KEYROW            ; -1..-11 -> FNkeyrow(0..10)
                SUB     100
                JR      C, PA_ZERO
                CP      88                      ; 11 filas x 8 bits = 88 teclas
                JR      NC, PA_ZERO

                ; FNkey(r, b): A = r*8 + b
                LD      C, A
                AND     07h
                LD      E, A
                LD      D, 0
                LD      HL, BIT_MASK_TBL
                ADD     HL, DE
                LD      B, (HL)                 ; B = 1 << bit
                LD      A, C
                RRCA
                RRCA
                RRCA
                AND     0Fh                     ; A = fila (0..10)
                LD      E, A
                LD      HL, NEWKEY
                ADD     HL, DE
                LD      A, (HL)                 ; Logica negativa MSX: 0 = pulsada
                AND     B
                JR      NZ, PA_ZERO
                JR      PA_TRUE

PA_KEYROW:
                DEC     A                       ; Fila 0..10
                LD      E, A
                LD      D, 0
                LD      HL, NEWKEY
                ADD     HL, DE
                LD      A, (HL)
                CPL                             ; Bit 1 = tecla pulsada (FNkeyrow)
                LD      L, A
                LD      H, 0
                RET

; --- ADVAL(0): Disparos combinados (b0=Esp, b1=J1A, b2=J2A, b3=J1B, b4=J2B) ---
PA_TRIGS:
                LD      C, 0
                LD      A, (NEWKEY + 8)         ; Fila 8 bit 0 = Espacio
                BIT     0, A
                JR      NZ, PT_J1
                SET     0, C
PT_J1:
                LD      A, 1
                CALL    PSG_READ_JOY
                BIT     4, L
                JR      Z, PT_J1B
                SET     1, C
PT_J1B:
                BIT     5, L
                JR      Z, PT_J2
                SET     3, C
PT_J2:
                LD      A, 2
                CALL    PSG_READ_JOY
                BIT     4, L
                JR      Z, PT_J2B
                SET     2, C
PT_J2B:
                BIT     5, L
                JR      Z, PT_DONE
                SET     4, C
PT_DONE:
                LD      L, C
                LD      H, 0
                RET

; --- ADVAL(1..2): FNjoy(1) / FNjoy(2) -> 0..15 ---
PA_JOY1:
                LD      A, 1
                CALL    PSG_READ_JOY
                LD      A, L
                AND     0Fh
                LD      L, A
                RET

PA_JOY2:
                LD      A, 2
                CALL    PSG_READ_JOY
                LD      A, L
                AND     0Fh
                LD      L, A
                RET

; --- ADVAL(3..4): Joy 1 / Joy 2 completo 6 bits (0..63) ---
PA_RAW1:
                LD      A, 1
                JP      PSG_READ_JOY

PA_RAW2:
                LD      A, 2
                JP      PSG_READ_JOY

; --- ADVAL(5..6): FNvaus(1) / FNvaus(2) -> 0..511 ---
PA_VAUS1:
                LD      A, 1
                CALL    PSG_READ_VAUS
                LD      A, H
                AND     80h
                LD      (VAUS_BTN1), A
                LD      A, H
                AND     01h
                LD      H, A
                RET

PA_VAUS2:
                LD      A, 2
                CALL    PSG_READ_VAUS
                LD      A, H
                AND     80h
                LD      (VAUS_BTN2), A
                LD      A, H
                AND     01h
                LD      H, A
                RET

; --- ADVAL(7..8): FNvaus_btn P1 / P2 -> -1 (TRUE) o 0 (FALSE) ---
PA_VBTN1:
                LD      A, (VAUS_BTN1)
                OR      A
                JP      Z, PA_ZERO
                JP      PA_TRUE

PA_VBTN2:
                LD      A, (VAUS_BTN2)
                OR      A
                JP      Z, PA_ZERO
                JP      PA_TRUE

; --- ADVAL(12): Botones Arkanoid combinados (b0 = P1, b1 = P2) ---
PA_VBTNS:
                LD      C, 0
                LD      A, (VAUS_BTN1)
                OR      A
                JR      Z, PVB_P2
                SET     0, C
PVB_P2:
                LD      A, (VAUS_BTN2)
                OR      A
                JR      Z, PVB_DONE
                SET     1, C
PVB_DONE:
                LD      L, C
                LD      H, 0
                RET

; --- ADVAL(15..16): Lectura cruda Vaus (bits 0..8 pos, bit 15 boton) ---
PA_VRAW1:
                LD      A, 1
                JP      PSG_READ_VAUS

PA_VRAW2:
                LD      A, 2
                JP      PSG_READ_VAUS

; --- ADVAL(20..24): FNtrig(0..4) individual booleano (-1 / 0) ---
PA_TRG0:
                LD      A, (NEWKEY + 8)
                BIT     0, A
                JP      NZ, PA_ZERO
                JP      PA_TRUE

PA_TRG1:
                LD      A, 1
                CALL    PSG_READ_JOY
                BIT     4, L
                JP      Z, PA_ZERO
                JP      PA_TRUE

PA_TRG2:
                LD      A, 2
                CALL    PSG_READ_JOY
                BIT     4, L
                JP      Z, PA_ZERO
                JP      PA_TRUE

PA_TRG3:
                LD      A, 1
                CALL    PSG_READ_JOY
                BIT     5, L
                JP      Z, PA_ZERO
                JP      PA_TRUE

PA_TRG4:
                LD      A, 2
                CALL    PSG_READ_JOY
                BIT     5, L
                JP      Z, PA_ZERO
                JP      PA_TRUE

; --- ADVAL(30..32): Configuracion rapida de raton desde BASIC ---
PA_MCFG0:
                XOR     A
                CALL    PPI_MOUSE_CFG_A
                JP      PA_ZERO

PA_MCFG1:
                LD      A, 1
                CALL    PPI_MOUSE_CFG_A
                JP      PA_ZERO

PA_MCFG2:
                LD      A, 2
                CALL    PPI_MOUSE_CFG_A
                JP      PA_ZERO

; ==============================================================================
; PSG_READ_JOY: Portado 1:1 de .PPI_JOY% en ppi.bbc
;   Entrada: A = 1 (Puerto 1) o 2 (Puerto 2)
;   Salida:  HL = bits 0..5 (1=Arr, 2=Aba, 4=Izq, 8=Der, 16=TrigA, 32=TrigB)
;   Preserva: estado de interrupciones (IFF2) y PSG R#15 original
; ==============================================================================
PSG_READ_JOY:
                PUSH    BC                      ; Preservar BC (PA_TRIGS acumula en C)
                LD      B, A
                LD      A, I
                PUSH    AF                      ; Guardar IFF2
                DI

                ; Asegurar PSG R#7: bit 7 = 1 (R15 salida), bit 6 = 0 (R14 entrada)
                LD      A, 7
                OUT     (AY_REG_PORT), A
                IN      A, (AY_READ_PORT)
                AND     0BFh
                OR      80h
                OUT     (AY_WRITE_PORT), A

                ; Guardar PSG R#15 original y seleccionar puerto
                LD      A, 15
                OUT     (AY_REG_PORT), A
                IN      A, (AY_READ_PORT)
                PUSH    AF                      ; [SP] = R#15, [SP+2] = IFF2
                AND     80h                     ; Preservar bit 7 (Kana LED)
                OR      0Fh                     ; Puerto 1: pin8=0, pins6/7=1
                LD      C, A
                LD      A, B
                CP      2
                JR      Z, PRJ_P2
                LD      A, C
                JR      PRJ_RD
PRJ_P2:
                LD      A, C
                OR      40h                     ; Puerto 2: bit 6 = 1
PRJ_RD:
                OUT     (AY_WRITE_PORT), A
                LD      A, 14
                OUT     (AY_REG_PORT), A
                IN      A, (AY_READ_PORT)
                CPL
                AND     3Fh
                LD      L, A
                LD      H, 0

                ; Restaurar PSG R#15 original
                LD      A, 15
                OUT     (AY_REG_PORT), A
                POP     AF
                OUT     (AY_WRITE_PORT), A

                ; Restaurar estado previo de interrupciones
                POP     AF
                JP      PO, PRJ_NO_EI
                EI
PRJ_NO_EI:
                POP     BC
                RET

; ==============================================================================
; PSG_READ_VAUS: Portado 1:1 de .PPI_VAUS% en ppi.bbc (Arkanoid Vaus 9 bits)
;   Entrada: A = 1 (Puerto 1) o 2 (Puerto 2)
;   Salida:  HL = bits 0..8 posicion (0..511), bit 15 = boton (1 = pulsado)
;   Preserva: estado de interrupciones (IFF2) y PSG R#15 original
; ==============================================================================
PSG_READ_VAUS:
                LD      B, A
                LD      A, I
                PUSH    AF                      ; Guardar IFF2
                DI

                ; Asegurar PSG R#7: bit 7 = 1 (R15 salida), bit 6 = 0 (R14 entrada)
                LD      A, 7
                OUT     (AY_REG_PORT), A
                IN      A, (AY_READ_PORT)
                AND     0BFh
                OR      80h
                OUT     (AY_WRITE_PORT), A

                ; Guardar PSG R#15 original
                LD      A, 15
                OUT     (AY_REG_PORT), A
                IN      A, (AY_READ_PORT)
                PUSH    AF                      ; [SP] = R#15, [SP+2] = IFF2
                AND     80h                     ; Preservar Kana LED
                LD      C, A
                LD      A, B
                CP      2
                JR      Z, VAUS_P2
                LD      D, 10h                  ; Puerto 1: Pin 8 = LATCH
                LD      E, 01h                  ; Puerto 1: Pin 6 = CLOCK
                JR      VAUS_GO
VAUS_P2:
                SET     6, C                    ; Seleccionar Puerto 2
                LD      D, 20h                  ; Puerto 2: Pin 8 = LATCH
                LD      E, 04h                  ; Puerto 2: Pin 6 = CLOCK
VAUS_GO:
                LD      A, C
                OR      D
                OUT     (AY_WRITE_PORT), A      ; LATCH = 1
                LD      B, 12
VAUS_DLY:
                DJNZ    VAUS_DLY
                LD      A, C
                OUT     (AY_WRITE_PORT), A      ; LATCH = 0

                LD      HL, 0
                LD      B, 9
VAUS_LP:
                LD      A, 14
                OUT     (AY_REG_PORT), A
                IN      A, (AY_READ_PORT)
                RRA                             ; Bit 0 (Pin 1 = DATA) -> Carry
                ADC     HL, HL
                LD      A, 15
                OUT     (AY_REG_PORT), A
                LD      A, C
                OR      E
                OUT     (AY_WRITE_PORT), A      ; CLOCK = 1
                LD      A, C
                OUT     (AY_WRITE_PORT), A      ; CLOCK = 0
                DJNZ    VAUS_LP

                LD      A, 14
                OUT     (AY_REG_PORT), A
                IN      A, (AY_READ_PORT)
                AND     02h                     ; Bit 1 (Pin 2 = boton Vaus)
                JR      NZ, VAUS_NOBTN
                SET     7, H                    ; Bit 15 = 1 si pulsado
VAUS_NOBTN:
                LD      A, 15
                OUT     (AY_REG_PORT), A
                POP     AF                      ; Restaurar R#15 original
                OUT     (AY_WRITE_PORT), A

                POP     AF                      ; Restaurar IFF2 original
                JP      PO, VAUS_NO_EI
                EI
VAUS_NO_EI:
                RET

; ==============================================================================
; PPI_MOUSE_CFG_A / PPI_READ_MOUSE: Soporte Raton MSX (4 nibbles en Pin 8)
; ==============================================================================
PPI_MOUSE_CFG_A:
                CP      2
                JR      Z, PMC_CENTER
                AND     01h
                LD      (MOUSE_PORT), A
                RET
PMC_CENTER:
                LD      HL, 640
                LD      (MOUSE_X), HL
                LD      HL, 512
                LD      (MOUSE_Y), HL
                RET

PPI_READ_MOUSE:
                LD      A, (MOUSE_PORT)
                OR      A
                JR      NZ, MR_P2
                LD      D, 0Fh                  ; Puerto 1: b6=0, pin8=0, pins6/7=1
                LD      E, 10h                  ; Mascara Pin 8 P1
                JR      MR_GO
MR_P2:
                LD      D, 4Fh                  ; Puerto 2: b6=1, pin8=0, pins6/7=1
                LD      E, 20h                  ; Mascara Pin 8 P2
MR_GO:
                LD      A, I
                PUSH    AF                      ; Guardar IFF2
                DI

                LD      A, 7
                OUT     (AY_REG_PORT), A
                IN      A, (AY_READ_PORT)
                AND     0BFh
                OR      80h
                OUT     (AY_WRITE_PORT), A

                LD      A, 15
                OUT     (AY_REG_PORT), A
                IN      A, (AY_READ_PORT)
                PUSH    AF                      ; Guardar R#15 original
                AND     80h
                OR      D
                LD      D, A

                ; Fase 1: Pin 8 = 1 (~35 us) -> dX alto
                OR      E
                LD      B, 10
                CALL    MS_STROBE_READ
                RLCA
                RLCA
                RLCA
                RLCA
                AND     0F0h
                LD      C, A

                ; Fase 2: Pin 8 = 0 (~15 us) -> dX bajo
                LD      A, D
                LD      B, 5
                CALL    MS_STROBE_READ
                AND     0Fh
                OR      C
                LD      (MOUSE_DX), A

                ; Fase 3: Pin 8 = 1 (~15 us) -> dY alto
                LD      A, D
                OR      E
                LD      B, 5
                CALL    MS_STROBE_READ
                RLCA
                RLCA
                RLCA
                RLCA
                AND     0F0h
                LD      C, A

                ; Fase 4: Pin 8 = 0 (~15 us) -> dY bajo + botones (b4=Izq, b5=Der)
                LD      A, D
                LD      B, 5
                CALL    MS_STROBE_READ
                LD      E, A

                ; Restaurar R#15 original e interrupciones
                LD      A, 15
                OUT     (AY_REG_PORT), A
                POP     AF
                OUT     (AY_WRITE_PORT), A
                POP     AF
                JP      PO, MR_NO_EI
                EI
MR_NO_EI:
                ; Botones en formato BBC BASIC: Izq = 4, Der = 1
                LD      B, 0
                BIT     4, E
                JR      NZ, MR_B2
                SET     2, B
MR_B2:
                BIT     5, E
                JR      NZ, MR_BOK
                SET     0, B
MR_BOK:
                LD      A, B
                LD      (MOUSE_BTN), A

                LD      A, E
                AND     0Fh
                OR      C
                LD      (MOUSE_DY), A

                ; Proteccion sin raton conectado (pull-up constante -> dX=FFh, dY=FFh)
                LD      B, A
                LD      A, (MOUSE_DX)
                CP      0FFh
                JR      NZ, MR_ACCUM
                LD      A, B
                CP      0FFh
                RET     Z

MR_ACCUM:
                ; X = clamp(X - dX * 4, 0, 1279)  (escala 256 px MSX -> 1280 BBC)
                LD      A, (MOUSE_DX)
                NEG
                LD      L, A
                RLCA
                SBC     A, A
                LD      H, A
                ADD     HL, HL                  ; * 2
                ADD     HL, HL                  ; * 4
                LD      DE, (MOUSE_X)
                ADD     HL, DE
                BIT     7, H
                JR      Z, MR_X_HI
                LD      HL, 0
                JR      MR_X_SV
MR_X_HI:
                LD      DE, MOUSE_MAX_X + 1
                OR      A
                SBC     HL, DE
                JR      C, MR_X_OK
                LD      HL, MOUSE_MAX_X
                JR      MR_X_SV
MR_X_OK:
                ADD     HL, DE
MR_X_SV:
                LD      (MOUSE_X), HL

                ; Y = clamp(Y + dY * 4, 0, 1023)  (escala 212 px MSX -> 1024 BBC)
                LD      A, (MOUSE_DY)
                LD      L, A
                RLCA
                SBC     A, A
                LD      H, A
                ADD     HL, HL                  ; * 2
                ADD     HL, HL                  ; * 4
                LD      DE, (MOUSE_Y)
                ADD     HL, DE
                BIT     7, H
                JR      Z, MR_Y_HI
                LD      HL, 0
                JR      MR_Y_SV
MR_Y_HI:
                LD      DE, MOUSE_MAX_Y + 1
                OR      A
                SBC     HL, DE
                JR      C, MR_Y_OK
                LD      HL, MOUSE_MAX_Y
                JR      MR_Y_SV
MR_Y_OK:
                ADD     HL, DE
MR_Y_SV:
                LD      (MOUSE_Y), HL
                RET

MS_STROBE_READ:
                PUSH    AF
                LD      A, 15
                OUT     (AY_REG_PORT), A
                POP     AF
                OUT     (AY_WRITE_PORT), A
MSR_DLY:
                DJNZ    MSR_DLY
                LD      A, 14
                OUT     (AY_REG_PORT), A
                IN      A, (AY_READ_PORT)
                RET

; ------------------------------------------------------------------------------
; Tablas y variables internas del driver (Pagina 1)
; ------------------------------------------------------------------------------
BIT_MASK_TBL:   DEFB    01h, 02h, 04h, 08h, 10h, 20h, 40h, 80h

VAUS_BTN1:      DEFB    0
VAUS_BTN2:      DEFB    0
MOUSE_PORT:     DEFB    0       ; 0 = Puerto 1, 1 = Puerto 2
MOUSE_DX:       DEFB    0
MOUSE_DY:       DEFB    0
MOUSE_BTN:      DEFB    0
MOUSE_X:        DEFW    640
MOUSE_Y:        DEFW    512

END_OF_DEVICE_HANDLER:
