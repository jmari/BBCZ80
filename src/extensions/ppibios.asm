; ==============================================================================
; ppibios.asm (PPI.LIB) v1.3.8 - Driver de Perifericos MSX y MSX-USB (UNAPI)
;   Soporta: Joystick, Arkanoid Vaus, Teclado NEWKEY, Raton MSX,
;            Raton USB, Gamepad USB, Teclado USB, HID Custom y USB-Serie
;   Cambios v1.3.8:
;     - Soporte directo para gamepads/receptores XInput (045e:028e): lectura
;       de 20 bytes en EP 1 IN (11h, MaxPacketSize=32) e inicializacion LED
;       Jugador 1 (01h, 03h, 02h) en EP 2 OUT (12h).
;     - Ampliado USB_RX_BUF a 20 bytes para capturar ejes y botones XInput.
;     - Mapeo automatico: si llega cabecera 00h 14h decodifica XInput
;       (cruceta + stick izq + A/B); si no, decodifica HID generico.
; Ensamblado objetivo: z88dk-z80asm (ORG 4000h, Pagina 1) cargado con ld.com
; ==============================================================================

KFUNC           EQU 0F8AFh      ; Area de trabajo en Pagina 3 para nombre opcional
ARG             EQU 0F847h      ; Buffer de argumentos BIOS (Pagina 3) para UNAPI
CALSLT          EQU 001Ch       ; Llamada inter-slot BIOS (IYh=slot, IX=dir)
EXTBIO          EQU 0FFCAh      ; Hook EXTBIO (descubrimiento UNAPI DE=2222h)

; Puertos del PSG (AY-3-8910 / YM2149) en MSX
AY_REG_PORT     EQU 0A0h        ; Seleccion de registro (0..15)
AY_WRITE_PORT   EQU 0A1h        ; Escritura en registro seleccionado
AY_READ_PORT    EQU 0A2h        ; Lectura de registro seleccionado
; Variables BIOS MSX en Pagina 3
NEWKEY          EQU 0FBE5h      ; Matriz de teclado MSX (11 filas, logica negativa)

; Limites de coordenadas BBC BASIC para MOUSE
MOUSE_MAX_X     EQU 1279
MOUSE_MAX_Y     EQU 1023

; Funciones UNAPI MSXUSB (segun msxusbunapi.asm)
UNAPI_FN_INFO    EQU 0          ; USB_INFO
UNAPI_FN_CHECK   EQU 1          ; USB_CHECK
UNAPI_FN_CONNECT EQU 2          ; USB_CONNECT
UNAPI_FN_CTRL    EQU 4          ; USB_CONTROL_TRANSFER
UNAPI_FN_DATAIN  EQU 5          ; USB_DATA_IN_TRANSFER
UNAPI_FN_DATAOUT EQU 6          ; USB_DATA_OUT_TRANSFER
UNAPI_FN_SYNC    EQU 7          ; USB_SYNC_MODE
UNAPI_FN_CTRLPKT EQU 8          ; USB_CONTROL_PACKET
UNAPI_FN_JUMPTBL EQU 9          ; USB_JUMPTABLE (8 entradas x 8 bytes)

CH_USB_INT_SUCCESS EQU 14h      ; Codigo de exito CH376s

; Empaquetado E = DDDDEEEE (nibble alto = Dev 1, nibble bajo = Endpoint)
USB_EP_MOUSE     EQU 11h        ; Dev 1, EP 1 IN
USB_EP_PAD       EQU 11h        ; Dev 1, EP 1 IN
USB_EP_KBD       EQU 11h        ; Dev 1, EP 1 IN
USB_EP_CUSTOM    EQU 11h        ; Dev 1, EP 1 IN
USB_EP_SER_IN    EQU 11h        ; Dev 1, EP 1 IN
USB_EP_SER_OUT   EQU 12h        ; Dev 1, EP 2 OUT

    ORG 4000h

START_OF_DEVICE_HANDLER:
                JR      EXEC_PPI_FUNCTION_ABS   ; +0 (4000h..4001h)
DEVICE_ID:      DEFB    152                     ; +2 (4002h) VDU=150, AUDIO=151
DEVICE_NAME:    DEFM    "BBC PPI Driver", 0     ; +3..+11h (15 bytes, < 16)
DEVICE_VERSION: DEFW    0018h                   ; +12h..+13h (Version 1.3.8)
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
                OR      A
                RET

; ------------------------------------------------------------------------------
; E = 1 : FUNC_BBC_ADVAL
; ------------------------------------------------------------------------------
FUNC_BBC_ADVAL:
                POP     AF
                PUSH    HL
                LD      E, (HL)
                INC     HL
                LD      D, (HL)
                EX      DE, HL
                CALL    PPI_ADVAL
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

; ------------------------------------------------------------------------------
; E = 2 : FUNC_BBC_MOUSE
; ------------------------------------------------------------------------------
FUNC_BBC_MOUSE:
                POP     AF
                PUSH    HL
                CALL    PPI_READ_MOUSE
                POP     HL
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
                POP     HL
                XOR     A
                RET

; ------------------------------------------------------------------------------
; E = 3 : FUNC_MOUSE_CFG (+0: 0=P1, 1=P2, 2=Centrar, 3=USB)
; ------------------------------------------------------------------------------
FUNC_MOUSE_CFG:
                POP     AF
                LD      A, (HL)
                CALL    PPI_MOUSE_CFG_A
                XOR     A
                RET

; ------------------------------------------------------------------------------
; E = 4 : FUNC_READ_JOY
; ------------------------------------------------------------------------------
FUNC_READ_JOY:
                POP     AF
                CALL    PSG_READ_JOY
                LD      A, L
                OR      A
                RET

; ------------------------------------------------------------------------------
; E = 5 : FUNC_READ_VAUS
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
; PPI_ADVAL: Despachador de canales ADVAL(n)
; ==============================================================================
PPI_ADVAL:
                BIT     7, H
                JP      NZ, PA_NEG
                LD      A, H
                OR      A
                JP      NZ, PA_HIGH_CH          ; Canales >= 256 (1000..1255 USB TX)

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
                JP      Z, PA_RAW1              ; 10: Alias Joy 1
                CP      11
                JP      Z, PA_RAW2              ; 11: Alias Joy 2
                CP      12
                JP      Z, PA_VBTNS             ; 12: Botones Vaus
                CP      15
                JP      Z, PA_VRAW1             ; 15: Vaus P1 crudo
                CP      16
                JP      Z, PA_VRAW2             ; 16: Vaus P2 crudo
                CP      20
                JP      Z, PA_TRG0              ; 20..24: FNtrig(0..4)
                CP      21
                JP      Z, PA_TRG1
                CP      22
                JP      Z, PA_TRG2
                CP      23
                JP      Z, PA_TRG3
                CP      24
                JP      Z, PA_TRG4
                CP      30
                JP      Z, PA_MCFG0             ; 30: Raton Puerto 1
                CP      31
                JP      Z, PA_MCFG1             ; 31: Raton Puerto 2
                CP      32
                JP      Z, PA_MCFG2             ; 32: Centrar raton
                CP      33
                JP      Z, PA_MCFG3             ; 33: Raton USB (HID)
                CP      34
                JP      Z, PA_MWHEEL            ; 34: Rueda raton USB
                CP      40
                JP      Z, PA_USB_STAT          ; 40: Estado UNAPI USB (-1/0)
                CP      41
                JP      Z, PA_UPAD_DIR          ; 41: Gamepad USB 6 bits
                CP      42
                JP      Z, PA_UPAD_X            ; 42: Gamepad USB Eje X
                CP      43
                JP      Z, PA_UPAD_Y            ; 43: Gamepad USB Eje Y
                CP      44
                JP      Z, PA_UPAD_BTN          ; 44: Gamepad USB Botones 16b
                CP      45
                JP      Z, PA_USB_RECONN        ; 45: Reconexion USB en caliente
                CP      50
                JP      Z, PA_UKBD_KEY          ; 50: Teclado USB codigo HID
                CP      51
                JP      Z, PA_UKBD_MOD          ; 51: Teclado USB modificadores
                CP      52
                JP      Z, PA_UHID_CH0          ; 52..55: HID Custom (4x 16b)
                CP      53
                JP      Z, PA_UHID_CH1
                CP      54
                JP      Z, PA_UHID_CH2
                CP      55
                JP      Z, PA_UHID_CH3
                CP      60
                JP      Z, PA_USER_RX           ; 60: USB-Serie RX (0..255 o -1)

PA_ZERO:
                LD      HL, 0
                RET

PA_TRUE:
                LD      HL, 0FFFFh              ; -1 (TRUE en BBC BASIC)
                RET

; --- Canales >= 256: 1000..1255 = USB-Serie TX ---
PA_HIGH_CH:
                LD      DE, 1000
                OR      A
                SBC     HL, DE
                JR      C, PA_ZERO              ; < 1000
                LD      A, H
                OR      A
                JR      NZ, PA_ZERO             ; > 1255
                LD      A, L                    ; Byte a enviar (0..255)
                JP      USB_SER_TX              ; Devuelve HL=0 (OK) o -1 (Err)

; --- Canales negativos: teclado matricial via NEWKEY (0FBE5h) ---
PA_NEG:
                LD      A, H
                INC     A
                JR      NZ, PA_ZERO
                LD      A, L
                OR      A
                JR      Z, PA_ZERO
                NEG
                CP      12
                JR      C, PA_KEYROW
                SUB     100
                JR      C, PA_ZERO
                CP      88
                JR      NC, PA_ZERO

                LD      C, A
                AND     07h
                LD      E, A
                LD      D, 0
                LD      HL, BIT_MASK_TBL
                ADD     HL, DE
                LD      B, (HL)
                LD      A, C
                RRCA
                RRCA
                RRCA
                AND     0Fh
                LD      E, A
                LD      HL, NEWKEY
                ADD     HL, DE
                LD      A, (HL)
                AND     B
                JR      NZ, PA_ZERO
                JR      PA_TRUE

PA_KEYROW:
                DEC     A
                LD      E, A
                LD      D, 0
                LD      HL, NEWKEY
                ADD     HL, DE
                LD      A, (HL)
                CPL
                LD      L, A
                LD      H, 0
                RET

; --- Canales PSG / Vaus / Triggers ---
PA_TRIGS:
                LD      C, 0
                LD      A, (NEWKEY + 8)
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

PA_RAW1:
                LD      A, 1
                JP      PSG_READ_JOY

PA_RAW2:
                LD      A, 2
                JP      PSG_READ_JOY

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

PA_VRAW1:
                LD      A, 1
                JP      PSG_READ_VAUS

PA_VRAW2:
                LD      A, 2
                JP      PSG_READ_VAUS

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

; --- Configuracion Raton (30..34) ---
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

PA_MCFG3:
                CALL    USB_ENSURE_INIT
                JP      C, PA_ZERO              ; Sin UNAPI USB -> devuelve 0
                XOR     A
                LD      (USB_DEV_READY), A      ; Reconfigura dispositivo USB al leer
                LD      (USB_KBD_BOOT), A
                LD      (MOUSE_BTN), A
                LD      (MOUSE_WHEEL), A
                LD      A, 3
                CALL    PPI_MOUSE_CFG_A
                JP      PA_TRUE                 ; OK -> devuelve -1

PA_MWHEEL:
                LD      A, (MOUSE_WHEEL)
                LD      L, A
                RLCA
                SBC     A, A                    ; Extension de signo 8->16 bits
                LD      H, A
                XOR     A
                LD      (MOUSE_WHEEL), A        ; Reset tras leer
                RET

; --- Canales USB: Estado, Gamepad, Reconexion, Teclado, HID Custom, Serie ---
PA_USB_STAT:
                CALL    USB_ENSURE_INIT
                JP      C, PA_ZERO
                JP      PA_TRUE

PA_USB_RECONN:
                XOR     A
                LD      (USB_DEV_READY), A
                LD      (USB_KBD_BOOT), A
                LD      (USB_DEV_COUNT), A
                LD      (MOUSE_BTN), A
                LD      (MOUSE_WHEEL), A
                LD      (UKBD_MOD), A
                LD      (UKBD_KEY), A
                LD      (UPAD_XINIT), A
                LD      (UPAD_DIR6), A
                CALL    USB_ENSURE_DEV
                JP      C, PA_ZERO              ; Sin dispositivo -> devuelve 0
                LD      A, (USB_DEV_COUNT)      ; Devuelve num. dispositivos (1..)
                LD      L, A
                LD      H, 0
                RET

PA_UPAD_DIR:
                CALL    USB_POLL_GAMEPAD
                LD      A, (UPAD_DIR6)
                LD      L, A
                LD      H, 0
                RET

PA_UPAD_X:
                CALL    USB_POLL_GAMEPAD
                LD      A, (UPAD_X)
                LD      L, A
                LD      H, 0
                RET

PA_UPAD_Y:
                CALL    USB_POLL_GAMEPAD
                LD      A, (UPAD_Y)
                LD      L, A
                LD      H, 0
                RET

PA_UPAD_BTN:
                CALL    USB_POLL_GAMEPAD
                LD      HL, (UPAD_BTN)
                RET

PA_UKBD_KEY:
                CALL    USB_POLL_KBD
                LD      A, (UKBD_KEY)
                LD      L, A
                LD      H, 0
                RET

PA_UKBD_MOD:
                LD      A, (UKBD_MOD)
                LD      L, A
                LD      H, 0
                RET

PA_UHID_CH0:
                CALL    USB_POLL_CUSTOM
                LD      HL, (USB_RX_BUF + 0)
                RET

PA_UHID_CH1:
                LD      HL, (USB_RX_BUF + 2)
                RET

PA_UHID_CH2:
                LD      HL, (USB_RX_BUF + 4)
                RET

PA_UHID_CH3:
                LD      HL, (USB_RX_BUF + 6)
                RET

PA_USER_RX:
                LD      E, USB_EP_SER_IN
                LD      C, 1
                CALL    USB_XFER_IN_P3
                JP      C, PA_TRUE              ; Sin datos -> -1
                LD      A, (USB_RX_BUF)
                LD      L, A
                LD      H, 0
                RET

; ==============================================================================
; TRAMPOLIN EFIMERO EN PILA (Pagina 3) Y CAPA UNAPI MSXUSB
; ==============================================================================

; Invoca CALSLT (001Ch) desde Pagina 3 preservando todos los registros y flags
USB_CALL_CALSLT:
                EX      AF, AF'
                LD      (USB_TMP_HL), HL
                LD      HL, CALSLT
                JR      USB_TRAMP_EXEC

; Invoca EXTBIO (0FFCAh) desde Pagina 3 preservando todos los registros y flags
USB_CALL_EXTBIO:
                EX      AF, AF'
                LD      (USB_TMP_HL), HL
                LD      HL, EXTBIO

USB_TRAMP_EXEC:
                LD      (USB_TMP_DST), HL
                LD      HL, USB_TRAMP_RET
                PUSH    HL                      ; [SP+4..+5] = USB_TRAMP_RET
                LD      A, (USB_TMP_DST + 1)
                LD      L, A
                LD      H, 0C3h                 ; JP
                PUSH    HL                      ; [SP+2..+3] = hi(dst), C3h
                LD      A, (USB_TMP_DST)
                LD      H, A
                LD      L, 0CDh                 ; CALL
                PUSH    HL                      ; [SP+0..+1] = CDh, lo(dst)

                LD      HL, 0
                ADD     HL, SP
                PUSH    HL
                LD      HL, (USB_TMP_HL)
                EX      AF, AF'
                RET                             ; Salta al trampolin en P3

USB_TRAMP_RET:
                INC     SP                      ; Libera 6 bytes sin alterar flags
                INC     SP
                INC     SP
                INC     SP
                INC     SP
                INC     SP
                RET

; Ejecuta el stub de 8 bytes de USB_JUMPTABLE (DATA_IN) desde la pila (P3)
; Preserva BC, DE, HL y AF (incluido Carry = data toggle) en entrada y salida
USB_CALL_JT_IN:
                EX      AF, AF'
                LD      (USB_TMP_HL), HL
                LD      HL, (USB_JT_DATAIN + 6)
                PUSH    HL
                LD      HL, (USB_JT_DATAIN + 4)
                PUSH    HL
                LD      HL, (USB_JT_DATAIN + 2)
                PUSH    HL
                LD      HL, (USB_JT_DATAIN + 0)
                PUSH    HL
                JR      USB_CALL_JT_GO

; Ejecuta el stub de 8 bytes de USB_JUMPTABLE (DATA_OUT) desde la pila (P3)
USB_CALL_JT_OUT:
                EX      AF, AF'
                LD      (USB_TMP_HL), HL
                LD      HL, (USB_JT_DATAOUT + 6)
                PUSH    HL
                LD      HL, (USB_JT_DATAOUT + 4)
                PUSH    HL
                LD      HL, (USB_JT_DATAOUT + 2)
                PUSH    HL
                LD      HL, (USB_JT_DATAOUT + 0)
                PUSH    HL

USB_CALL_JT_GO:
                LD      HL, 0
                ADD     HL, SP                  ; HL = direccion del stub en P3
                CALL    USB_TRAMP_EXEC          ; Invoca stub preservando Carry/regs
                INC     SP                      ; Libera los 8 bytes del stub
                INC     SP
                INC     SP
                INC     SP
                INC     SP
                INC     SP
                INC     SP
                INC     SP
                RET

; ------------------------------------------------------------------------------
; USB_ENSURE_INIT: Descubre la ROM MSXUSB UNAPI (una sola vez)
;   Salida: Carry = 0 si lista, Carry = 1 si no encontrada
; ------------------------------------------------------------------------------
USB_ENSURE_INIT:
                LD      A, (USB_READY)
                OR      A
                RET     NZ                      ; Ya descubierta (Carry = 0)

                LD      HL, USB_UNAPI_ID
                LD      DE, ARG
                CALL    COPY_STR

                LD      DE, 2222h
                LD      HL, 0
                XOR     A
                LD      B, A
                CALL    USB_CALL_EXTBIO
                LD      A, B
                OR      A
                SCF
                RET     Z                       ; 0 implementaciones -> Carry = 1

                LD      DE, 2222h
                LD      HL, 0
                LD      A, B                    ; Usar ultima implementacion
                CALL    USB_CALL_EXTBIO         ; Salida: A=slot, B=seg, HL=entry
                LD      (USB_SLOT), A
                LD      (USB_ENTRY), HL

                ; Obtener tabla de saltos (64 bytes en pila P3) para extraer
                ; direcciones directas de DATA_IN (+37..+38) y DATA_OUT (+45..+46)
                ; y llamar sin pasar por el despachador UNAPI (que borra Carry)
                LD      HL, -64
                ADD     HL, SP
                LD      SP, HL                  ; HL = buffer 64 bytes en P3
                LD      A, (USB_SLOT)
                LD      IYH, A
                LD      IX, (USB_ENTRY)
                LD      A, UNAPI_FN_JUMPTBL
                CALL    USB_CALL_CALSLT

                LD      HL, 32                  ; Entrada 4 (FN_DATA_IN, 8 bytes)
                ADD     HL, SP
                LD      DE, USB_JT_DATAIN
                LD      BC, 8
                LDIR

                LD      HL, 40                  ; Entrada 5 (FN_DATA_OUT, 8 bytes)
                ADD     HL, SP
                LD      DE, USB_JT_DATAOUT
                LD      BC, 8
                LDIR

                LD      HL, 64
                ADD     HL, SP
                LD      SP, HL

                LD      A, 1
                LD      (USB_READY), A
                OR      A                       ; Carry = 0
                RET

; ------------------------------------------------------------------------------
; USB_SEND_SET_IDLE: Envia CMD_SET_IDLE (duration=08h ~32ms, report=0, iface=0)
; ------------------------------------------------------------------------------
USB_SEND_SET_IDLE:
                LD      A, (USB_SLOT)
                LD      IYH, A
                LD      IX, (USB_ENTRY)
                LD      BC, 56                  ; 7*8 = CMD_SET_IDLE
                LD      A, UNAPI_FN_CTRLPKT
                CALL    USB_CALL_CALSLT
                PUSH    HL
                INC     HL
                INC     HL
                LD      (HL), 0                 ; +2: report_id = 0
                INC     HL
                LD      (HL), 08h               ; +3: duration = 08h (~32 ms)
                INC     HL
                LD      (HL), 0                 ; +4: interface_id = 0
                POP     HL
                LD      A, (USB_SLOT)
                LD      IYH, A
                LD      IX, (USB_ENTRY)
                LD      B, 8
                LD      C, 1
                LD      A, UNAPI_FN_CTRL
                JP      USB_CALL_CALSLT

; ------------------------------------------------------------------------------
; USB_ENSURE_DEV: Conecta dispositivo, fija modo no bloqueante, config 1 e idle
;   Salida: Carry = 0 si dispositivo listo, Carry = 1 si no hay dispositivo
; ------------------------------------------------------------------------------
USB_ENSURE_DEV:
                CALL    USB_ENSURE_INIT
                RET     C
                LD      A, (USB_DEV_READY)
                OR      A
                RET     NZ                      ; Ya configurado (Carry = 0)

                ; 1. USB_CONNECT (fn 2) -> A = numero de dispositivos conectados
                LD      A, (USB_SLOT)
                LD      IYH, A
                LD      IX, (USB_ENTRY)
                LD      A, UNAPI_FN_CONNECT
                CALL    USB_CALL_CALSLT
                LD      (USB_DEV_COUNT), A
                OR      A
                SCF
                RET     Z                       ; Sin dispositivo conectado

                ; 2. USB_SYNC_MODE (fn 7): B = 01h -> no reintentar NAKs
                LD      A, (USB_SLOT)
                LD      IYH, A
                LD      IX, (USB_ENTRY)
                LD      B, 01h
                LD      A, UNAPI_FN_SYNC
                CALL    USB_CALL_CALSLT

                ; 3. SET_CONFIGURATION = 1 (dev 1, maxpkt 8)
                ;    No se fuerza SET_PROTOCOL=0 aqui para mantener Report Protocol
                ;    en el raton (rueda 4 bytes). Teclado envia SET_PROTOCOL=0 + SET_IDLE.
                LD      A, (USB_SLOT)
                LD      IYH, A
                LD      IX, (USB_ENTRY)
                LD      BC, 16                  ; 2*8 = CMD_SET_CONFIGURATION
                LD      A, UNAPI_FN_CTRLPKT
                CALL    USB_CALL_CALSLT         ; HL = puntero comando en P3
                PUSH    HL
                INC     HL
                INC     HL
                LD      (HL), 1                 ; configuration_id = 1
                POP     HL
                LD      A, (USB_SLOT)
                LD      IYH, A
                LD      IX, (USB_ENTRY)
                LD      B, 8                    ; MaxPacketSize0 = 8
                LD      C, 1                    ; Device address = 1
                LD      A, UNAPI_FN_CTRL
                CALL    USB_CALL_CALSLT

                ; 4. SET_IDLE (duration=08h ~32ms) para refresco de botones en raton
                CALL    USB_SEND_SET_IDLE

                XOR     A
                LD      (USB_IN_TOGGLE), A
                LD      (USB_OUT_TOGGLE), A
                LD      (USB_KBD_BOOT), A
                LD      (UPAD_XINIT), A
                LD      A, 1
                LD      (USB_DEV_READY), A
                OR      A                       ; Carry = 0
                RET

; ------------------------------------------------------------------------------
; USB_SET_BOOT_PROTO: Envia SET_PROTOCOL = 0 seguido de SET_IDLE (teclado HID)
; ------------------------------------------------------------------------------
USB_SET_BOOT_PROTO:
                LD      A, (USB_SLOT)
                LD      IYH, A
                LD      IX, (USB_ENTRY)
                LD      BC, 64                  ; 8*8 = CMD_SET_PROTOCOL
                LD      A, UNAPI_FN_CTRLPKT
                CALL    USB_CALL_CALSLT         ; HL = puntero comando en P3
                PUSH    HL
                INC     HL
                INC     HL
                LD      (HL), 0                 ; +2: protocol_id = 0 (BOOT)
                INC     HL
                INC     HL
                LD      (HL), 0                 ; +4: interface_id = 0
                POP     HL
                LD      A, (USB_SLOT)
                LD      IYH, A
                LD      IX, (USB_ENTRY)
                LD      B, 8                    ; MaxPacketSize0 = 8
                LD      C, 1                    ; Device address = 1
                LD      A, UNAPI_FN_CTRL
                CALL    USB_CALL_CALSLT

                ; Reaplicar SET_IDLE tras cambiar a Boot Protocol (orden estandar HID)
                CALL    USB_SEND_SET_IDLE

                XOR     A
                LD      (USB_IN_TOGGLE), A
                LD      A, 1
                LD      (USB_KBD_BOOT), A
                RET

; ------------------------------------------------------------------------------
; USB_XFER_IN_P3: Lee C bytes (max 8) desde E = DDDDEEEE
;   Usa buffer temporal de 8 bytes puesto a 0 en Pila (Pagina 3)
;   Salida: Carry = 0 si paquete valido (14h, BC>0) en USB_RX_BUF; Carry = 1 si no
; ------------------------------------------------------------------------------
USB_XFER_IN_P3:
                LD      D, 8                    ; MaxPacketSize por defecto = 8
USB_XFER_IN_P3_D:
                PUSH    BC
                PUSH    DE
                CALL    USB_ENSURE_DEV
                POP     DE
                POP     BC
                RET     C

                ; Reservar 64 bytes en pila (max FIFO CH376s) y poner primeros 8 a 0
                ; Evita desbordamiento de pila con gamepads de reportes > 8 bytes
                LD      HL, -56
                ADD     HL, SP
                LD      SP, HL                  ; [SP+8..+63] = margen seguro 56 bytes
                LD      HL, 0
                PUSH    HL                      ; [SP+6..+7] = 0
                PUSH    HL                      ; [SP+4..+5] = 0
                PUSH    HL                      ; [SP+2..+3] = 0
                PUSH    HL                      ; [SP+0..+1] = 0
                ADD     HL, SP                  ; HL = buffer 64 bytes en P3

                LD      B, 0                    ; BC = longitud solicitada (C)
                LD      A, (USB_IN_TOGGLE)
                RLA                             ; Bit 7 -> Carry (data toggle)
                CALL    USB_CALL_JT_IN          ; Ejecuta stub P3 (slot+seg+Carry)

                ; Guardar nuevo toggle (Carry) sin destruir A ni BC
                PUSH    AF
                LD      A, 0
                RRA
                LD      (USB_IN_TOGGLE), A
                POP     AF

                CP      CH_USB_INT_SUCCESS      ; 14h = exito
                JR      NZ, UXIN_ERR
                LD      A, B
                OR      C
                JR      Z, UXIN_ERR             ; 0 bytes recibidos -> ignorar

                LD      HL, 0
                ADD     HL, SP
                LD      DE, USB_RX_BUF
                LD      BC, 20
                LDIR

                LD      HL, 64
                ADD     HL, SP
                LD      SP, HL
                OR      A                       ; Carry = 0
                RET

UXIN_ERR:
                LD      HL, 64
                ADD     HL, SP
                LD      SP, HL
                SCF                             ; Carry = 1
                RET

; ------------------------------------------------------------------------------
; USB_SER_TX: Envia 1 byte (en A) por USB_EP_SER_OUT usando buffer en Pila (P3)
;   Salida: HL = 0 (OK) o HL = 0FFFFh (-1, error)
; ------------------------------------------------------------------------------
USB_SER_TX:
                PUSH    AF
                CALL    USB_ENSURE_DEV
                JR      C, USTX_FAIL_POP
                POP     AF

                PUSH    AF
                LD      HL, 0
                ADD     HL, SP
                LD      (HL), A                 ; [SP] = byte TX en P3

                LD      BC, 1
                LD      D, 8
                LD      E, USB_EP_SER_OUT
                LD      A, (USB_OUT_TOGGLE)
                RLA                             ; Bit 7 -> Carry (data toggle)
                CALL    USB_CALL_JT_OUT         ; Ejecuta stub P3 (slot+seg+Carry)

                PUSH    AF
                LD      A, 0
                RRA
                LD      (USB_OUT_TOGGLE), A
                POP     AF
                POP     DE                      ; Limpiar pila

                OR      A
                JR      Z, USTX_OK
                CP      CH_USB_INT_SUCCESS
                JR      NZ, USTX_FAIL
USTX_OK:
                LD      HL, 0
                RET

USTX_FAIL_POP:
                POP     AF
USTX_FAIL:
                LD      HL, 0FFFFh
                RET

; ------------------------------------------------------------------------------
; Polling de dispositivos HID USB
; ------------------------------------------------------------------------------
USB_XINPUT_INIT:
                ; Envia trama LED Jugador 1 (01h, 03h, 02h) por EP 2 OUT (12h)
                LD      HL, 0002h               ; [SP+2]=02h (LED P1), [SP+3]=00h
                PUSH    HL
                LD      HL, 0301h               ; [SP+0]=01h, [SP+1]=03h
                PUSH    HL
                LD      HL, 0
                ADD     HL, SP                  ; HL = buffer 3 bytes en P3

                LD      BC, 3                   ; 3 bytes
                LD      D, 32                   ; MaxPacketSize = 32
                LD      E, 12h                  ; Dev 1, EP 2 OUT
                LD      A, (USB_OUT_TOGGLE)
                RLA
                CALL    USB_CALL_JT_OUT

                PUSH    AF
                LD      A, 0
                RRA
                LD      (USB_OUT_TOGGLE), A
                POP     AF

                POP     HL                      ; Libera 4 bytes de pila
                POP     HL
                LD      A, 1
                LD      (UPAD_XINIT), A
                RET

USB_POLL_GAMEPAD:
                CALL    USB_ENSURE_DEV
                RET     C
                LD      A, (UPAD_XINIT)
                OR      A
                CALL    Z, USB_XINPUT_INIT      ; Activa LED Jugador 1 (una vez)

                LD      E, USB_EP_PAD           ; Dev 1, EP 1 IN (11h)
                LD      C, 20                   ; Reporte XInput = 20 bytes
                LD      D, 32                   ; MaxPacketSize = 32
                CALL    USB_XFER_IN_P3_D
                RET     C

                ; Detectar cabecera XInput: [0]=00h, [1]=14h (20 bytes)
                LD      A, (USB_RX_BUF + 0)
                OR      A
                JR      NZ, UPG_HID
                LD      A, (USB_RX_BUF + 1)
                CP      14h
                JR      NZ, UPG_HID

                ; --- Decodificacion XInput (045e:028e) ---
                ; [2]=D-Pad/Start/Back, [3]=LB/RB/A/B/X/Y, [7]=LX_hi, [9]=LY_hi
                LD      HL, (USB_RX_BUF + 2)
                LD      (UPAD_BTN), HL

                LD      A, (USB_RX_BUF + 7)     ; Stick Izq X (-128..+127)
                XOR     80h                     ; -> 0..255 (128=centro)
                LD      (UPAD_X), A
                LD      B, A

                LD      A, (USB_RX_BUF + 9)     ; Stick Izq Y (+ arriba en XInput)
                XOR     80h
                CPL                             ; Invertir: <40h Arr, >C0h Aba
                LD      (UPAD_Y), A
                LD      C, A

                ; Mascara 6 bits: bits 0..3 de [2] coinciden con Arr/Aba/Izq/Der
                LD      A, L
                AND     0Fh
                LD      E, A

                ; Combinar tambien Stick Izquierdo en la mascara de direccion
                LD      A, C                    ; Eje Y
                CP      40h
                JR      NC, UPX_YDN
                SET     0, E
                JR      UPX_X
UPX_YDN:
                CP      0C0h
                JR      C, UPX_X
                SET     1, E
UPX_X:
                LD      A, B                    ; Eje X
                CP      40h
                JR      NC, UPX_XRT
                SET     2, E
                JR      UPX_B
UPX_XRT:
                CP      0C0h
                JR      C, UPX_B
                SET     3, E
UPX_B:
                ; Boton A = bit 4 de [3] (H), Boton B = bit 5 de [3] (H)
                BIT     4, H
                JR      Z, UPX_B2
                SET     4, E
UPX_B2:
                BIT     5, H
                JR      Z, UPG_SV
                SET     5, E
                JR      UPG_SV

UPG_HID:
                ; --- Decodificacion HID generico: [0]=X, [1]=Y, [2..3]=Botones ---
                LD      A, (USB_RX_BUF + 0)
                LD      (UPAD_X), A
                LD      B, A
                LD      A, (USB_RX_BUF + 1)
                LD      (UPAD_Y), A
                LD      C, A
                LD      HL, (USB_RX_BUF + 2)
                LD      (UPAD_BTN), HL

                ; Convertir a mascara 6 bits (1=Arr,2=Aba,4=Izq,8=Der,16=A,32=B)
                LD      E, 0
                LD      A, C                    ; Eje Y (< 40h Arr, > C0h Aba)
                CP      40h
                JR      NC, UPG_YDN
                SET     0, E
                JR      UPG_X
UPG_YDN:
                CP      0C0h
                JR      C, UPG_X
                SET     1, E
UPG_X:
                LD      A, B                    ; Eje X (< 40h Izq, > C0h Der)
                CP      40h
                JR      NC, UPG_XRT
                SET     2, E
                JR      UPG_B
UPG_XRT:
                CP      0C0h
                JR      C, UPG_B
                SET     3, E
UPG_B:
                BIT     0, L
                JR      Z, UPG_B2
                SET     4, E
UPG_B2:
                BIT     1, L
                JR      Z, UPG_SV
                SET     5, E
UPG_SV:
                LD      A, E
                LD      (UPAD_DIR6), A
                RET

USB_POLL_KBD:
                CALL    USB_ENSURE_DEV
                RET     C
                LD      A, (USB_KBD_BOOT)
                OR      A
                CALL    Z, USB_SET_BOOT_PROTO   ; SET_PROTOCOL=0 + SET_IDLE
                LD      E, USB_EP_KBD
                LD      C, 8
                CALL    USB_XFER_IN_P3
                RET     C
                ; Reporte HID Boot Keyboard: [0]=modificadores, [2]=tecla 1
                LD      A, (USB_RX_BUF + 0)
                LD      (UKBD_MOD), A
                LD      A, (USB_RX_BUF + 2)
                LD      (UKBD_KEY), A
                RET

USB_POLL_CUSTOM:
                LD      E, USB_EP_CUSTOM
                LD      C, 8
                JP      USB_XFER_IN_P3

; ==============================================================================
; PSG_READ_JOY / PSG_READ_VAUS (sin cambios respecto a v1.2)
; ==============================================================================
PSG_READ_JOY:
                PUSH    BC
                LD      B, A
                LD      A, I
                PUSH    AF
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
                PUSH    AF
                AND     80h
                OR      0Fh
                LD      C, A
                LD      A, B
                CP      2
                JR      Z, PRJ_P2
                LD      A, C
                JR      PRJ_RD
PRJ_P2:
                LD      A, C
                OR      40h
PRJ_RD:
                OUT     (AY_WRITE_PORT), A
                LD      A, 14
                OUT     (AY_REG_PORT), A
                IN      A, (AY_READ_PORT)
                CPL
                AND     3Fh
                LD      L, A
                LD      H, 0
                LD      A, 15
                OUT     (AY_REG_PORT), A
                POP     AF
                OUT     (AY_WRITE_PORT), A
                POP     AF
                JP      PO, PRJ_NO_EI
                EI
PRJ_NO_EI:
                POP     BC
                RET

PSG_READ_VAUS:
                LD      B, A
                LD      A, I
                PUSH    AF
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
                PUSH    AF
                AND     80h
                LD      C, A
                LD      A, B
                CP      2
                JR      Z, VAUS_P2
                LD      D, 10h
                LD      E, 01h
                JR      VAUS_GO
VAUS_P2:
                SET     6, C
                LD      D, 20h
                LD      E, 04h
VAUS_GO:
                LD      A, C
                OR      D
                OUT     (AY_WRITE_PORT), A
                LD      B, 12
VAUS_DLY:
                DJNZ    VAUS_DLY
                LD      A, C
                OUT     (AY_WRITE_PORT), A
                LD      HL, 0
                LD      B, 9
VAUS_LP:
                LD      A, 14
                OUT     (AY_REG_PORT), A
                IN      A, (AY_READ_PORT)
                RRA
                ADC     HL, HL
                LD      A, 15
                OUT     (AY_REG_PORT), A
                LD      A, C
                OR      E
                OUT     (AY_WRITE_PORT), A
                LD      A, C
                OUT     (AY_WRITE_PORT), A
                DJNZ    VAUS_LP
                LD      A, 14
                OUT     (AY_REG_PORT), A
                IN      A, (AY_READ_PORT)
                AND     02h
                JR      NZ, VAUS_NOBTN
                SET     7, H
VAUS_NOBTN:
                LD      A, 15
                OUT     (AY_REG_PORT), A
                POP     AF
                OUT     (AY_WRITE_PORT), A
                POP     AF
                JP      PO, VAUS_NO_EI
                EI
VAUS_NO_EI:
                RET

; ==============================================================================
; PPI_MOUSE_CFG_A / PPI_READ_MOUSE: Raton MSX (P1/P2) y Raton USB (HID)
; ==============================================================================
PPI_MOUSE_CFG_A:
                CP      2
                JR      Z, PMC_CENTER
                CP      3
                JR      Z, PMC_USB
                AND     01h
                LD      (MOUSE_PORT), A
                RET
PMC_USB:
                LD      A, 2                    ; 2 = Raton USB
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
                CP      2
                JP      Z, MR_USB_READ          ; Fuente = Raton USB
                OR      A
                JR      NZ, MR_P2
                LD      D, 0Fh
                LD      E, 10h
                JR      MR_GO
MR_P2:
                LD      D, 4Fh
                LD      E, 20h
MR_GO:
                LD      A, I
                PUSH    AF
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
                PUSH    AF
                AND     80h
                OR      D
                LD      D, A

                OR      E
                LD      B, 10
                CALL    MS_STROBE_READ
                RLCA
                RLCA
                RLCA
                RLCA
                AND     0F0h
                LD      C, A

                LD      A, D
                LD      B, 5
                CALL    MS_STROBE_READ
                AND     0Fh
                OR      C
                LD      (MOUSE_DX), A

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

                LD      A, D
                LD      B, 5
                CALL    MS_STROBE_READ
                LD      E, A

                LD      A, 15
                OUT     (AY_REG_PORT), A
                POP     AF
                OUT     (AY_WRITE_PORT), A
                POP     AF
                JP      PO, MR_NO_EI
                EI
MR_NO_EI:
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

                LD      B, A
                LD      A, (MOUSE_DX)
                CP      0FFh
                JR      NZ, MR_ACCUM
                LD      A, B
                CP      0FFh
                RET     Z
                JR      MR_ACCUM

; --- Lectura Raton USB (HID: [0]=btn, [1]=dX, [2]=dY, [3]=wheel) ---
MR_USB_READ:
                LD      E, USB_EP_MOUSE
                LD      C, 4
                CALL    USB_XFER_IN_P3
                RET     C                       ; Sin paquete nuevo

                ; Botones HID: b0=Izq->BBC 4, b1=Der->BBC 1, b2=Med->BBC 2
                LD      A, (USB_RX_BUF + 0)
                LD      B, 0
                BIT     0, A
                JR      Z, MRU_B1
                SET     2, B
MRU_B1:
                BIT     1, A
                JR      Z, MRU_B2
                SET     0, B
MRU_B2:
                BIT     2, A
                JR      Z, MRU_BOK
                SET     1, B
MRU_BOK:
                LD      A, B
                LD      (MOUSE_BTN), A

                ; En HID +dX es derecha (MSX usa -dX), asi que negamos dX
                LD      A, (USB_RX_BUF + 1)
                NEG
                LD      (MOUSE_DX), A
                LD      A, (USB_RX_BUF + 2)
                NEG                             ; En BBC BASIC +Y es arriba
                LD      (MOUSE_DY), A

                ; Acumular delta de rueda hasta que BASIC lea ADVAL(34)
                LD      A, (USB_RX_BUF + 3)
                LD      HL, MOUSE_WHEEL
                ADD     A, (HL)
                LD      (HL), A

MR_ACCUM:
                LD      A, (MOUSE_DX)
                NEG
                LD      L, A
                RLCA
                SBC     A, A
                LD      H, A
                ADD     HL, HL
                ADD     HL, HL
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

                LD      A, (MOUSE_DY)
                LD      L, A
                RLCA
                SBC     A, A
                LD      H, A
                ADD     HL, HL
                ADD     HL, HL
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
USB_UNAPI_ID:   DEFM    "MSXUSB", 0

VAUS_BTN1:      DEFB    0
VAUS_BTN2:      DEFB    0
MOUSE_PORT:     DEFB    0       ; 0 = Puerto 1, 1 = Puerto 2, 2 = USB
MOUSE_DX:       DEFB    0
MOUSE_DY:       DEFB    0
MOUSE_BTN:      DEFB    0
MOUSE_WHEEL:    DEFB    0
MOUSE_X:        DEFW    640
MOUSE_Y:        DEFW    512

; Variables de estado USB
USB_READY:      DEFB    0
USB_DEV_READY:  DEFB    0
USB_DEV_COUNT:  DEFB    0
USB_KBD_BOOT:   DEFB    0
USB_SLOT:       DEFB    0
USB_ENTRY:      DEFW    0
USB_JT_DATAIN:    DEFS  8
USB_JT_DATAOUT:   DEFS  8
USB_IN_TOGGLE:  DEFB    0
USB_OUT_TOGGLE: DEFB    0
USB_TMP_HL:     DEFW    0
USB_TMP_DST:    DEFW    0
USB_RX_BUF:     DEFS    20

UPAD_XINIT:     DEFB    0
UPAD_DIR6:      DEFB    0
UPAD_X:         DEFB    0
UPAD_Y:         DEFB    0
UPAD_BTN:       DEFW    0
UKBD_MOD:       DEFB    0
UKBD_KEY:       DEFB    0

END_OF_DEVICE_HANDLER:
