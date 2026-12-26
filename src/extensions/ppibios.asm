; ==============================================================================
; ppibios.asm (PPI.LIB) v1.3 - Driver de Perifericos MSX y MSX-USB (UNAPI)
;   Soporta: Joystick, Arkanoid Vaus, Teclado NEWKEY, Raton MSX,
;            Raton USB, Gamepad USB, Teclado USB, HID Custom y USB-Serie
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

; Configuracion de funciones UNAPI MSX-USB (ajustar segun version de ROM USB)
UNAPI_FN_INFO   EQU 0           ; Obtener info de implementacion UNAPI
UNAPI_FN_DATAIN EQU 3           ; Transferencia Interrupt/Bulk IN  (HL=buf P3, B=len, C=ep, D=dev)
UNAPI_FN_DATAOUT EQU 4          ; Transferencia Interrupt/Bulk OUT (HL=buf P3, B=len, C=ep, D=dev)

; Direcciones/Endpoints por defecto para dispositivos HID / Serie
USB_DEV_MOUSE   EQU 1
USB_EP_MOUSE    EQU 81h         ; Endpoint 1 IN
USB_DEV_PAD     EQU 1
USB_EP_PAD      EQU 81h
USB_DEV_KBD     EQU 1
USB_EP_KBD      EQU 81h
USB_DEV_CUSTOM  EQU 1
USB_EP_CUSTOM   EQU 81h
USB_DEV_SER     EQU 1
USB_EP_SER_IN   EQU 81h
USB_EP_SER_OUT  EQU 02h

    ORG 4000h

START_OF_DEVICE_HANDLER:
                JR      EXEC_PPI_FUNCTION_ABS   ; +0 (4000h..4001h)
DEVICE_ID:      DEFB    152                     ; +2 (4002h) VDU=150, AUDIO=151
DEVICE_NAME:    DEFM    "BBC PPI Driver", 0     ; +3..+11h (15 bytes, < 16)
DEVICE_VERSION: DEFW    0013h                   ; +12h..+13h (Version 1.3)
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
                JP      Z, PA_MCFG3             ; 33: Raton USB (HID Boot)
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

; --- Canales USB: Estado, Gamepad, Teclado, HID Custom, Serie ---
PA_USB_STAT:
                CALL    USB_ENSURE_INIT
                JP      C, PA_ZERO
                JP      PA_TRUE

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
                CALL    USB_ENSURE_INIT
                JP      C, PA_TRUE              ; -1 = sin datos / error
                LD      D, USB_DEV_SER
                LD      C, USB_EP_SER_IN
                LD      B, 1
                CALL    USB_XFER_IN_P3
                JP      C, PA_TRUE              ; Sin datos -> -1
                LD      A, (USB_RX_BUF)
                LD      L, A
                LD      H, 0
                RET

; ==============================================================================
; TRAMPOLIN EFIMERO EN PILA (Pagina 3) Y CAPA UNAPI MSX-USB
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

; ------------------------------------------------------------------------------
; USB_ENSURE_INIT: Descubre la ROM MSX-USB UNAPI (una sola vez)
;   Salida: Carry = 0 si lista, Carry = 1 si no encontrada
; ------------------------------------------------------------------------------
USB_ENSURE_INIT:
                LD      A, (USB_READY)
                OR      A
                RET     NZ                      ; Ya inicializada (Carry = 0)

                ; Copiar identificador UNAPI a ARG (Pagina 3)
                LD      HL, USB_UNAPI_ID
                LD      DE, ARG
                CALL    COPY_STR

                ; Consultar numero de implementaciones (EXTBIO DE=2222h, HL=0, A=0)
                LD      DE, 2222h
                LD      HL, 0
                XOR     A
                LD      B, A
                CALL    USB_CALL_EXTBIO
                LD      A, B
                OR      A
                SCF
                RET     Z                       ; 0 implementaciones -> Carry = 1

                ; Obtener slot y direccion de entrada de la implementacion #1
                LD      DE, 2222h
                LD      HL, 0
                LD      A, 1
                CALL    USB_CALL_EXTBIO         ; Salida: A=slot, B=seg, HL=entry
                LD      (USB_SLOT), A
                LD      (USB_ENTRY), HL
                LD      A, 1
                LD      (USB_READY), A
                OR      A                       ; Carry = 0
                RET

; ------------------------------------------------------------------------------
; USB_XFER_IN_P3: Lee B bytes (max 8) desde endpoint C del dispositivo D
;   Usa buffer temporal en Pila (Pagina 3) y copia resultado a USB_RX_BUF (P1)
;   Salida: Carry = 0 si OK, Carry = 1 si error/sin datos
; ------------------------------------------------------------------------------
USB_XFER_IN_P3:
                CALL    USB_ENSURE_INIT
                RET     C

                ; Reservar 8 bytes en la pila (Pagina 3) para el buffer USB
                LD      HL, -8
                ADD     HL, SP
                LD      SP, HL                  ; HL = puntero buffer en P3

                PUSH    BC                      ; Guardar longitud en B
                LD      A, (USB_SLOT)
                LD      IYH, A
                LD      IX, (USB_ENTRY)
                LD      A, UNAPI_FN_DATAIN
                CALL    USB_CALL_CALSLT
                POP     BC
                ; Asumimos A = 0 o Carry = 0 en exito
                JR      C, UXIN_ERR
                OR      A
                JR      NZ, UXIN_ERR

                ; Copiar 8 bytes desde [SP] (P3) a USB_RX_BUF (P1)
                LD      HL, 0
                ADD     HL, SP
                LD      DE, USB_RX_BUF
                LD      BC, 8
                LDIR

                LD      HL, 8
                ADD     HL, SP
                LD      SP, HL
                OR      A                       ; Carry = 0 (OK)
                RET

UXIN_ERR:
                LD      HL, 8
                ADD     HL, SP
                LD      SP, HL
                SCF                             ; Carry = 1
                RET

; ------------------------------------------------------------------------------
; USB_SER_TX: Envia 1 byte (en A) por USB-Serie OUT usando buffer en Pila (P3)
;   Salida: HL = 0 (OK) o HL = 0FFFFh (-1, error)
; ------------------------------------------------------------------------------
USB_SER_TX:
                PUSH    AF
                CALL    USB_ENSURE_INIT
                JR      C, USTX_FAIL_POP
                POP     AF

                ; Meter el byte en la pila (Pagina 3)
                PUSH    AF                      ; [SP+1] = A (o usar LD (HL), A)
                LD      HL, 0
                ADD     HL, SP
                LD      (HL), A                 ; [SP] = byte a transmitir

                LD      A, (USB_SLOT)
                LD      IYH, A
                LD      IX, (USB_ENTRY)
                LD      D, USB_DEV_SER
                LD      C, USB_EP_SER_OUT
                LD      B, 1
                LD      A, UNAPI_FN_DATAOUT
                CALL    USB_CALL_CALSLT
                POP     DE                      ; Limpiar pila
                JR      C, USTX_FAIL
                OR      A
                JR      NZ, USTX_FAIL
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
USB_POLL_GAMEPAD:
                LD      D, USB_DEV_PAD
                LD      C, USB_EP_PAD
                LD      B, 8
                CALL    USB_XFER_IN_P3
                RET     C
                ; Reporte HID generico: [0]=X, [1]=Y, [2..3]=Botones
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
                LD      D, USB_DEV_KBD
                LD      C, USB_EP_KBD
                LD      B, 8
                CALL    USB_XFER_IN_P3
                RET     C
                ; Reporte HID Boot Keyboard: [0]=modificadores, [2]=tecla 1
                LD      A, (USB_RX_BUF + 0)
                LD      (UKBD_MOD), A
                LD      A, (USB_RX_BUF + 2)
                LD      (UKBD_KEY), A
                RET

USB_POLL_CUSTOM:
                LD      D, USB_DEV_CUSTOM
                LD      C, USB_EP_CUSTOM
                LD      B, 8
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
; PPI_MOUSE_CFG_A / PPI_READ_MOUSE: Raton MSX (P1/P2) y Raton USB (HID Boot)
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

; --- Lectura Raton USB (HID Boot: [0]=btn, [1]=dX, [2]=dY, [3]=wheel) ---
MR_USB_READ:
                LD      D, USB_DEV_MOUSE
                LD      C, USB_EP_MOUSE
                LD      B, 4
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
                LD      A, (USB_RX_BUF + 3)
                LD      (MOUSE_WHEEL), A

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
USB_UNAPI_ID:   DEFM    "USB_HOST", 0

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
USB_SLOT:       DEFB    0
USB_ENTRY:      DEFW    0
USB_TMP_HL:     DEFW    0
USB_TMP_DST:    DEFW    0
USB_RX_BUF:     DEFS    8

UPAD_DIR6:      DEFB    0
UPAD_X:         DEFB    0
UPAD_Y:         DEFB    0
UPAD_BTN:       DEFW    0
UKBD_MOD:       DEFB    0
UKBD_KEY:       DEFB    0

END_OF_DEVICE_HANDLER: