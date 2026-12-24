;	TITLE	COPYRIGHT (C) R.T.RUSSELL 1983-2024
;
;PATCH FOR BBC BASIC TO MSX-DOS
;* ACORN COMPUTERS Z80 TUBE VERSION  *
;(C) COPYRIGHT R.T.RUSSELL, 02-01-1984
;VERSION 5.0, 12-07-2024
;
OSWORD	EQU	0FFF1H
OSBYTE	EQU	0FFF4H
;
CPM	EQU	5
VDU_DEVICE_ID EQU 150

	EXTERN	ITEMI
	EXTERN	EXPRI
	EXTERN	COMMA
	EXTERN	TERMQ
	EXTERN	BRAKET
	EXTERN	EXTERR
	EXTERN	STOREN
	EXTERN	TRAP
	EXTERN	VAR
	EXTERN	NXT
	EXTERN	XEQ
;
	EXTERN	ACCS
	EXTERN	COUNT
	EXTERN	WIDTH
	EXTERN	PAGEMODE
	EXTERN	PAGECNT
	EXTERN	RESTORE_FNKSTR
;
    EXTERN  FPP       ;for Math subrutines operation

; ---------MSX ROM BIOS SUBRUTINES
    EXPTBL      EQU 	0FCC1h      ;ROM BIOS SLOT
    CALSLT      EQU     001Ch       ;Call inter-slot rom subrutine in IX
    GRPPRT      EQU     008Dh       ;Function : Displays a character on the graphic screen
                                    ;Input    : A  - ASCII value of the character to print 
 	POSIT		EQU  	00C6h		;Function: 	Moves the cursor
									;Input: 	H = X-coordinate of the cursor, L for the Y-coordinate
									;Output: 	None
	WRTVDP		EQU		0047h		;Write VDP register (B=data, C=reg)
	WRTVRM		EQU		004Dh		;Write VRAM byte (HL=addr, A=data)
	FILVRM		EQU		0056h		;Fill VRAM (HL=addr, BC=len, A=data)
	LDIRVM		EQU		005Ch		;Copy RAM->VRAM (HL=src, DE=dst, BC=len)
	CHGMOD		EQU		005Fh		;Change screen mode (A=mode)
	RG1SAV		EQU		0F3E0h		;RAM copy of VDP R#1
	RG2SAV		EQU		0F3E1h		;RAM copy of VDP R#2
	RG9SAV		EQU		0FFE8h		;RAM copy of VDP R#9 (bit 3 = IL)
	CGPNT		EQU		0F91Fh		;Slot (1B) + addr (2B) of ROM font
; --- MSX DOS SUBROUTINES
	BDOS_GET_DATE    EQU 2AH 	;get date
	BDOS_SET_DATE    EQU 2BH 	;set date
	BDOS_GET_TIME    EQU 2CH 	;get time
	BDOS_SET_TIME    EQU 2DH 	;set time
; ---------MSX ROM BIOS VARS
	FORCLR 		EQU		0F3E9h 	 	;Foreground color
	BAKCLR 		EQU 	0F3EAh		;backgroud color
	BDRCLR 	 	EQU		0F3EBh 	 	;Border color
	CSRXTP		EQU 	0FCB5h		;X CURSOR position in text mode
	CSRYTP		EQU 	0FCB6h		;Y CURSOR position in text mode
	MAXCOL		EQU		0FCB1h		;MAX columns in text mode
	MAXROW		EQU 	0FCB0h		;MAX rows in text mode
    GXPOSH      EQU     0FCB3h 	 	;2 	X-position of graphic cursor
    GYPOSH		EQU     0FCB5h 	 	;2 	Y-position of graphic cursor
    GRPACX      EQU     0FCB7h 	 	;2 	X Graphics Accumulator
    GRPACY   	EQU     0FCB9h 	 	;2  Y Graphics Accumulator  
    SCRMOD      EQU     0FCAFh      ; Current Screen mode
	LINL40		EQU		0F3AEh
	SLTTBL      EQU     0FCC5h          ; Copia de subslots activos por slot primario
	RAMAD0      EQU     0F341h          ; Slot de RAM de MSX-DOS 2 para Pagina 0
	RAMAD1      EQU     0F342h          ; Slot de RAM de MSX-DOS 2 para Pagina 1
; MSX HOOKS
	EXTBIO           EQU 0FFCAh    ; Vector de salto a la Extended BIOS
; --- Teletext driver (TTX.LIB) ---
	TTX_DEV_ID       EQU 154       ; DEVICE_ID de TTX.LIB
	TTX_MODE_PROG    EQU 87h       ; MODE &87 (128+7 = 135): Teletexto progresivo
	TTX_MODE_IL      EQU 88h       ; MODE &88 (128+8 = 136): Teletexto entrelazado
;***************************************************************************************
	TICK_CHANNELS_P1 EQU 4054H     ; DIRECCION FIJA PORQUE EL DRIVER SE CARGA EN 4000H
	SCROLL_Y_POS: DEFB 00H


;
	;PUBLIC	OSCALL      implemented in cmos.asm
	PUBLIC	CLRSCN      ;implemented in dist.asm
	;PUBLIC	PUTCSR      implemented in dist.asm
	;PUBLIC	GETCSR      implemented in dist.asm
	;PUBLIC	PUTIME      implemented in dist.asm
	EXTERN	GETIME      ;implemented in dist.asm
	;PUBLIC	OSKEY       implemented in cmos.asm
;
	PUBLIC	CLG
	PUBLIC	MOVE
	PUBLIC	DRAW
	PUBLIC	PLOT
	PUBLIC	MODE
	PUBLIC	COLOUR
	PUBLIC	GCOL
	PUBLIC	ADVAL
	PUBLIC	SOUND
	PUBLIC	ENVEL
	PUBLIC	POINT
;
	PUBLIC	CIRCLE
	PUBLIC	ELLIPS
	PUBLIC	FILL
	PUBLIC	MOUSE
	PUBLIC	ORIGIN
	PUBLIC	RECTAN
	PUBLIC	LINE
	PUBLIC	TINT
	PUBLIC	WAIT
	PUBLIC	SYS
	PUBLIC	CSRON
	PUBLIC	CSROFF
;
	PUBLIC	PUTIMS
	PUBLIC	GETIMS
	PUBLIC	TINTFN
	PUBLIC	MODEFN
	PUBLIC	WIDFN
	PUBLIC  BDOS
	PUBLIC  BDOS0
	PUBLIC  WRITE_VDU
	PUBLIC  PCSR
	PUBLIC  INIT_BBC_AUDIO_IRQ
	PUBLIC  RESTORE_BBC_AUDIO_IRQ
;
;-------------USO DEL MAPER EN LA RUTINA ISP 
	EXTERN  MAPPER_JUMP_TABLE
	EXTERN  MAIN_SEGMENT
	EXTERN  INIT_MAPPER_POINTERS
	EXTERN  GET_CURRENT_SEGMENT_P1
	EXTERN  SELECT_SEGMENT_P1


ESC	EQU	1BH
TBY	EQU	0FH
TTO	EQU	0B8H
TFILL	EQU	03H
;
SCRAP:	DEFS	31
	DEFB	0


;------------------------------rutina isp para manejo de envolventes y TTX------------
;------------------------------OBLIGATORIO QUE ESTÉ EN PÁGINA 0-----------------------
HTIMI               EQU 0FD9Fh
AUDIO_DEV_ID        EQU 151             ; DEVICE_ID del driver SCC+AY
AUDIO_FUNC_PRESENCE EQU 0               ; E = 0 -> devuelve A=151, BC=ver, L=seg P1
FUNC_BBC_ENVEL		EQU 4
FUNC_BBC_SOUND		EQU 3

; Variables propias de la ISR en Página 0 (dentro del núcleo de BBC BASIC)
DRV_SEG_P1:         DEFB 0              ; Segmento del driver en P1 (obtenido en L)
AUDIO_DRV_OK:       DEFB 0              ; 1 si SOUND.LIB (ID 151) está activo
OLD_HTIMI:          DEFS 5, 0           ; Copia de los 5 bytes originales de H.TIMI
IRQ_HOOK_ACTIVE:    DEFB 0              ; 1 si se instaló el hook

; Variables de estado Teletexto (6 bytes en Página 0)
TTX_ACTIVE:         DEFB 0              ; 0=off, 87h=MODE &87, 88h=MODE &88
TTX_WAIT_M:         DEFB 0              ; 1=recibido VDU 22, esperando modo
TTX_VDU_SKIP:       DEFB 0              ; Parámetros pendientes de VDU 0..31
TTX_FLASH_EN:       DEFB 0              ; 1=parpadeo hardware R#2 activo (MODE &87)
TTX_FL_CNT:         DEFB 38             ; Ticks restantes fase actual (38 ON / 12 OFF)
TTX_FL_PH:          DEFB 0              ; 0=ON (Pág 0, R#2=1Fh), 1=OFF (Pág 1, R#2=3Fh)

; ------------------------------------------------------------------------------
; INIT_BBC_AUDIO_IRQ (en Página 0 - RAM)
; Instala H.TIMI si está presente SOUND.LIB (151) o TTX.LIB (154).
; ------------------------------------------------------------------------------
INIT_BBC_AUDIO_IRQ:
                PUSH    AF
                PUSH    BC
                PUSH    DE
                PUSH    HL
                XOR     A
                LD      (AUDIO_DRV_OK), A

                LD      D, AUDIO_DEV_ID
                LD      E, AUDIO_FUNC_PRESENCE
                XOR     A
                LD      HL, 0000h
                CALL    EXTBIO
                CP      AUDIO_DEV_ID
                JR      NZ, @INIT_CHK_TTX

                LD      A, L
                LD      (DRV_SEG_P1), A

                CALL    INIT_MAPPER_POINTERS
                JR      C, @INIT_CHK_TTX

                LD      A, 1
                LD      (AUDIO_DRV_OK), A
                JR      @INIT_HOOK_HTIMI

@INIT_CHK_TTX:
                LD      D, TTX_DEV_ID
                LD      E, 0
                XOR     A
                LD      HL, 0000h
                CALL    EXTBIO
                CP      TTX_DEV_ID
                JR      NZ, NO_AUDIO_DRV

@INIT_HOOK_HTIMI:
                DI
                ; 1. Guardar los 5 bytes originales de H.TIMI (#FD9F)
                LD      HL, HTIMI
                LD      DE, OLD_HTIMI
                LD      BC, 5
                LDIR

                ; 2. Escribir llamada inter-slot (5 bytes exactos) en #FD9F:
                ;    +0: F7h (RST 30h / CALLF)
                ;    +1: Slot de RAM en Página 0 (RAMAD0)
                ;    +2..+3: Dirección de AUDIO_ISR_P0
                ;    +4: C9h (RET a la BIOS)
                LD      A, 0F7h                 ; RST 30h
                LD      (HTIMI), A
                LD      A, (RAMAD0)             ; Slot de nuestra RAM en Página 0
                LD      (HTIMI + 1), A
                LD      HL, AUDIO_ISR_P0
                LD      (HTIMI + 2), HL
                LD      A, 0C9h                 ; RET
                LD      (HTIMI + 4), A

                LD      A, 1
                LD      (IRQ_HOOK_ACTIVE), A
                EI

NO_AUDIO_DRV:
                POP     HL
                POP     DE
                POP     BC
                POP     AF
                RET

; ------------------------------------------------------------------------------
; AUDIO_ISR_P0 (en Página 0 - RAM)
; Entramos aquí vía RST 30h: Página 0 YA es nuestra RAM.
; Al hacer RET al final, RST 30h restaura automáticamente la BIOS en Página 0.
; ------------------------------------------------------------------------------
AUDIO_ISR_P0:
                PUSH    AF
                PUSH    BC
                PUSH    DE
                PUSH    HL
                PUSH    IX
                PUSH    IY

                ; --- Parpadeo hardware Teletexto MODE &87 (R#2: 1Fh <-> 3Fh) ---
                LD      A, (TTX_FLASH_EN)
                OR      A
                JR      Z, @TTX_ISR_DONE
                LD      A, (SCRMOD)
                CP      7
                JR      NZ, @TTX_ISR_DONE
                LD      A, (RG9SAV)
                AND     08h                     ; Si IL=1 (MODE &88), no tocar R#2
                JR      NZ, @TTX_ISR_DONE
                LD      A, (TTX_FL_CNT)
                DEC     A
                LD      (TTX_FL_CNT), A
                JR      NZ, @TTX_ISR_DONE
                LD      A, (TTX_FL_PH)
                XOR     01h
                LD      (TTX_FL_PH), A
                LD      A, 38                   ; Fase ON: 38 ticks (~0,76 s)
                LD      B, 1Fh                  ; Página 0
                JR      Z, @TTX_ISR_WR
                LD      A, 12                   ; Fase OFF: 12 ticks (~0,24 s)
                LD      B, 3Fh                  ; Página 1
@TTX_ISR_WR:
                LD      (TTX_FL_CNT), A
                LD      A, B
                LD      (RG2SAV), A
                OUT     (99h), A                ; H.TIMI ejecuta bajo DI; no altera R#15
                LD      A, 82h                  ; VDP R#2
                OUT     (99h), A
@TTX_ISR_DONE:

                ; --- Audio SCC+AY (solo si SOUND.LIB fue detectado) ---
                LD      A, (AUDIO_DRV_OK)
                OR      A
                JR      Z, AUDIO_ISR_SKIP

                ; 0. Comprobar si Pagina 1 tiene mapeada la RAM (RAMAD1)
                IN      A, (0A8h)
                RRCA
                RRCA
                AND     03h                     ; A = slot primario actual en P1
                LD      B, A
                LD      A, (RAMAD1)
                LD      C, A                    ; C = RAMAD1 completo (F000SSPP)
                AND     03h                     ; Slot primario de RAMAD1
                CP      B
                JR      NZ, AUDIO_ISR_SKIP      ; Otro slot en P1 (Disk-ROM) -> saltar

                ; Si RAMAD1 esta en slot expandido, comprobar tambien el subslot en SLTTBL
                BIT     7, C
                JR      Z, AUDIO_ISR_RUN
                LD      E, B
                LD      D, 0
                LD      HL, SLTTBL
                ADD     HL, DE
                LD      A, (HL)                 ; Bits 3..2 = subslot actual en P1
                XOR     C                       ; Comparar bits 3..2 con RAMAD1
                AND     0Ch
                JR      NZ, AUDIO_ISR_SKIP      ; Otro subslot en P1 -> saltar

AUDIO_ISR_RUN:
                ; 1. Guardar segmento actual de Pagina 1 y mapear el driver
                CALL    GET_CURRENT_SEGMENT_P1
                PUSH    AF

                LD      A, (DRV_SEG_P1)
                CALL    SELECT_SEGMENT_P1

                ; 2. Procesar canales y envolventes en Pagina 1
                CALL    TICK_CHANNELS_P1

                ; 3. Restaurar segmento original de Pagina 1
                POP     AF
                CALL    SELECT_SEGMENT_P1

AUDIO_ISR_SKIP:
                ; 4. Dejar todos los registros limpios e intactos
                POP     IY
                POP     IX
                POP     HL
                POP     DE
                POP     BC
                POP     AF

                ; 5. Saltar a los 5 bytes originales (su RET final cerrara nuestro RST 30h)
                JP      OLD_HTIMI               ; Vuelve a RST 30h -> restaura BIOS en P0
; ------------------------------------------------------------------------------
; RESTORE_BBC_AUDIO_IRQ
; Restaura los 5 bytes originales de H.TIMI (#FD9F) desde OLD_HTIMI
; y limpia IRQ_HOOK_ACTIVE. Seguro llamar aunque el hook no esté activo.
; ------------------------------------------------------------------------------
RESTORE_BBC_AUDIO_IRQ:
                PUSH    AF
                PUSH    BC
                PUSH    DE
                PUSH    HL
                CALL    RESTORE_FNKSTR

                LD      A, (TTX_ACTIVE)
                OR      A
                CALL    NZ, TTX_LEAVE_MODE

                LD      A, (IRQ_HOOK_ACTIVE)
                OR      A
                JR      Z, RESTORE_DONE

                DI
                XOR     A
                LD      (IRQ_HOOK_ACTIVE), A

                LD      HL, OLD_HTIMI
                LD      DE, HTIMI               ; 0FD9Fh
                LD      BC, 5
                LDIR
                EI

RESTORE_DONE:
                POP     HL
                POP     DE
                POP     BC
                POP     AF
                RET

;...
BDOS0:	PUSH	BC
	PUSH	DE
	PUSH	HL
	EXX
	PUSH	BC
	PUSH	DE
	PUSH	HL
	EXX
	LD	C,A
	CALL	BDOS
	INC	H
	DEC	H
	EXX
	POP	HL
	POP	DE
	POP	BC
	EXX
	POP	HL
	POP	DE
	POP	BC
	RET

VDU_FUNC_PRESENCE   EQU 0
VDU_DRV_STATE:      DEFB 0FFH       ; FFh = no comprobado, 0 = ausente, 1 = presente

BDOS:	
	PUSH	IX
	PUSH	IY
	LD	A,C         ; Is Write a char to the console (char in E)
	CP	6
	JR	Z, VDU_CMD  ; VDU WRITE OR READ
	CP	2
	JR	Z, VDU_CMD_W ; VDU WRITE
BDOS_CALL:
	CALL	CPM
	POP	IY
	POP	IX
	RET
VDU_CMD:
	LD	A,E
	CP	0FFH        ; if the byte is FF it is requesting for a key input
	JR	Z, BDOS_CALL
VDU_CMD_W:
	; 1. ¿Esperando el byte de modo tras VDU 22?
	LD	A, (TTX_WAIT_M)
	OR	A
	JR	NZ, @TTX_GOT_MODE

	; 2. ¿Consumiendo parámetros de un comando VDU multi-byte (PLOT, VDU 23, TAB)?
	LD	A, (TTX_VDU_SKIP)
	OR	A
	JR	Z, @TTX_CHK_BYTE
	DEC	A
	LD	(TTX_VDU_SKIP), A
	JR	@TTX_DISPATCH

@TTX_CHK_BYTE:
	LD	A, E
	CP	22                  ; ¿VDU 22 (MODE)?
	JR	Z, @TTX_HOLD_22
	CP	32                  ; ¿Otro control VDU 0..31 con parámetros?
	JR	NC, @TTX_DISPATCH
	LD	L, A
	LD	H, 0
	LD	BC, FB_ARGC_TBL     ; Reutiliza tabla de longitudes existente (32 B)
	ADD	HL, BC
	LD	A, (HL)
	LD	(TTX_VDU_SKIP), A

@TTX_DISPATCH:
	LD	A, (TTX_ACTIVE)
	OR	A
	JR	Z, @VDU_CMD_W_NORM  ; Flujo normal (GRX.LIB / fallback)

	; Enviar byte a TTX.LIB (EXTBIO ID 154, E = 18, byte en L)
	LD	D, TTX_DEV_ID
	LD	L, E
	LD	E, 18               ; FUNC_VDU_RAW_L (preserva AF, BC, DE, HL, IX, IY)
	CALL	EXTBIO
	JR	@VDU_CMD_RET

@TTX_HOLD_22:
	LD	A, 1
	LD	(TTX_WAIT_M), A
@VDU_CMD_RET:
	POP	IY
	POP	IX
	RET

; Flujo normal de salida VDU (GRX.LIB o subsistema mínimo FB_VDU_OUT)
@VDU_CMD_W_NORM:
	CALL	@VDU_CMD_W_SUB
	POP	IY
	POP	IX
	RET

@VDU_CMD_W_SUB:
	LD	A, (VDU_DRV_STATE)
	CP	0FFH
	CALL	Z, DETECT_VDU_DRIVER
	OR	A
	JP	Z, FB_VDU_OUT       ; Sin driver grafico -> subsistema minimo texto
	LD	D, VDU_DEVICE_ID
	LD	L, E
	LD	E, 1                ; CMD 1 WRITE TO VDU
	JP	EXTBIO              ; Devuelve A intacto para POINT(x,y)

; Segundo byte recibido tras VDU 22 (E = número de modo)
@TTX_GOT_MODE:
	XOR	A
	LD	(TTX_WAIT_M), A
	LD	A, E
	CP	TTX_MODE_PROG       ; ¿MODE &87 (128+7 = 135)?
	JR	Z, @TTX_ENT_PROG
	CP	TTX_MODE_IL         ; ¿MODE &88 (128+8 = 136)?
	JR	Z, @TTX_ENT_IL

	; Cualquier otro MODE (0..12, incluidos MODE 7 y 8 gráficos): salir de TTX si estaba activo
	LD	A, (TTX_ACTIVE)
	OR	A
	CALL	NZ, TTX_LEAVE_MODE

@TTX_FWD_22:
	PUSH	DE                  ; Guardar E = modo (m)
	LD	E, 22               ; Reenviar el VDU 22 retenido
	CALL	@VDU_CMD_W_SUB
	POP	DE                  ; Recuperar E = modo (m)
	JR	@VDU_CMD_W_NORM     ; Enviar m y salir con POP IY / POP IX / RET

@TTX_ENT_PROG:
	LD	B, 0                ; arg1 = 0 (SCREEN 7 progresivo)
	JR	@TTX_TRY_ENTER
@TTX_ENT_IL:
	LD	B, 1                ; arg1 = 1 (SCREEN 7 entrelazado)

@TTX_TRY_ENTER:
	LD	C, E                ; C = 87h u 88h
	PUSH	BC
	PUSH	DE
	LD	D, TTX_DEV_ID
	LD	E, 0                ; FUNC_PRESENCE
	XOR	A
	CALL	EXTBIO
	POP	DE
	POP	BC
	CP	TTX_DEV_ID
	JR	NZ, @TTX_FWD_22     ; Si TTX.LIB no está cargado, delegar a GRX/fallback

	; Detener parpadeo antes de reconfigurar VDP (seguro al cambiar &87 <-> &88)
	XOR	A
	LD	(TTX_FLASH_EN), A
	LD	HL, SCRAP
	LD	(HL), B             ; arg1 = modo (0=prog, 1=IL)
	INC	HL
	LD	(HL), A
	INC	HL
	LD	(HL), A             ; arg2 = 0 (charset UK)
	INC	HL
	LD	(HL), A

	PUSH	BC
	LD	HL, SCRAP
	LD	D, TTX_DEV_ID
	LD	E, 2                ; FUNC_INIT
	CALL	EXTBIO
	POP	BC

	XOR	A
	LD	(TTX_FL_PH), A
	LD	(TTX_VDU_SKIP), A
	LD	A, 38
	LD	(TTX_FL_CNT), A
	LD	A, C
	LD	(TTX_ACTIVE), A     ; 87h u 88h

	; Habilitar parpadeo hardware R#2 solo en MODE &87 (B == 0)
	LD	A, B
	OR	A
	JR	NZ, @TTX_ENTER_RET
	LD	A, 1
	LD	(TTX_FLASH_EN), A
@TTX_ENTER_RET:
	POP	IY
	POP	IX
	RET

; Salida limpia de Teletexto (restaura R#9, R#2=1Fh, R#15=0)
TTX_LEAVE_MODE:
	PUSH	BC
	PUSH	DE
	PUSH	HL
	PUSH	IX
	PUSH	IY
	XOR	A
	LD	(TTX_FLASH_EN), A
	LD	(TTX_ACTIVE), A
	LD	(TTX_WAIT_M), A
	LD	(TTX_VDU_SKIP), A
	LD	D, TTX_DEV_ID
	LD	E, 3                ; FUNC_EXIT
	LD	HL, SCRAP
	CALL	EXTBIO
	POP	IY
	POP	IX
	POP	HL
	POP	DE
	POP	BC
	RET

; ------------------------------------------------------------------------------
; DETECT_VDU_DRIVER: Comprueba una sola vez via EXTBIO si grx.lib esta cargado
; Salida:   A = 1 si presente, 0 si ausente (preserva BC, DE, HL)
; ------------------------------------------------------------------------------
DETECT_VDU_DRIVER:
	PUSH	BC
	PUSH	DE
	PUSH	HL
	LD	D, VDU_DEVICE_ID
	LD	E, VDU_FUNC_PRESENCE
	XOR	A
	CALL	EXTBIO
	CP	VDU_DEVICE_ID
	LD	A, 0
	JR	NZ, @NO_VDU_DRV
	INC	A
@NO_VDU_DRV:
	LD	(VDU_DRV_STATE), A
	POP	HL
	POP	DE
	POP	BC
	RET

; ------------------------------------------------------------------------------
; Driver de perifericos PPI/PSG (ppi.lib cargado con ld.com, DEVICE_ID = 152)
; ------------------------------------------------------------------------------
PPI_DEV_ID          EQU 152         ; VDU=150, AUDIO=151, PPI=152
PPI_FUNC_PRESENCE   EQU 0           ; E=0 -> A=152, BC=version
PPI_FUNC_ADVAL      EQU 1           ; E=1 -> HL=SCRAP (+0=canal -> +2=valor)
PPI_FUNC_MOUSE      EQU 2           ; E=2 -> HL=SCRAP (+0=X, +2=Y, +4=botones)
PPI_FUNC_MOUSE_CFG  EQU 3           ; E=3 -> HL=SCRAP (+0: 0=P1, 1=P2, 2=centrar)

PPI_DRV_STATE:      DEFB 0FFH       ; FFh = no comprobado, 0 = ausente, 1 = presente

; ------------------------------------------------------------------------------
; DETECT_PPI_DRIVER: Comprueba una sola vez via EXTBIO si ppi.lib esta cargado
; Salida: A = 1 si presente, 0 si ausente (preserva BC, DE, HL)
; ------------------------------------------------------------------------------
DETECT_PPI_DRIVER:
	PUSH	BC
	PUSH	DE
	PUSH	HL
	LD	D, PPI_DEV_ID
	LD	E, PPI_FUNC_PRESENCE
	XOR	A
	CALL	EXTBIO
	CP	PPI_DEV_ID
	LD	A, 0
	JR	NZ, @NO_PPI_DRV
	INC	A
@NO_PPI_DRV:
	LD	(PPI_DRV_STATE), A
	POP	HL
	POP	DE
	POP	BC
	RET


; ==============================================================================
; SUBSISTEMA MINIMO SIN DRIVER GRAFICO (TEXTO + TILES SCREEN 2/4 + SPRITES MSX1/2)
; Coordenadas de sprites en pixeles fisicos MSX (0..255, 0..191 en S2 / 0..211 en S4)
; ==============================================================================
FB_VDU_MODE:        DEFB 0          ; Comando VDU multi-byte activo
FB_VDU_ARGC:        DEFB 0          ; Bytes de parametros pendientes
FB_ARG_IDX:         DEFB 0          ; Indice de escritura en FB_ARGV (0..8)
FB_ARGV:            DEFS 9          ; Buffer de parametros recibidos en orden directo

; --- Estado de tiles y cursor en SCREEN 2 / SCREEN 4 ---
FB_CUR_X:           DEFB 0          ; Columna actual (0..31)
FB_CUR_Y:           DEFB 0          ; Fila actual (0..23)
FB_LAST_TILE:       DEFB 32         ; Ultimo tile definido por VDU 23, cod (para VDU 23,30)

; --- Estado de sprites (32 planos: 0..31) ---
FB_SPR_ACT:         DEFB 0          ; Sprite activo (0..31)
FB_SPR_CPAT:        DEFB 0          ; Patron activo para VDU 23, 28 (0..255)
FB_SPR_CROW:        DEFB 0          ; Offset fila de color (0 u 8) en SCREEN 4
FB_SPR_X:           DEFS 32         ; X fisica (0..255)
FB_SPR_Y:           DEFS 32         ; Y fisica (0..191 en S2, 0..211 en S4)
FB_SPR_PAT:         DEFS 32         ; Patron asignado (0..255)
FB_SPR_COL:         DEFS 32         ; Color (Sprite Mode 1 en SCREEN 2)
FB_SPR_VIS:         DEFS 32         ; Visibilidad (0=oculto, 1=visible)

; Longitud de parametros para VDU 0..31
FB_ARGC_TBL:
	DEFB	0, 0, 0, 0, 0, 0, 0, 0      ; VDU 0..7
	DEFB	0, 0, 0, 0, 0, 0, 0, 0      ; VDU 8..15
	DEFB	0, 1, 2, 5, 0, 0, 1, 9      ; VDU 16..23
	DEFB	8, 5, 0, 0, 4, 4, 0, 2      ; VDU 24..31

FB_VDU_OUT:
	; 1. Si hay parametros pendientes de un comando multi-byte, guardarlos en FB_ARGV
	LD	A, (FB_VDU_ARGC)
	OR	A
	JR	Z, @FB_NEW_BYTE
	DEC	A
	LD	(FB_VDU_ARGC), A
	LD	A, (FB_ARG_IDX)
	LD	C, A
	INC	A
	LD	(FB_ARG_IDX), A
	LD	B, 0
	LD	HL, FB_ARGV
	ADD	HL, BC
	LD	(HL), E
	LD	A, (FB_VDU_ARGC)
	OR	A
	JP	NZ, @FB_RET_ZERO    ; Aun faltan parametros

	; Todos los parametros recibidos -> despachar comando multi-byte
	LD	A, (FB_VDU_MODE)
	CP	22                  ; VDU 22, n (MODE)
	JP	Z, @FB_VDU22
	CP	23                  ; VDU 23, sub, b1..b8 (Tiles / Sprites)
	JP	Z, @FB_VDU23
	CP	31                  ; VDU 31, x, y (TAB)
	JP	Z, @FB_VDU31
	JP	@FB_RET_ZERO        ; Resto (GCOL, PLOT, etc.): ignorar limpiamente

@FB_NEW_BYTE:
	LD	A, E
	CP	127                 ; DEL
	JP	Z, @FB_DEL
	CP	32                  ; Caracter imprimible (32..255)
	JP	NC, @FB_PRINT_CHAR

	; Comprobar si el codigo de control (0..31) requiere parametros
	LD	(FB_VDU_MODE), A
	LD	L, A
	LD	H, 0
	LD	DE, FB_ARGC_TBL
	ADD	HL, DE
	LD	A, (HL)
	LD	(FB_VDU_ARGC), A
	OR	A
	JR	Z, @FB_CTRL_1BYTE
	XOR	A
	LD	(FB_ARG_IDX), A     ; Reiniciar indice de FB_ARGV
	JP	@FB_RET_ZERO

@FB_CTRL_1BYTE:
	LD	A, (FB_VDU_MODE)
	CP	12                  ; CLS
	JP	Z, @FB_CLS
	CP	30                  ; HOME
	JP	Z, @FB_HOME
	; En SCREEN 2/4 gestionar CR/LF/cursor sobre rejilla 32x24
	CALL	FB_IS_TILE_MODE
	JP	Z, @FB_TILE_CTRL
	LD	A, (FB_VDU_MODE)
	CP	7
	JR	Z, @FB_SEND_A
	CP	8
	JR	Z, @FB_LEFT
	CP	9
	JR	Z, @FB_RIGHT
	CP	10
	JR	Z, @FB_SEND_A
	CP	11
	JR	Z, @FB_UP
	CP	13
	JR	Z, @FB_SEND_A
	JP	@FB_RET_ZERO

@FB_TILE_CTRL:
	LD	A, (FB_VDU_MODE)
	CP	13                  ; CR
	JR	NZ, @FB_TC_LF
	XOR	A
	LD	(FB_CUR_X), A
	JP	@FB_RET_ZERO
@FB_TC_LF:
	CP	10                  ; LF
	JP	NZ, @FB_RET_ZERO
	LD	A, (FB_CUR_Y)
	INC	A
	CP	24
	JR	C, @FB_TC_YOK
	XOR	A
@FB_TC_YOK:
	LD	(FB_CUR_Y), A
	JP	@FB_RET_ZERO

@FB_LEFT:
	LD	A, 1DH
	JR	@FB_SEND_A
@FB_RIGHT:
	LD	A, 1CH
	JR	@FB_SEND_A
@FB_UP:
	LD	A, 1EH
	JR	@FB_SEND_A
@FB_HOME:
	CALL	FB_IS_TILE_MODE
	JP	NZ, @FB_HOME_TXT
	XOR	A
	LD	(FB_CUR_X), A
	LD	(FB_CUR_Y), A
	JP	@FB_RET_ZERO
@FB_HOME_TXT:
	LD	A, 0BH
@FB_SEND_A:
	LD	E, A
@FB_PRINT_CHAR:
	CALL	FB_IS_TILE_MODE
	JP	Z, @FB_PUT_TILE
	LD	C, 02H              ; BDOS Console Output
	CALL	CPM
@FB_RET_ZERO:
	XOR	A
	RET

@FB_DEL:
	CALL	FB_IS_TILE_MODE
	JP	Z, @FB_RET_ZERO
	LD	E, 08H
	LD	C, 02H
	CALL	CPM
	LD	E, ' '
	LD	C, 02H
	CALL	CPM
	LD	E, 08H
	LD	C, 02H
	CALL	CPM
	JP	@FB_RET_ZERO

; --- CLS en modo texto o limpieza de Name Table (1800h) en SCREEN 2 / 4 ---
@FB_CLS:
	CALL	FB_IS_TILE_MODE
	JP	NZ, @FB_CLS_TXT
	LD	HL, 1800H
	LD	BC, 768             ; 32 x 24 tiles
	LD	A, ' '
	LD	IX, FILVRM
	LD	IY, (EXPTBL - 1)
	CALL	CALSLT
	XOR	A
	LD	(FB_CUR_X), A
	LD	(FB_CUR_Y), A
	JP	@FB_RET_ZERO
@FB_CLS_TXT:
	LD	A, 0CH
	JR	@FB_SEND_A

; --- Escribir caracter/tile E en Name Table (1800h + Y*32 + X) ---
@FB_PUT_TILE:
	LD	A, (FB_CUR_Y)
	LD	L, A
	LD	H, 0
	ADD	HL, HL              ; * 2
	ADD	HL, HL              ; * 4
	ADD	HL, HL              ; * 8
	ADD	HL, HL              ; * 16
	ADD	HL, HL              ; * 32
	LD	A, (FB_CUR_X)
	LD	C, A
	LD	B, 0
	ADD	HL, BC
	LD	BC, 1800H
	ADD	HL, BC              ; HL = 1800h + Y*32 + X
	LD	A, E                ; Codigo del tile
	LD	IX, WRTVRM
	LD	IY, (EXPTBL - 1)
	CALL	CALSLT
	; Avanzar cursor (32 x 24)
	LD	A, (FB_CUR_X)
	INC	A
	CP	32
	JR	C, @FB_PT_XOK
	XOR	A
	LD	(FB_CUR_X), A
	LD	A, (FB_CUR_Y)
	INC	A
	CP	24
	JR	C, @FB_PT_YOK
	XOR	A
@FB_PT_YOK:
	LD	(FB_CUR_Y), A
	JP	@FB_RET_ZERO
@FB_PT_XOK:
	LD	(FB_CUR_X), A
	JP	@FB_RET_ZERO

; --- VDU 31, x, y (TAB) ---
@FB_VDU31:
	CALL	FB_IS_TILE_MODE
	JR	Z, @FB_TAB_TILE
	LD	A, (FB_ARGV + 0)
	INC	A
	LD	H, A
	LD	A, (FB_ARGV + 1)
	INC	A
	LD	L, A
	LD	IX, POSIT
	LD	IY, (EXPTBL - 1)
	CALL	CALSLT
	JP	@FB_RET_ZERO
@FB_TAB_TILE:
	LD	A, (FB_ARGV + 0)
	AND	1FH                 ; 0..31
	LD	(FB_CUR_X), A
	LD	A, (FB_ARGV + 1)
	CP	24
	JR	C, @FB_TY_OK
	LD	A, 23
@FB_TY_OK:
	LD	(FB_CUR_Y), A
	JP	@FB_RET_ZERO

; --- VDU 22, n (MODE 0, 1, 2 y 4 en subsistema minimo) ---
@FB_VDU22:
	LD	A, (FB_ARGV + 0)
	CP	0
	JR	Z, @FB_M0
	CP	1
	JR	Z, @FB_M1
	CP	2
	JR	Z, @FB_M24
	CP	4
	JR	Z, @FB_M24
	JP	@FB_RET_ZERO        ; Otros modos requieren grx.lib
@FB_M0:
	LD	A, 40
	LD	(LINL40), A
	XOR	A
	JR	@FB_CHGMOD
@FB_M1:
	LD	A, 80
	LD	(LINL40), A
	XOR	A
	JR	@FB_CHGMOD
@FB_M24:
	; SCREEN 2 (MSX1) o SCREEN 4 (MSX2)
@FB_CHGMOD:
	LD	IX, CHGMOD
	LD	IY, (EXPTBL - 1)
	CALL	CALSLT
	XOR	A
	LD	(FB_CUR_X), A
	LD	(FB_CUR_Y), A
	CALL	FB_IS_TILE_MODE
	JR	NZ, @FB_CHG_DONE
	; Limpiar Name Table (CHGMOD 2/4 la llena con 0..255 x 3)
	LD	HL, 1800H
	LD	BC, 768
	LD	A, ' '
	LD	IX, FILVRM
	LD	IY, (EXPTBL - 1)
	CALL	CALSLT
	; Cargar fuente ROM (CGPNT+1) en los 3 bancos de patrones y rellenar colores
	CALL	FB_INIT_TILE_FONT
	CALL	FB_INIT_SPRITES
@FB_CHG_DONE:
	JP	@FB_RET_ZERO

; --- VDU 23, sub, b1..b8 (Tiles SCREEN 2/4 y Sprites MSX1/MSX2) ---
@FB_VDU23:
	CALL	FB_IS_TILE_MODE
	JP	NZ, @FB_RET_ZERO    ; Solo activo en SCREEN 2 / SCREEN 4
	LD	A, (FB_ARGV + 0)
	CP	27
	JP	Z, @FB_SPR_CMD
	CP	28
	JP	Z, @FB_SPR_LPAT
	CP	29
	JP	Z, @FB_SPR_LCOL
	CP	30
	JP	Z, @FB_TILE_COL
	CP	32
	JP	C, @FB_RET_ZERO
	; sub >= 32: definir patron de tile 8x8 en los 3 bancos (0000h, 0800h, 1000h)
	LD	(FB_LAST_TILE), A
	LD	DE, 0000H
	CALL	FB_WRITE_TILE_3BANKS
	JP	@FB_RET_ZERO

@FB_TILE_COL:
	; VDU 23, 30, c0..c7: color de 8 filas para FB_LAST_TILE en 2000h, 2800h, 3000h
	LD	A, (FB_LAST_TILE)
	LD	DE, 2000H
	CALL	FB_WRITE_TILE_3BANKS
	JP	@FB_RET_ZERO

@FB_SPR_LPAT:
	; VDU 23, 28, b1..b8: subir 8 bytes a 3800h + FB_SPR_CPAT * 8 y auto-incrementar
	LD	A, (FB_SPR_CPAT)
	LD	L, A
	LD	H, 0
	ADD	HL, HL
	ADD	HL, HL
	ADD	HL, HL
	LD	DE, 3800H
	ADD	HL, DE
	EX	DE, HL              ; DE = destino VRAM
	LD	HL, FB_ARGV + 1     ; HL = 8 bytes de patron
	LD	B, 8
	CALL	FB_COPY_TO_VRAM
	LD	A, (FB_SPR_CPAT)
	INC	A
	LD	(FB_SPR_CPAT), A
	JP	@FB_RET_ZERO

@FB_SPR_LCOL:
	; VDU 23, 29, c0..c7: Mode 1 (S2) guarda color en SAT; Mode 2 (S4) sube 8 filas a 1C00h
	LD	A, (SCRMOD)
	CP	4
	JR	Z, @FB_SCOL_M2
	; SCREEN 2 (Sprite Mode 1): 1 color por sprite en FB_SPR_COL[n]
	LD	A, (FB_SPR_ACT)
	LD	E, A
	LD	D, 0
	LD	HL, FB_SPR_COL
	ADD	HL, DE
	LD	A, (FB_ARGV + 1)
	LD	(HL), A
	CALL	FB_SYNC_SPR_SAT
	JP	@FB_RET_ZERO
@FB_SCOL_M2:
	; SCREEN 4 (Sprite Mode 2): SCT en 1C00h + n*16 + FB_SPR_CROW
	LD	A, (FB_SPR_ACT)
	LD	L, A
	LD	H, 0
	ADD	HL, HL
	ADD	HL, HL
	ADD	HL, HL
	ADD	HL, HL              ; n * 16
	LD	A, (FB_SPR_CROW)
	LD	E, A
	LD	D, 0
	ADD	HL, DE
	LD	DE, 1C00H
	ADD	HL, DE
	EX	DE, HL              ; DE = destino VRAM en SCT
	LD	HL, FB_ARGV + 1
	LD	B, 8
	CALL	FB_COPY_TO_VRAM
	LD	A, (FB_SPR_CROW)
	XOR	08H
	LD	(FB_SPR_CROW), A
	JP	@FB_RET_ZERO

@FB_SPR_CMD:
	LD	A, (FB_ARGV + 1)    ; Subcomando sprite (4, 7, 10, 11, 12, 13, 14)
	CP	4
	JP	Z, @FB_SC_SEL
	CP	7
	JP	Z, @FB_SC_MODE
	CP	10
	JP	Z, @FB_SC_PAT
	CP	11
	JP	Z, @FB_SC_SHOW
	CP	12
	JP	Z, @FB_SC_HIDE
	CP	13
	JP	Z, @FB_SC_ABS
	CP	14
	JR	Z, @FB_SC_REL
	JP	@FB_RET_ZERO

@FB_SC_SEL:
	LD	A, (FB_ARGV + 2)
	AND	1FH                 ; 0..31
	LD	(FB_SPR_ACT), A
	XOR	A
	LD	(FB_SPR_CROW), A
	JP	@FB_RET_ZERO

@FB_SC_MODE:
	LD	A, (FB_ARGV + 2)
	AND	03H
	LD	B, A
	LD	A, (RG1SAV)
	AND	0FCH
	OR	B
	LD	B, A                ; B = nuevo R#1
	LD	C, 1                ; C = registro 1
	LD	IX, WRTVDP
	LD	IY, (EXPTBL - 1)
	CALL	CALSLT
	JP	@FB_RET_ZERO

@FB_SC_PAT:
	LD	A, (FB_ARGV + 2)
	LD	(FB_SPR_CPAT), A
	LD	C, A
	LD	A, (FB_SPR_ACT)
	LD	E, A
	LD	D, 0
	LD	HL, FB_SPR_PAT
	ADD	HL, DE
	LD	(HL), C
	CALL	FB_SYNC_SPR_SAT
	JP	@FB_RET_ZERO

@FB_SC_SHOW:
	LD	C, 1
	JR	@FB_SC_VIS
@FB_SC_HIDE:
	LD	C, 0
@FB_SC_VIS:
	LD	A, (FB_SPR_ACT)
	LD	E, A
	LD	D, 0
	LD	HL, FB_SPR_VIS
	ADD	HL, DE
	LD	(HL), C
	CALL	FB_SYNC_SPR_SAT
	JP	@FB_RET_ZERO

@FB_SC_ABS:
	; Pixeles fisicos directos: X = FB_ARGV[2], Y = FB_ARGV[4]
	LD	A, (FB_SPR_ACT)
	LD	E, A
	LD	D, 0
	LD	HL, FB_SPR_X
	ADD	HL, DE
	LD	A, (FB_ARGV + 2)
	LD	(HL), A
	LD	HL, FB_SPR_Y
	ADD	HL, DE
	LD	A, (FB_ARGV + 4)
	LD	(HL), A
	CALL	FB_SYNC_SPR_SAT
	JP	@FB_RET_ZERO

@FB_SC_REL:
	; Desplazamiento relativo fisico (8 bits con signo): dx = ARGV[2], dy = ARGV[4]
	LD	A, (FB_SPR_ACT)
	LD	E, A
	LD	D, 0
	LD	HL, FB_SPR_X
	ADD	HL, DE
	LD	A, (FB_ARGV + 2)
	ADD	A, (HL)
	LD	(HL), A
	LD	HL, FB_SPR_Y
	ADD	HL, DE
	LD	A, (FB_ARGV + 4)
	ADD	A, (HL)
	LD	(HL), A
	CALL	FB_SYNC_SPR_SAT
	JP	@FB_RET_ZERO

; ------------------------------------------------------------------------------
; Helpers del subsistema minimo de Tiles y Sprites
; ------------------------------------------------------------------------------

; FB_IS_TILE_MODE: Devuelve Zero = 1 (Z) si SCRMOD es 2 o 4
FB_IS_TILE_MODE:
	LD	A, (SCRMOD)
	CP	2
	RET	Z
	CP	4
	RET

; FB_WRITE_TILE_3BANKS: Copia 8 bytes de FB_ARGV+1 a DE + A*8 en los 3 bancos (+800h)
FB_WRITE_TILE_3BANKS:
	LD	L, A
	LD	H, 0
	ADD	HL, HL
	ADD	HL, HL
	ADD	HL, HL              ; A * 8
	ADD	HL, DE              ; HL = dir banco 0
	LD	B, 3
@FB_B3_LP:
	PUSH	BC
	PUSH	HL
	EX	DE, HL              ; DE = destino VRAM
	LD	HL, FB_ARGV + 1     ; HL = origen RAM
	LD	B, 8
	CALL	FB_COPY_TO_VRAM
	POP	HL
	LD	DE, 0800H
	ADD	HL, DE              ; Siguiente banco (+2048 bytes)
	POP	BC
	DJNZ	@FB_B3_LP
	RET

; FB_INIT_TILE_FONT: Copia la fuente ROM (2048B) a los 3 bancos (0000h/0800h/1000h)
; y rellena los 3 bancos de color (2000h..37FFh) con (FORCLR << 4) | BAKCLR.
FB_INIT_TILE_FONT:
	LD	DE, 0000H
	LD	B, 3
@FB_TF_LP:
	PUSH	BC
	PUSH	DE
	LD	HL, (CGPNT + 1)     ; Direccion de la fuente en ROM BIOS (Pagina 0)
	LD	BC, 0800H
	LD	IX, LDIRVM
	LD	IY, (EXPTBL - 1)
	CALL	CALSLT
	POP	HL
	LD	DE, 0800H
	ADD	HL, DE
	EX	DE, HL
	POP	BC
	DJNZ	@FB_TF_LP
	LD	A, (FORCLR)
	RLCA
	RLCA
	RLCA
	RLCA
	AND	0F0H
	LD	E, A
	LD	A, (BAKCLR)
	AND	0FH
	OR	E
	LD	HL, 2000H
	LD	BC, 1800H           ; 3 * 2048 = 6144 bytes
	LD	IX, FILVRM
	LD	IY, (EXPTBL - 1)
	JP	CALSLT

; FB_INIT_SPRITES: Limpia estado RAM y oculta los 32 sprites en SAT
FB_INIT_SPRITES:
	XOR	A
	LD	(FB_SPR_ACT), A
	LD	(FB_SPR_CPAT), A
	LD	(FB_SPR_CROW), A
	LD	HL, FB_SPR_X
	LD	DE, FB_SPR_X + 1
	LD	BC, 32 * 5 - 1
	LD	(HL), A
	LDIR
	; Ocultar los 32 sprites en SAT (Y=192 en S2, Y=212 en S4 para no cortar planos)
	LD	B, 32
	XOR	A
@FB_IS_LP:
	PUSH	BC
	PUSH	AF
	LD	(FB_SPR_ACT), A
	CALL	FB_SYNC_SPR_SAT
	POP	AF
	INC	A
	POP	BC
	DJNZ	@FB_IS_LP
	XOR	A
	LD	(FB_SPR_ACT), A
	RET

; FB_SYNC_SPR_SAT: Actualiza los 4 bytes en SAT del sprite activo (FB_SPR_ACT)
;   SCREEN 2 (Mode 1): SAT en 1B00h, Y oculto = 192 (< 208)
;   SCREEN 4 (Mode 2): SAT en 1E00h, Y oculto = 212 (< 216)
FB_SYNC_SPR_SAT:
	LD	A, (FB_SPR_ACT)
	LD	E, A
	LD	D, 0
	LD	HL, FB_SPR_VIS
	ADD	HL, DE
	LD	A, (HL)
	OR	A
	JR	NZ, @FB_SV_ON
	; Oculto: Y = 212 en SCREEN 4, Y = 192 en SCREEN 2
	LD	A, (SCRMOD)
	CP	4
	LD	A, 212
	JR	Z, @FB_SV_YOK
	LD	A, 192
	JR	@FB_SV_YOK
@FB_SV_ON:
	LD	HL, FB_SPR_Y
	ADD	HL, DE
	LD	A, (HL)
	DEC	A                   ; VDP dibuja el sprite en Y + 1
@FB_SV_YOK:
	LD	(SCRAP + 0), A      ; Byte 0: Y
	LD	HL, FB_SPR_X
	ADD	HL, DE
	LD	A, (HL)
	LD	(SCRAP + 1), A      ; Byte 1: X
	LD	HL, FB_SPR_PAT
	ADD	HL, DE
	LD	A, (HL)
	LD	(SCRAP + 2), A      ; Byte 2: Patron
	LD	HL, FB_SPR_COL
	ADD	HL, DE
	LD	A, (HL)
	LD	(SCRAP + 3), A      ; Byte 3: Color (Mode 1) / Reservado (Mode 2)

	; Calcular direccion SAT: 1B00h (S2) o 1E00h (S4) + n*4
	LD	L, E
	LD	H, 0
	ADD	HL, HL
	ADD	HL, HL
	LD	A, (SCRMOD)
	CP	4
	LD	DE, 1E00H
	JR	Z, @FB_SAT_OK
	LD	DE, 1B00H
@FB_SAT_OK:
	ADD	HL, DE
	EX	DE, HL              ; DE = destino VRAM en SAT
	LD	HL, SCRAP           ; HL = 4 bytes en RAM
	LD	B, 4
	JP	FB_COPY_TO_VRAM

; FB_COPY_TO_VRAM: Copia B bytes de RAM (HL, seguro en Pagina 0) a VRAM (DE)
; usando WRTVRM via CALSLT para evitar que LDIRVM lea ROM en Pagina 0.
FB_COPY_TO_VRAM:
@FB_CV_LP:
	LD	A, (HL)
	INC	HL
	PUSH	BC
	PUSH	HL
	PUSH	DE
	EX	DE, HL              ; HL = direccion VRAM destino
	LD	IX, WRTVRM
	LD	IY, (EXPTBL - 1)
	CALL	CALSLT
	POP	DE
	INC	DE
	POP	HL
	POP	BC
	DJNZ	@FB_CV_LP
	RET

;-----------------MINIMUN ROUTINES FOR OUTPUT CHARS WITHOUT GRX.BIN-------

WRITE_VDU:
;------We need this WRITE_VDU for VDU Command because 
;------cmos.OSWRCH (cmos.asm) uses 06h cpm call 
;------06h subrutine cannot send FF to the console output
;------and we need that to send logical coords to the VDU
;------vdudrv.OSWRCH uses 02H subrutine so only writes to console
;------name changed to WRITE_VDU	 

	CP	14                  ; VDU 14: Activar modo paginado
	JR	Z, @WV_PAGE_ON
	CP	15                  ; VDU 15: Desactivar modo paginado
	JR	Z, @WV_PAGE_OFF
	CP	12                  ; VDU 12 (CLS): Reiniciar contador paginado
	JR	NZ, @WV_SEND
	PUSH	AF
	LD	A, 22
	LD	(PAGECNT), A
	POP	AF
	JR	@WV_SEND
@WV_PAGE_ON:
	PUSH	AF
	LD	A, 1
	LD	(PAGEMODE), A
	LD	A, 22
	LD	(PAGECNT), A
	POP	AF
	JR	@WV_SEND
@WV_PAGE_OFF:
	PUSH	AF
	XOR	A
	LD	(PAGEMODE), A
	POP	AF
@WV_SEND:
	PUSH	DE
	LD	E, A
	LD	A, 02H
	CALL	BDOS0
	POP	DE
	RET


;-----------------------------RT CLOCK ---------------------------------------------------

;----READY----
;GETIMS	- Read real-time clock as string.
;  	  Outputs:  TIME$ in string accumulator
;                   E = string length (25)
; 	  Destroys: A,B,C,D,E,H,L,F
;
;USES Function STR - convert numeric value to ASCII string.
;   Inputs: HLH'L'C = integer or floating-point number
;           DE = address at which to store string
;           IX = address of @% format control
;    LD	    A,37
;    CALL    FPP		  ;STR          ; HLH'L' 
;THIS IS A VERY LONG IMPLEMENTATION BECAUSE MSX BIOS HAS NOTHING 
;LIKE STRING REPRESENTATION ALMOST AS A BDOS SUBRUTINE (mybe basic rom has something closer)
DAY_OF_WEEK:	DEFM	"Sun.Mon.Tue.Wed.Thu.Fri.Sat." ; four chars per day
DAYFORMAT:	    DEFM	"@00" 
MONTHS:	DEFM	"Jan Feb Mar Apr May Jun Jul Ago Sep Oct Nov Dec" ; four chars per month
YEARFORMAT:	    DEFM	"@00"

GETIMS:	
	LD	HL,SCRAP
	LD	(HL),0
    LD	C,BDOS_GET_DATE
    CALL  BDOS
    ;HL register ⟵ year
    ;D register ⟵ month
    ;E register ⟵ day of month
    ;A register ⟵ day of week
    PUSH HL
    PUSH DE

    LD HL, DAY_OF_WEEK
    RLCA   ;*2
    RLCA   ;*4
    LD C,A
    LD B,0
    ADD HL,BC
    LD  DE, SCRAP
    LD A,(HL)           ;copy four chars (day) from DAY_OF_WEEK+A to SCRAP
    LD (DE),A
    INC HL
    INC DE
    LD A,(HL)
    LD (DE),A
    INC HL
    INC DE
    LD A,(HL)
    LD (DE),A
    INC HL
    INC DE
    LD A,(HL)
    LD (DE),A           ;now scrap is "Day."

    INC DE
    LD HL,SP
    LD A,(HL)
    CP 9
    JR NC, LENGTH2  ; Salta si A < 9 (Si Carry=1). Si NO salta, sabemos que A >= 9.
    LD A,'0'
    LD (DE),A           ;now scrap is "Day. 0"
    INC DE    
;
;   Convert day of month to format dd  
LENGTH2:
    EXX
    POP HL              ;DE (month,day of month) was in the pile so now H is month and L is day of month
    LD A,L
    PUSH HL
    LD H,0
    EXX
    PUSH DE             ;Store DE
    LD HL,0
    LD C,0
    ;DE points to scrap next address
    LD IX, DAYFORMAT   ;leading 0 dd format 
    LD	    A,37
    CALL    FPP		   ;STR          ; HLH'L'C stores the number (C=0 means number is Integer)
    POP DE
    INC DE 
    INC DE 
    LD A,' '
    LD (DE),A           ;now scrap is "Day.dd "
    INC DE
;now month
    POP HL              ; H is month and L is day of month
    LD A,H
    LD HL, MONTHS
    RLCA ;a*2
    RLCA ;a*4
    LD C,A
    LD B,0
    ADD HL,BC
    LD A,(HL)           ;copy four chars (day) from MONTHS+A to SCRAP
    LD (DE),A
    INC HL
    INC DE
    LD A,(HL)
    LD (DE),A
    INC HL
    INC DE
    LD A,(HL)
    LD (DE),A
    INC HL
    INC DE
    LD A,(HL)
    LD (DE),A           
    INC DE ;now scrap is "Day.dd Mon "
    
;now the year
    EXX
    POP HL              ;year was in the pile
    EXX
    LD HL,0
    LD C,0
    LD IX, YEARFORMAT   ;leading 0 dd format 
    LD	    A,37
    PUSH DE
    CALL    FPP		   ;STR          ; HLH'L'C stores the number (C=0 means number is Integer)
    POP DE
    INC DE
    INC DE
    INC DE
    INC DE
    LD A,','
    LD (DE),A           ;now scrap is "Day.dd Mon yyyy,"
  
; now the time hh:mm:ss----------------------------------------
    LD	C,BDOS_GET_TIME
    CALL  BDOS
    ;H register ⟵ hour
    ;L register ⟵ minute
    ;D register ⟵ second
    ;E register ⟵ 1/100 second
    PUSH DE
    PUSH HL

    LD DE, SCRAP + 17
    PUSH DE
    LD A,H
    CP 9
    JR NC, LENGTH21  ; Salta si A < 9 (Si Carry=1). Si NO salta, sabemos que A >= 9.
    ;   Convert h to format hh 
    POP DE
    LD A,'0'
    LD (DE),A         
    INC DE
    PUSH DE

LENGTH21:
    LD L,H 
    LD H,0
    EXX
    LD HL,0
    POP DE
    LD C,0
    LD IX, DAYFORMAT   ;leading 0 dd format 
    LD	    A,37
    CALL    FPP		   ;STR          ; HLH'L'C stores the number (C=0 means number is Integer)
    INC DE
    LD A,':'
    LD (DE),A
    
;-----mm----------------------------------------
    POP HL
    LD DE, SCRAP + 21
    PUSH DE
    LD A,L
    CP 9
    JR NC, LENGTH22  ; Salta si A < 9 (Si Carry=1). Si NO salta, sabemos que A >= 9.
    POP DE
    ;   Convert m to format mm 
    LD A,'0'
    LD (DE),A  
    INC DE   
    PUSH DE

LENGTH22:
    LD H,0
    EXX
    LD HL,0
    POP DE
    LD HL,0
    LD C,0
    LD IX, DAYFORMAT   ;leading 0 dd format 
    LD	    A,37
    CALL    FPP		   ;STR          ; HLH'L'C stores the number (C=0 means number is Integer)
    LD DE, SCRAP + 23
    LD A,':'
    LD (DE),A
;-----ss----------------------------------------
    POP HL ; hl is de (seconds and csec)
    LD DE, SCRAP + 24
    PUSH DE
    LD A,H
    CP 9
    JR NC, LENGTH23  ; Salta si A < 9 (Si Carry=1). Si NO salta, sabemos que A >= 9.
    ;   Convert s to format ss 
    POP DE
    LD A,'0'
    LD (DE),A         
    INC DE
    PUSH DE

LENGTH23:
    LD L,H
    LD H,0
    EXX
    LD HL,0
    POP DE
    LD C,0
    LD IX, DAYFORMAT   ;leading 0 dd format 
    LD	    A,37
    CALL    FPP		   ;STR          ; HLH'L'C stores the number (C=0 means number is Integer)

    LD DE, SCRAP + 26
    LD (DE),0
	LD	HL,SCRAP
	LD	DE,ACCS
	LD	A,(HL)
	CP	E
	RET	Z
	LD	BC,26
	LDIR
	RET

;
;PUTIMS	- Wtite real-time clock as string.
;  	  Inputs:   string in string accumulator
;                   E = string length
; 	  Destroys: A,B,C,D,E,H,L,F
;
PUTIMS:	LD	A,E		;Length
	CP	26
	RET	NC
	LD	B,0
	LD	C,A
	LD	DE,SCRAP+1
	LD	HL,ACCS
	LDIR
	LD	HL,SCRAP
	LD	(HL),A
	LD	A,15
	JP	OSWORD




CLRSCN:
    LD      A, 12
    JP      WRITE_VDU

;--------------------------------------VDU OPERATIONS--------------------------------------
;
;PCSR	- Move cursor to specified position.
;   	  Inputs: DE = horizontal position (LHS=0)
;                 HL = vertical position (TOP=0)
; 	  Destroys: A,D,E,H,L,F
;
PCSR:
		LD	A,31
		CALL	WRITE_VDU
		LD	A,E   
		CALL	WRITE_VDU
		LD	A,L
		JP		WRITE_VDU  ;writes the vdu command  and choords
		JP  EXPR3 ;I DON KNOW WHY CALLING EXPR3 ANYWAY WORKS......


;POINT - var=POINT(x,y)
; read the color of the pixel xy
POINT:	CALL	EXPRI
	EXX
	PUSH	HL
	CALL	CEXPRI
	EXX
	POP	DE
	CALL	BRAKET
	;replaced system call by VDU 128 cmd
	LD	C,129
	CALL	VDU25_CMD
	;colour should be in A
	LD  L,A
	ADD	A,1
	SBC	A,A
	LD	H,A
RETEXX:	EXX
	LD	H,A
	LD	L,A
	XOR	A
	LD	C,A
	RET
;
;ADVAL - var=ADVAL(n)
;  Delegado a ppi.lib (DEVICE_ID=152, E=1) usando SCRAP en Pagina 0.
;  0=triggers, 1/2=Joy1/2 dirs, 3/4=Joy1/2 6b, 5/6=Vaus1/2, 7/8=Vaus btn,
;  15/16=Vaus raw, 20..24=FNtrig(0..4), 30..32=Mouse cfg, -1..-11=FNkeyrow, -100..-187=FNkey
ADVAL:	CALL	ITEMI
	EXX				; HL = canal n (16 bits con signo)
	LD	(SCRAP), HL		; Pasar canal en SCRAP+0..+1 (Pagina 0)
	PUSH	IX
	PUSH	IY
	LD	A, (PPI_DRV_STATE)
	CP	0FFH
	CALL	Z, DETECT_PPI_DRIVER
	OR	A
	JR	Z, @ADVAL_NONE
	LD	D, PPI_DEV_ID
	LD	E, PPI_FUNC_ADVAL
	LD	HL, SCRAP
	CALL	EXTBIO			; ppi.lib escribe resultado en SCRAP+2..+3
	LD	HL, (SCRAP + 2)
	JR	@ADVAL_DONE
@ADVAL_NONE:
	LD	HL, 0
@ADVAL_DONE:
	POP	IY
	POP	IX
	LD	A, H
	ADD	A, A			; Carry = bit 15 de HL (1 si negativo, ej. -1)
	SBC	A, A			; A = FFh si negativo, 00h si positivo
	JR	RETEXX
;
;MODEFN - var=MODE
;----READY----
MODEFN:
	LD	A, (TTX_ACTIVE)
	OR	A
	JR	NZ, @MODEFN_RET
	LD	A, (SCRMOD)      ; A = display mode
@MODEFN_RET:
	LD	L, A

RETU8:	XOR	A
	LD	H,A
	JR	RETEXX
;
;WIDFN - var=WIDTH
;----READY----
WIDFN:	LD	A,(WIDTH)
	LD	L,A
	JR	RETU8
;
;ENVEL - ENVELOPE var,var,var,var,var,var,var,
;                 var,var,var,var,var,var,var
;
ENVEL:	LD	B,0
	LD	IX,SCRAP
	PUSH	BC
	PUSH	IX
ENVEL1:	CALL	EXPRI
	EXX
	POP	IX
	POP	BC
	LD	(IX),L
	LD	A,B
	CP	13
	JR	Z,ENVEL2
	INC	B
	INC	IX
	PUSH	BC
	PUSH	IX
	CALL	COMMA
	JR	ENVEL1
ENVEL2:	
	LD   D, AUDIO_DEV_ID
	LD	 HL,SCRAP
	LD   E,FUNC_BBC_ENVEL		; CMD 4 ENVELOPE
	CALL EXTBIO  
	JP	XEQ
;
;SOUND - SOUND var,var,var,var
;
SOUND:	LD	B,0
	LD	IX,SCRAP
	PUSH	BC
	PUSH	IX
SOUND1:	CALL	EXPRI
	EXX
	POP	IX
	POP	BC
	LD	(IX+0),L
	LD	(IX+1),H
	INC	IX
	INC	IX
	INC	B
	INC	B
	LD	A,B
	CP	8
	JR	Z,SOUND2
	PUSH	BC
	PUSH	IX
	CALL	COMMA
	JR	SOUND1
SOUND2:	
	LD   D, AUDIO_DEV_ID
	LD	 HL,SCRAP
	LD   E,FUNC_BBC_SOUND		; CMD 1 WRITE TO VDU
	CALL EXTBIO  
	JP	XEQ
;
;MODE - MODE n
;
MODE:	CALL	EXPRI
	XOR	A
	LD	(COUNT),A
	EXX
	LD	H,L
	LD	L,22        ;22 is the VDU command for changing screen mode
	CALL	WRCH2   ;writes the vdu command (22) and then the mode, changes the graphic mode
	JR	XEQGO1
;
;CLG
;
CLG:	LD	A,16
	CALL	WRITE_VDU
	JR	XEQGO1
;
;ORIGIN x,y
;
ORIGIN: CALL    EXPRI
        EXX
	PUSH	HL
        CALL    CEXPRI
	EXX
        POP	DE
	LD	C,29
	CALL	WRCH5
        JR	XEQGO1
;
;COLOUR n
;COLOUR n,p
;COLOUR n,r,g,b
;
COLOUR:	CALL	EXPRI		;n
	EXX
	LD	A,(IY)
	CP	','
    JR      Z,PALCOL
	LD	H,L
	LD	L,17
	CALL	WRCH2
	JR	XEQGO1
;
PALCOL:	PUSH	HL
	CALL	CEXPRI		;p or r
	EXX
	EX	DE,HL
	LD	HL,0
	LD	A,(IY)
	CP	','
	JR	NZ,PALET1
	PUSH	DE
	CALL	CEXPRI		;g
	EXX
	PUSH	HL
	CALL	CEXPRI		;b
	EXX
	POP	DE
	POP	BC
	LD	A,L
	POP	HL
	LD	D,C		;r
	LD	C,L		;n
	LD	L,E		;g
	LD	H,A		;b
	LD	E,16
	PUSH	BC
PALET1:	POP	BC
	LD	B,19
	CALL	WRCH6
	JR	XEQGO1
;
;GCOL [a,]b
;
GCOL:	CALL	EXPRI
	EXX
	LD	E,0
	LD	A,(IY)
	CP	','
	JR	NZ,GCOL0
	PUSH	HL
	CALL	CEXPRI
	EXX
	POP	DE
GCOL0:	LD	H,L
	LD	L,E
	LD	D,18
	CALL	WRCH3		;DLH
XEQGO1:	JP	XEQ
;
;CSRON  - Turn caret on
;CSROFF - Turn caret off
;
CSRON:	LD	C,1
	JR	CSRGO
;
CSROFF:	LD	C,0
CSRGO:	LD	A,23
	CALL	WRITE_VDU
	LD	A,1
	CALL	WRITE_VDU
	LD	A,C
	LD	B,8
CSRGO1:	CALL	WRITE_VDU
	XOR	A
	DJNZ	CSRGO1
	JR	XEQGO1
;
;LINE x1,y1,x2,y2
;
LINE:	CALL	EXPRI
	EXX
	PUSH	HL
	CALL	EXPR3
	EX	(SP),HL		;HL <- x1, (SP) <- y2
	PUSH	BC
	EX	DE,HL
	LD	C,4
	CALL	VDU25_CMD
	POP	DE
	POP	HL
	LD	C,5
	JR	PLOT4A
;
;CIRCLE [FILL] x,y,r
;
CIRCLE:	CP	TFILL
	PUSH	AF
	JR	NZ,CIRCL0
	INC	IY
CIRCL0:	CALL	EXPRI
	EXX
	PUSH	HL
	CALL	CEXPRI
	EXX
	PUSH	HL
	CALL	CEXPRI
	EXX
	POP	BC		;y
	POP	DE		;x
	PUSH	HL
	LD	L,C
	LD	H,B
	LD	C,4		; PLOT 4 = MOVE
	CALL	VDU25_CMD
	POP	DE		;r
	LD	HL,0
        POP	AF
	LD	C,145		; PLOT 145 = outline circle
	JR	NZ,PLOT4A
	LD	C,153		; PLOT 153 = filled circle
PLOT4A:	JR	PLOT4
;
;ELLIPSE [FILL] x,y,a,b
;
ELLIPS:	CP	TFILL
	PUSH	AF
	JR	NZ,ELLIP0
	INC	IY
ELLIP0:	CALL	EXPRI
	EXX
	PUSH	HL
	CALL	EXPR3
	EX	(SP),HL		;HL <- x, (SP) <- b
	PUSH	BC
	EX	DE,HL
	LD	C,4		; PLOT 4 = Move absolute
	CALL	VDU25_CMD
	POP	DE		;a
	PUSH	DE
	LD	HL,0
	LD	C,L		; PLOT 0 - Move relative
	CALL	VDU25_CMD
        POP	DE		;a
	XOR	A
	LD	L,A
	LD	H,A
	SBC	HL,DE
	EX	DE,HL
	POP	HL		;b
	POP	AF
	LD	C,193		; PLOT 193 = outline ellipse
	JR	NZ,PLOT4
	LD	C,201		; PLOT 201 = filled ellipse
	JR	PLOT4
;
;MOVE [BY} x,y
;DRAW [BY] x,y
;PLOT [BY] [n,]x,y
;FILL [BY] x,y
;
MOVE:	LD	C,4
	JR	PLOT1
;
DRAW:	LD	C,5
	JR	PLOT1
;
FILL:	LD	C,133
	JR	PLOT1
;
PLOT:	LD	C,69
	CP	TBY
	JR	Z,PLOT1
	CALL	EXPRI
	EXX
	PUSH	HL
	CALL	CEXPRI
	EXX
	LD	A,(IY)
	CP	','
	JR	Z,PLOT3
	POP	DE
	LD	C,69
	JR	PLOT4
;
PLOT1:	CP	TBY
	JR	NZ,PLOT2
	INC	IY
	RES	2,C		;Change absolute to relative
PLOT2:	PUSH	BC
	CALL	EXPRI
	EXX
PLOT3:	PUSH	HL
	CALL	CEXPRI
	EXX
	POP	DE
	POP	BC
PLOT4:	CALL	VDU25_CMD
	JP	XEQ
;
;RECTANGLE [FILL] x,y,w[,h] [TO xnew,ynew]
;
RECTAN:	CP	TFILL
	PUSH	AF
	JR	NZ,RECT0
	INC	IY
RECT0:	CALL	EXPRI
	EXX
	PUSH	HL
	CALL	CEXPRI
	EXX
	PUSH	HL
	CALL	CEXPRI
	EXX
	PUSH	HL
	LD	A,(IY)
	CP	','
	JR	NZ,RECT1
	CALL	CEXPRI
	EXX
RECT1:	POP	BC		;w
	POP	DE		;y
	EX	(SP),HL		;HL <- x, (SP) <- h
	PUSH	BC
	EX	DE,HL
	LD	C,4
	CALL	VDU25_CMD
	LD	A,(IY)
	CP	TTO
	JR	Z,RECTTO
	POP	DE		;w
	POP	HL		;h
	POP	AF
	JR	NZ,OUTLIN
	LD	C,97
	JR	PLOT4
;
;Block copy / move:
;
RECTTO:	INC	IY		; Bump over TO
	CALL	EXPRI
	EXX
	PUSH	HL
	CALL	CEXPRI
	EXX
	POP	BC		;newx
	POP	DE		;w
	EX	(SP),HL		;HL <- h, (SP) <- newy
	PUSH	BC
	LD	C,0
	CALL	VDU25_CMD
	POP	DE		;newx
	POP	HL		;newy
	POP	AF
	LD	C,190		; PLOT 190 - Block copy
	JR	NZ,PLOT4B
	DEC	C		; PLOT 189 - Block move
PLOT4B:	JR	PLOT4
;
;Outline rectangle:
;
OUTLIN:	LD	C,9		; PLOT 9 - draw relative
	PUSH	HL
	LD	HL,0
	CALL	VDU25_CMD		; side 1
	POP	HL
	PUSH	DE
	LD	DE,0
	CALL	VDU25_CMD		; side 2
	POP	DE
	PUSH	HL
	XOR	A
	LD	L,A
	LD	H,A
	SBC	HL,DE
	EX	DE,HL
	LD	L,A
	LD	H,A
	CALL 	VDU25_CMD		; side 3
	POP	DE
	XOR	A
	LD	L,A
	LD	H,A
	SBC	HL,DE
	LD	E,A
	LD	D,A
	JR	PLOT4B
;
;MOUSE x, y, b
;  Delegado a ppi.lib (DEVICE_ID=152, E=2) usando SCRAP en Pagina 0.
;  SCRAP+0..+1 = X (0..1279), SCRAP+2..+3 = Y (0..1023), SCRAP+4..+5 = B (4=Izq, 1=Der)
MOUSE:	PUSH	IX
	PUSH	IY
	LD	A, (PPI_DRV_STATE)
	CP	0FFH
	CALL	Z, DETECT_PPI_DRIVER
	OR	A
	JR	Z, @MOUSE_NONE
	LD	D, PPI_DEV_ID
	LD	E, PPI_FUNC_MOUSE
	LD	HL, SCRAP
	CALL	EXTBIO
	LD	BC, (SCRAP + 4)		; Botones
	LD	DE, (SCRAP + 2)		; Y
	LD	HL, (SCRAP + 0)		; X
	JR	@MOUSE_GOT
@MOUSE_NONE:
	LD	BC, 0
	LD	DE, 0
	LD	HL, 0
@MOUSE_GOT:
	POP	IY
	POP	IX
	PUSH	BC			; 3er param: b
	PUSH	DE			; 2o param: y
	PUSH	HL			; 1er param: x
	CALL	VAR
	POP	HL
	CALL	STOREI
	CALL	COMMA
	CALL	NXT
	CALL	VAR
	POP	HL
	CALL	STOREI
	CALL	COMMA
	CALL	NXT
	CALL	VAR
	POP	HL
	CALL	STOREI
XEQGO2:	JP	XEQ
;
;WAIT [n]
;
WAIT:	CALL	TERMQ
	JR	Z,XEQGO2
	CALL	EXPRI
	EXX
	LD	B,H
	LD	C,L
	CALL	GETIME
	ADD	HL,BC
	LD	BC,0
	EX	DE,HL
	ADC	HL,BC
	EX	DE,HL
WAIT1:	CALL	TRAP
	PUSH	DE
	PUSH	HL
	CALL	GETIME
	POP	BC
	OR	A
	SBC	HL,BC
	LD	H,B
	LD	L,C
	EX	DE,HL
	POP	BC
	SBC	HL,BC
	JR	NC,XEQGO2
	EX	DE,HL
	LD	D,B
	LD	E,C
	JR	WAIT1


VDU25_CMD:	LD	B,25
	WRCH6:	LD	A,B
		CALL	WRITE_VDU
	WRCH5:	LD	A,C
		CALL	WRITE_VDU
	WRCH4:	LD	A,E
		CALL	WRITE_VDU
	WRCH3:	LD	A,D
		CALL	WRITE_VDU
	WRCH2:	LD	A,L   
		CALL	WRITE_VDU
		LD	A,H
		JP	WRITE_VDU
;
EXPR3:	CALL	CEXPRI
		EXX
		PUSH	HL
		CALL	CEXPRI
		EXX
		PUSH	HL
		CALL	CEXPRI
		EXX
		POP	BC		;x2
		POP	DE		;y1
		RET
;
CEXPRI:	CALL	COMMA
	JP	EXPRI
;
STOREI:	BIT	7,A
	JR	NZ,EEK
	BIT	6,A
	JR	NZ,EEK
	EXX
	LD	HL,0
	LD	C,L
	JP	STOREN
;
EEK:	LD	A,50
	CALL	EXTERR
	DEFB	13H		;'Bad '
	DEFB	04H		;'MOUSE'
	DEFB	20H
	DEFB	15H		;'variable'
	DEFB	0
;
TINT:
TINTFN:
	XOR	A
	CALL	EXTERR
	DEFM	"Sorry"
	DEFB	0
;
; ==============================================================================
; SYS dev_id, func [, arg1, ..., arg8] [TO var1, ..., var8]
;   Interfaz generica de alto rendimiento para librerias EXTBIO (GAME.LIB=153,
;   futuras librerias 154..254, etc.) con convencion de buffer HL = SCRAP.
;   - Limpia SCRAP+0..+15 (argumentos omitidos = 0; driver ausente devuelve 0).
;   - Empaqueta hasta 8 argumentos de 16 bits en SCRAP+0..+15 (Pagina 0).
;   - Llama a EXTBIO con D = dev_id, E = func, HL = SCRAP, A = 0.
;   - Si hay clausula TO, recoge hasta 8 valores de 16 bits desde SCRAP+0..+15.
; ==============================================================================
SYS:
	CALL	EXPRI               ; Evaluar DEVICE_ID (0..255)
	EXX
	LD	A, L                ; A = dev_id
	PUSH	AF                  ; [SP] = dev_id
	CALL	COMMA               ; Coma obligatoria entre dev_id y func
	CALL	EXPRI               ; Evaluar numero de funcion (0..255)
	EXX
	POP	AF                  ; A = dev_id
	LD	D, A                ; D = dev_id
	LD	E, L                ; E = func
	PUSH	DE                  ; Guardar DE = (dev_id, func) en pila

	; 1. Limpiar SCRAP+0..+15 a 0 antes de cargar argumentos opcionales
	LD	HL, SCRAP
	LD	DE, SCRAP + 1
	LD	BC, 15
	LD	(HL), 0
	LDIR

	; 2. Evaluar argumentos opcionales (, arg1, ..., arg8) en SCRAP
	LD	IX, SCRAP
	LD	B, 8                ; Maximo 8 argumentos de 16 bits (16 bytes)
@SYS_ARGLP:
	CALL	NXT
	CP	','
	JR	NZ, @SYS_EXEC
	INC	IY                  ; Saltar ','
	PUSH	BC
	PUSH	IX
	CALL	EXPRI
	EXX                         ; HL = valor entero 16 bits
	POP	IX
	POP	BC
	LD	(IX+0), L
	LD	(IX+1), H
	INC	IX
	INC	IX
	DJNZ	@SYS_ARGLP

@SYS_EXEC:
	POP	DE                  ; Recuperar D = dev_id, E = func
	PUSH	IX
	PUSH	IY
	LD	HL, SCRAP           ; HL = buffer de entrada/salida en Pagina 0
	XOR	A                   ; A = 0 (permite detectar presencia en func 0)
	CALL	EXTBIO
	POP	IY
	POP	IX

	; 3. Comprobar si existe clausula opcional TO var1, ..., var8
	CALL	NXT
	CP	TTO                 ; Token 'TO' (0B8h)?
	JP	NZ, XEQ
	INC	IY                  ; Saltar token 'TO'
	LD	HL, SCRAP
	LD	B, 8                ; Maximo 8 variables de retorno
@SYS_TOLP:
	LD	E, (HL)
	INC	HL
	LD	D, (HL)             ; DE = resultado 16 bits desde SCRAP
	INC	HL
	PUSH	BC
	PUSH	HL                  ; Guardar puntero al siguiente word de SCRAP
	PUSH	DE                  ; Guardar valor a almacenar
	CALL	NXT
	CALL	VAR                 ; Devuelve IX = direccion de variable, A = tipo
	POP	HL                  ; HL = valor 16 bits a guardar (IX intacto!)
	CALL	STOREI              ; Guardar entero 16 bits en (IX)
	POP	HL                  ; Restaurar puntero SCRAP
	POP	BC
	CALL	NXT
	CP	','
	JP	NZ, XEQ
	INC	IY                  ; Saltar ','
	DJNZ	@SYS_TOLP
	JP	XEQ
;