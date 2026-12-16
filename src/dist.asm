
;	TITLE	BBCDIST.Z80 (C) R.T.RUSSELL 1982-2024
;
;BBC BASIC (Z80) - CP/M VERSION 2.20 & 3.00 (MSX-DOS 2 ADAPTATION)
;(C) COPYRIGHT R.T.RUSSELL, 1982-2024.
;ALL RIGHTS RESERVED.
;
;THE PROGRAM RESIDES AT 100H FOR EASE OF LOADING.
;*** MANTIENE EXACTAMENTE 200 BYTES (0100H..01C8H) PARA NO DESPLAZAR EL BINARIO ***
;
	PUBLIC	PUTCSR
	PUBLIC	GETCSR
	PUBLIC	PUTIME
	PUBLIC	GETIME
	PUBLIC	GETKEY
	PUBLIC	BYE
	PUBLIC  KEY_TAB_END
;	
	EXTERN COLD
	EXTERN RESTORE_BBC_AUDIO_IRQ

;
;BDOS	- Save the IX & IY registers & before performing a
;	  CP/M function call.
;
	EXTERN BDOS
	EXTERN PCSR
;
;	ASEG
	ORG	100H
;
;JUMP TABLE - BASIC makes calls to hardware-dependent
;features via this table:
;
	JP	INIT

PUTCSR:	JP	PCSR		;SET CURSOR POSN.
GETCSR:	JP	GCSR		;READ CURSOR POSN.
PUTIME:	JP	PTIME		;SET ELAPSED TIME
GETIME:	JP	GTIME		;READ ELAPSED TIME
GETKEY:	JP	INKEY		;READ KEY (TIME LIMIT)
BYE:	JP	REBOOT		;RETURN TO CP/M

CALSLT    EQU 	001CH
EXPTBL    EQU 	0FCC1H

;INIT	- MSX-DOS 2 siempre corre en Z80/R800 con DOS >= 2: salto directo a COLD
;
INIT:	JP	COLD

;
;REBOOT	- Switch off interrupts & return to CP/M
;
REBOOT:	
	CALL RESTORE_BBC_AUDIO_IRQ
	RST	0
;
;GTIME	- Read elapsed-time clock.
;  	  Outputs: DEHL = elapsed time (centiseconds)
; 	  Destroys: A,D,E,H,L,F
;
GTIME:	PUSH	BC
	CALL	TICKS
	LD	BC,(OFFLO)
	ADD	HL,BC
	EX	DE,HL
	LD	BC,(OFFHI)
	ADC	HL,BC
	EX	DE,HL
	POP	BC
	RET
;
;PTIME	- Load elapsed-time clock.
;   	  Inputs: DEHL = time to load (centiseconds)
; 	  Destroys: A,D,E,H,L,F
;
PTIME:	PUSH	BC
	PUSH	DE
	PUSH	HL
	CALL	TICKS
	LD	B,H
	LD	C,L
	POP	HL
	OR	A
	SBC	HL,BC
	LD	(OFFLO),HL
	LD	B,D
	LD	C,E
	POP	HL
	SBC	HL,BC
	LD	(OFFHI),HL
	POP	BC
	RET
;
; Get OS elapsed-time clock
;  Outputs: DEHL = time (centiseconds)
; Destroys: D,E,H,L,F
;
JIFFY   EQU 0FC9Eh

; Salida: DEHL = centisegundos aproximados (50 Hz: *2; 60 Hz: *5/3 aprox.)
; Destruye: AF, BC, DE, HL
TICKS:
    LD   HL, (JIFFY)    ; HL = ticks de 16 bits (50 Hz -> *2 centisegundos)
    ADD  HL, HL         ; HL * 2 (carry pasa a la parte alta)
    LD   DE, 0000h      ; D = 0, E = 0
    RL   E              ; E = bit 16 del resultado de 32 bits
    RET

;
;INKEY	- Sample keyboard with specified wait.
;   	  Inputs: HL = Time to wait (centiseconds)
;  	  Outputs: Carry reset indicates time-out.
;                  If carry set, A = character typed.
; 	  Destroys: A,D,E,H,L,F
;
INKEY:	PUSH	BC
	PUSH	HL
	CALL	TICKS
	POP	DE
	ADD	HL,DE
WAIT:	PUSH	HL
	LD	C,6
	LD	E,0FFH
	CALL	BDOS
	POP	HL
	OR	A
	SCF
	JR	NZ,INKEY1
	PUSH	HL
	CALL	TICKS
	POP	DE
	SBC	HL,DE
	EX	DE,HL
	JR	C,WAIT	
INKEY1:	POP	BC
	RET

;
;GCSR	- Return cursor coordinates (base 0, relativas a VDU 28 via EXTBIO).
;   	  Outputs:  DE = X coordinate (POS)
;                   HL = Y coordinate (VPOS)
;  	  Destroys: A,D,E,H,L,F (preserva BC, IX, IY)
;
GCSR:
	PUSH	BC
	PUSH	IX
	PUSH	IY
	LD	DE, 150*256 + 2	; D = ID 150 (BBC VDU), E = Fn 2 (VDU_GET_POS)
	LD	HL, 0FFFFH	; Centinela si GRX.LIB no está cargado o v < 2.6
	CALL	0FFCAH		; EXTBIO -> L = POS, H = VPOS (base 0)
	POP	IY
	POP	IX
	POP	BC
	LD	A, H
	INC	A		; ¿Siguió en FFh (sin respuesta del driver)?
	JR	Z, GCSR_BIOS
	LD	E, L		; DE = POS (columna relativa 0..79)
	LD	L, H		; HL = VPOS (fila relativa 0..25)
	JR	GCSR_ZHI
GCSR_BIOS:
	LD	HL, (0F3DCH)	; L = CSRY (1..24), H = CSRX (1..80)
	DEC	L		; L = VPOS (0..23)
	LD	E, H
	DEC	E		; E = POS (0..79)
GCSR_ZHI:
	LD	D, 0
	LD	H, 0
	RET

; Relleno exacto para conservar OFFLO en 01B8H y KEY_TAB_END en 01C8H (200 bytes exactos)
	DEFS	32

OFFLO:	DEFW	0		;TIME OFFSET LO
OFFHI:	DEFW	0		;TIME OFFSET HI
	DEFB	80		;WIDTH
	DEFB	1EH	;CURSOR UP
	DEFB	1FH	;CURSOR DOWN
	DEFB	0BH	;START OF LINE
	DEFB	0Eh	;END OF LINE
	DEFB	05H	;DELETE TO END OF LINE
	DEFB	08H		;BACKSPACE & DELETE
	DEFB	00H	;DEL TO START OF LINE
	DEFB	1DH	;CURSOR LEFT
	DEFB	1CH ;CURSOR RIGHT
	DEFB	7FH	;DELETE CHARACTER
	DEFB	12h	;INS/OVR TOGGLE

KEY_TAB_END:	DEFS 	0
