; =============================================================================
; NET.ASM - Soporte TCP/IP UNAPI (InterNestor Lite 2.0 / GR8NET / MSXPi)
;           para BBC BASIC (Z80) bajo MSX-DOS 2 / Nextor
;
; UBICACION OBLIGATORIA: Pagina 0 (0100h-3FFFh), enlazado junto a msx.asm.
; Todos los buffers de red residen aqui para permanecer visibles cuando el
; RAM Helper de UNAPI (Pagina 3) conmuta la Pagina 1 hacia INL 2.0.
;
; Compilador objetivo: z88dk-z80asm
; =============================================================================

	PUBLIC	NET_OPEN
	PUBLIC	NET_BGET
	PUBLIC	NET_BPUT
	PUBLIC	NET_SHUT
	PUBLIC	NET_STAT
	PUBLIC	NET_DBG_STEP
	PUBLIC	NET_DBG_ERR

	EXTERN	LTRAP

; --- Constantes del sistema MSX / UNAPI ---
EXTBIO		EQU	0FFCAH		; Hook Extended BIOS
UNAPI_ARG	EQU	0F847H		; Buffer ARG en Pagina 3 para nombre spec
UNAPI_DEV	EQU	22H		; Device ID UNAPI en EXTBIO (D=22h, E=22h)

; --- Funciones TCP/IP UNAPI 1.0 (valor en registro A) ---
TCPIP_DNS_Q	EQU	6		; Iniciar consulta DNS (HL=host, B=flags)
TCPIP_DNS_S	EQU	7		; Estado consulta DNS (B=flags -> B=st, HL:DE=IP)
TCPIP_TCP_OPEN	EQU	13		; Abrir TCP (HL=params -> B=conn)
TCPIP_TCP_CLOSE	EQU	14		; Cerrar TCP (B=conn)
TCPIP_TCP_ABORT	EQU	15		; Abortar TCP (B=conn)
TCPIP_TCP_STATE	EQU	16		; Estado TCP (B=conn, HL=0 -> B=st, HL=rx_avail)
TCPIP_TCP_SEND	EQU	17		; Enviar TCP (B=conn, DE=buf, HL=len, C=flags)
TCPIP_TCP_RCV	EQU	18		; Recibir TCP (B=conn, DE=buf, HL=max -> BC=read)
TCPIP_WAIT	EQU	29		; Polling / mantenimiento de pila TCP/IP

; --- Codigos de error y estado TCP/IP UNAPI ---
ERR_OK		EQU	0
ERR_BUFFER	EQU	11		; Buffer de envio lleno (reintentar)
TCP_ST_CLOSED	EQU	0
TCP_ST_SYNSENT	EQU	2
TCP_ST_SYNRCVD	EQU	3
TCP_ST_ESTAB	EQU	4
TCP_ST_CLSWAIT	EQU	7

; --- Configuracion de sockets virtuales (ajustable segun TPA en Pagina 0) ---
NET_MAX_SOCK	EQU	2		; Numero maximo de sockets simultaneos (1..4)
NET_RX_SIZE	EQU	128		; Bytes de buffer RX por socket
NET_TX_SIZE	EQU	64		; Bytes de buffer TX por socket
NET_SLOT_SZ	EQU	4		; Tamano de entrada en NET_SOCK_TBL

CR		EQU	0DH
LF		EQU	0AH

; =============================================================================
; NET_CALL_UNAPI:
; Invoca una funcion TCP/IP UNAPI a traves del RAM Helper en Pagina 3.
; Preserva IX, IY y registros sombra (AF', BC', DE', HL') de BBC BASIC.
;   Inputs:  A = numero de funcion UNAPI
;            BC, DE, HL = parametros de la funcion UNAPI
;   Outputs: A, BC, DE, HL, F = devueltos por la implementacion UNAPI
; =============================================================================
NET_CALL_UNAPI:
	PUSH	IX
	PUSH	IY
	EX	AF,AF'
	PUSH	AF
	EX	AF,AF'
	EXX
	PUSH	BC
	PUSH	DE
	PUSH	HL
	EXX

	LD	IX,(NET_UNAPI_ADDR)	; Punto de entrada de la implementacion
	LD	IY,(NET_UNAPI_SEG)	; IYl = segmento, IYh = slot
	CALL	NET_JP_HELPER		; Salta al RAM Helper (Pagina 3) o directo

	EXX
	POP	HL
	POP	DE
	POP	BC
	EXX
	EX	AF,AF'
	POP	AF
	EX	AF,AF'
	POP	IY
	POP	IX
	RET

NET_JP_HELPER:
	JP	0000H			; Parcheado por NET_INIT_UNAPI

; =============================================================================
; NET_INIT_UNAPI:
; Detecta la primera implementacion TCP/IP UNAPI y el RAM Helper (una sola vez).
;   Outputs: Carry = 0 si TCP/IP UNAPI listo, Carry = 1 si no detectado
; =============================================================================
NET_INIT_UNAPI:
	LD	A,(NET_UNAPI_RDY)
	OR	A
	RET	NZ			; Ya inicializado (OR A deja Carry = 0)

	PUSH	IX
	PUSH	IY
	EX	AF,AF'
	PUSH	AF
	EX	AF,AF'
	EXX
	PUSH	BC
	PUSH	DE
	PUSH	HL
	EXX

	; 1. Copiar "TCP/IP\0" en ARG (0F847h)
	LD	HL,@UNAPI_SPEC
	LD	DE,UNAPI_ARG
	LD	BC,7
	LDIR

	; 2. Contar implementaciones TCP/IP disponibles (D=22h, E=22h, A=0, B=0)
	XOR	A
	LD	B,A
	LD	D,UNAPI_DEV
	LD	E,UNAPI_DEV
	CALL	EXTBIO
	LD	A,B
	OR	A
	JR	Z,@NI_FAIL		; B = 0 -> ninguna implementacion TCP/IP

	; 3. Obtener slot (A), segmento (B) y punto de entrada (HL) de impl #1
	LD	A,1
	LD	D,UNAPI_DEV
	LD	E,UNAPI_DEV
	CALL	EXTBIO
	LD	(NET_UNAPI_SLOT),A
	LD	A,B
	LD	(NET_UNAPI_SEG),A
	LD	(NET_UNAPI_ADDR),HL

; 4. Si punto de entrada >= C000h (Pagina 3), no requiere RAM Helper
	LD	A,H
	CP	0C0H
	JR	NC,@NI_PATCH

	; 4b. Si segmento == FFh (ROM), usar CALSLT (001Ch) directamente
	LD	A,(NET_UNAPI_SEG)
	CP	0FFH
	JR	NZ,@NI_RAMH
	LD	HL,001CH		; CALSLT (usa IYh=slot, IX=addr)
	JR	@NI_PATCH

	; 5. Obtener tabla de saltos del RAM Helper en Pagina 3 (A=FFh, HL=0)
@NI_RAMH:
	LD	A,0FFH
	LD	HL,0
	LD	D,UNAPI_DEV
	LD	E,UNAPI_DEV
	CALL	EXTBIO
	LD	A,H
	OR	L
	JR	Z,@NI_FAIL		; Sin RAM Helper disponible

@NI_PATCH:
	LD	(NET_JP_HELPER+1),HL	; Parchear salto en NET_JP_HELPER
	LD	A,1
	LD	(NET_UNAPI_RDY),A
	OR	A			; Carry = 0 (OK)
	JR	@NI_EXIT

@NI_FAIL:
	SCF				; Carry = 1 (error)

@NI_EXIT:
	EXX
	POP	HL
	POP	DE
	POP	BC
	EXX
	EX	AF,AF'
	POP	AF
	EX	AF,AF'
	POP	IY
	POP	IX
	RET

@UNAPI_SPEC:
	DEFM	"TCP/IP"
	DEFB	0

; =============================================================================
; NET_OPEN:
; Intercepta nombres "TCP:host:puerto" en OSOPEN (cmos.asm).
;   Inputs:  HL = puntero al nombre de archivo (terminado en CR)
;   Outputs:
;     - Carry = 0: NO es una ruta "TCP:" (HL restaurado -> seguir a disco)
;     - Carry = 1, A != 0 (NZ): abierto OK, B = 80h | slot_idx (handle virtual)
;     - Carry = 1, A == 0 (Z):  era "TCP:" pero fallo la conexion
; =============================================================================
NET_OPEN:
	PUSH	HL
	; Saltar espacios iniciales y comilla opcional
@NO_SKP:
	LD	A,(HL)
	CP	' '
	JR	NZ,@NO_CHK_Q
	INC	HL
	JR	@NO_SKP
@NO_CHK_Q:
	CP	'"'
	JR	NZ,@NO_CHK_PFX
	INC	HL

	; Comprobar prefijo "TCP:" (insensible a mayusculas)
@NO_CHK_PFX:
	LD	A,(HL)
	CALL	NET_UPP
	CP	'T'
	JP	NZ,@NO_NOT_NET
	INC	HL
	LD	A,(HL)
	CALL	NET_UPP
	CP	'C'
	JP	NZ,@NO_NOT_NET
	INC	HL
	LD	A,(HL)
	CALL	NET_UPP
	CP	'P'
	JP	NZ,@NO_NOT_NET
	INC	HL
	LD	A,(HL)
	CP	':'
	JP	NZ,@NO_NOT_NET
	INC	HL			; HL apunta ahora al inicio de "host:puerto"

	; Confirmado: es protocolo TCP: -> descartar HL original de la pila
	POP	AF

	; Limpiar diagnostico previo
	XOR	A
	LD	(NET_DBG_STEP),A
	LD	(NET_DBG_ERR),A

	; 1. Inicializar TCP/IP UNAPI
	PUSH	HL
	CALL	NET_INIT_UNAPI
	POP	HL
	JP	C,@NO_FAIL_1

	; 2. Buscar slot libre en NET_SOCK_TBL
	; 2. Buscar slot libre en NET_SOCK_TBL
	PUSH	HL
	CALL	NET_ALLOC_SLOT		; Devuelve A = slot_idx (0..N-1), Carry si lleno
	POP	HL
	JP	C,@NO_FAIL_2
	LD	(NET_CUR_SLOT),A
	; 3. Extraer hostname en NET_HOSTBUF (hasta ':', CR, espacio o '"')
	LD	DE,NET_HOSTBUF
	LD	B,0
@NO_CPY_HOST:
	LD	A,(HL)
	CP	':'
	JR	Z,@NO_HOST_END
	CP	CR
	JP	Z,@NO_FAIL_3		; Falta ":puerto"
	CP	'"'
	JP	Z,@NO_FAIL_3
	CP	' '
	JP	Z,@NO_FAIL_3
	LD	(DE),A
	INC	DE
	INC	HL
	INC	B
	LD	A,B
	CP	63
	JR	C,@NO_CPY_HOST
	JP	@NO_FAIL_3		; Hostname demasiado largo

@NO_HOST_END:
	XOR	A
	LD	(DE),A			; Terminador ASCIIZ
	LD	A,B
	OR	A
	JP	Z,@NO_FAIL_3		; Hostname vacio
	INC	HL			; Saltar ':'

	; 4. Parsear puerto decimal (1..65535) en DE
	LD	DE,0
	LD	B,0			; B = digitos leidos
@NO_PORT_LP:
	LD	A,(HL)
	CP	'0'
	JR	C,@NO_PORT_END
	CP	'9'+1
	JR	NC,@NO_PORT_END
	SUB	'0'
	PUSH	HL
	; DE = DE * 10 + A
	LD	H,D
	LD	L,E
	ADD	HL,HL			; *2
	ADD	HL,HL			; *4
	ADD	HL,DE			; *5
	ADD	HL,HL			; *10
	LD	E,A
	LD	D,0
	ADD	HL,DE
	EX	DE,HL
	POP	HL
	INC	HL
	INC	B
	JR	@NO_PORT_LP

@NO_PORT_END:
	LD	A,B
	OR	A
	JP	Z,@NO_FAIL_3		; Sin digitos de puerto
	LD	A,D
	OR	E
	JP	Z,@NO_FAIL_3		; Puerto 0 invalido
	LD	(NET_PAR+4),DE		; Guardar puerto remoto en bloque TCP_OPEN

	; 5. Resolver DNS: TCPIP_DNS_Q (HL=NET_HOSTBUF, B=0)
	LD	HL,NET_HOSTBUF
	LD	B,0
	LD	A,TCPIP_DNS_Q
	CALL	NET_CALL_UNAPI
	OR	A
	JP	NZ,@NO_FAIL_4

	; Esperar resultado con TCPIP_DNS_S (B=0)
@NO_DNS_WAIT:
	CALL	LTRAP			; Permite abortar con ESC
	LD	A,TCPIP_WAIT
	CALL	NET_CALL_UNAPI
	LD	B,0
	LD	A,TCPIP_DNS_S
	CALL	NET_CALL_UNAPI
	OR	A
	JP	NZ,@NO_FAIL_5		; Error DNS (A = codigo error)
	LD	A,B
	CP	1			; 1 = consulta en curso
	JR	Z,@NO_DNS_WAIT
	CP	2			; 2 = resuelto OK (IP en L.H.E.D)
	JP	NZ,@NO_FAIL_5		; Estado distinto de 2 (A = estado B)

	; 6. Rellenar bloque de parametros TCP_OPEN (11 bytes en NET_PAR)
	LD	(NET_PAR+0),HL		; IP octetos 1 y 2 (L, H)
	LD	(NET_PAR+2),DE		; IP octetos 3 y 4 (E, D)
	; NET_PAR+4..5 ya contiene el puerto remoto
	LD	HL,0FFFFH		; Puerto local efimero (automatico UNAPI)
	LD	(NET_PAR+6),HL
	LD	HL,0			; Timeout por defecto
	LD	(NET_PAR+8),HL
	XOR	A			; Flags = 0 (conexion activa)
	LD	(NET_PAR+10),A

	; 7. Abrir conexion TCP: TCPIP_TCP_OPEN (HL=NET_PAR)
	LD	HL,NET_PAR
	LD	A,TCPIP_TCP_OPEN
	CALL	NET_CALL_UNAPI
	OR	A
	JP	NZ,@NO_FAIL_6
	LD	A,B			; B = conn_id UNAPI
	LD	(NET_TMP_CONN),A

	; 8. Esperar hasta estado ESTABLISHED (4)
@NO_CONN_WAIT:
	CALL	LTRAP			; Permite abortar con ESC
	LD	A,TCPIP_WAIT
	CALL	NET_CALL_UNAPI
	LD	A,(NET_TMP_CONN)
	LD	B,A
	LD	HL,0
	LD	A,TCPIP_TCP_STATE
	CALL	NET_CALL_UNAPI
	OR	A
	JR	NZ,@NO_CONN_ABORT
	LD	A,B
	CP	TCP_ST_ESTAB
	JR	Z,@NO_CONN_OK
	CP	TCP_ST_SYNSENT
	JR	Z,@NO_CONN_WAIT
	CP	TCP_ST_SYNRCVD
	JR	Z,@NO_CONN_WAIT

@NO_CONN_ABORT:
	PUSH	AF			; Guardar codigo de error o estado TCP
	LD	A,(NET_TMP_CONN)
	LD	B,A
	LD	A,TCPIP_TCP_ABORT
	CALL	NET_CALL_UNAPI
	POP	AF
	JP	@NO_FAIL_7

@NO_CONN_OK:
	; 9. Registrar conn_id y limpiar punteros RX/TX en NET_SOCK_TBL[slot]
	LD	A,(NET_CUR_SLOT)
	CALL	NET_SLOT_PTR		; HL = entrada en NET_SOCK_TBL
	LD	A,(NET_TMP_CONN)
	LD	(HL),A			; +0: conn_id
	INC	HL
	XOR	A
	LD	(HL),A			; +1: rx_pos = 0
	INC	HL
	LD	(HL),A			; +2: rx_len = 0
	INC	HL
	LD	(HL),A			; +3: tx_len = 0

	; Devolver B = 80h | slot_idx, A != 0 (NZ), Carry = 1
	LD	A,(NET_CUR_SLOT)
	OR	80H
	LD	B,A
	SCF
	RET

@NO_NOT_NET:
	POP	HL			; Restaurar HL original
	OR	A			; Carry = 0 (no es TCP:)
	RET

@NO_FAIL_1:
	LD	B,1			; 1 = Fallo NET_INIT_UNAPI
	JR	@NO_FAIL_ST
@NO_FAIL_2:
	LD	B,2			; 2 = Sin slots libres
	JR	@NO_FAIL_ST
@NO_FAIL_3:
	LD	B,3			; 3 = Error de sintaxis (host o :puerto)
	JR	@NO_FAIL_ST
@NO_FAIL_4:
	LD	B,4			; 4 = Error TCPIP_DNS_Q (A = codigo error)
	JR	@NO_FAIL_ST
@NO_FAIL_5:
	LD	B,5			; 5 = Error TCPIP_DNS_S (A = err/estado)
	JR	@NO_FAIL_ST
@NO_FAIL_6:
	LD	B,6			; 6 = Error TCPIP_TCP_OPEN (A = codigo error)
	JR	@NO_FAIL_ST
@NO_FAIL_7:
	LD	B,7			; 7 = Abortado en TCPIP_TCP_STATE (A = err/estado)
@NO_FAIL_ST:
	LD	(NET_DBG_ERR),A
	LD	A,B
	LD	(NET_DBG_STEP),A
	XOR	A			; A = 0 (Z)
	SCF				; Carry = 1 (era TCP:, fallo)
	RET

; =============================================================================
; NET_BGET:
; Leer 1 byte desde un socket TCP (con buffer RX local de NET_RX_SIZE bytes).
;   Inputs:  B = handle virtual (80h | slot_idx)
;   Outputs: A = byte leido (0 si EOF), Carry = 0 OK / Carry = 1 EOF
; =============================================================================
NET_BGET:
	LD	A,B
	AND	7FH
	LD	(NET_CUR_SLOT),A
	CALL	NET_SLOT_PTR		; HL = &slot
	LD	A,(HL)
	OR	A
	JP	Z,@NBG_EOF		; Slot cerrado

	; Comprobar si quedan bytes en el buffer RX local
	INC	HL
	LD	E,(HL)			; E = rx_pos
	INC	HL
	LD	D,(HL)			; D = rx_len
	LD	A,E
	CP	D
	JR	C,@NBG_FROM_BUF		; rx_pos < rx_len -> devolver directo

	; Buffer local vacio -> pedir bloque a UNAPI (bloqueante con ESC)
@NBG_POLL:
	CALL	LTRAP
	LD	A,TCPIP_WAIT
	CALL	NET_CALL_UNAPI

	LD	A,(NET_CUR_SLOT)
	CALL	NET_SLOT_PTR
	LD	B,(HL)			; B = conn_id
	LD	A,(NET_CUR_SLOT)
	CALL	NET_RXBUF_PTR		; DE = rx_buf del slot
	LD	HL,NET_RX_SIZE
	LD	A,TCPIP_TCP_RCV
	CALL	NET_CALL_UNAPI
	OR	A
	JR	NZ,@NBG_EOF_RCV		; Error en TCPIP_TCP_RCV (A = err)

	; BC = bytes recibidos
	LD	A,B
	OR	C
	JR	NZ,@NBG_GOT_DATA

	; 0 bytes recibidos -> consultar si el socket sigue abierto
	LD	A,(NET_CUR_SLOT)
	CALL	NET_SLOT_PTR
	LD	B,(HL)			; B = conn_id
	LD	HL,0
	LD	A,TCPIP_TCP_STATE
	CALL	NET_CALL_UNAPI
	OR	A
	JR	NZ,@NBG_EOF_ST		; Error en TCPIP_TCP_STATE (A = err)
	LD	A,H
	OR	L
	JR	NZ,@NBG_POLL		; Hay datos recien llegados
	LD	A,B
	CP	TCP_ST_ESTAB
	JR	Z,@NBG_POLL		; Sigue conectado -> seguir esperando
	CP	TCP_ST_SYNSENT
	JR	Z,@NBG_POLL
	CP	TCP_ST_SYNRCVD
	JR	Z,@NBG_POLL
	JR	@NBG_EOF_ST		; Cerrado (A = estado B)

@NBG_GOT_DATA:
	; Actualizar rx_pos = 0, rx_len = C
	LD	A,(NET_CUR_SLOT)
	CALL	NET_SLOT_PTR
	INC	HL
	LD	(HL),0			; rx_pos = 0
	INC	HL
	LD	(HL),C			; rx_len = C

@NBG_FROM_BUF:
	; Leer rx_pos actual, incrementarlo y devolver rx_buf[rx_pos]
	LD	A,(NET_CUR_SLOT)
	CALL	NET_SLOT_PTR
	INC	HL
	LD	C,(HL)			; C = rx_pos actual
	INC	(HL)			; rx_pos++

	LD	A,(NET_CUR_SLOT)
	CALL	NET_RXBUF_PTR		; DE = base rx_buf (preserva C)
	LD	L,C
	LD	H,0
	ADD	HL,DE			; HL = &rx_buf[old_pos]
	LD	A,(HL)
	OR	A			; Carry = 0 (byte valido)
	RET

@NBG_EOF_RCV:
	LD	(NET_DBG_ERR),A
	LD	A,8			; 8 = fallo en TCPIP_TCP_RCV
	LD	(NET_DBG_STEP),A
	JR	@NBG_EOF

@NBG_EOF_ST:
	LD	(NET_DBG_ERR),A
	LD	A,9			; 9 = cerrado/error en TCPIP_TCP_STATE
	LD	(NET_DBG_STEP),A

@NBG_EOF:
	XOR	A
	SCF				; Carry = 1 (EOF)
	RET
; =============================================================================
NET_BPUT:
	LD	(NET_TMP_BYTE),A
	LD	A,B
	AND	7FH
	LD	(NET_CUR_SLOT),A

	; Obtener puntero a tx_len y comprobar espacio
	CALL	NET_SLOT_PTR
	LD	A,(HL)
	OR	A
	RET	Z			; Slot cerrado
	INC	HL
	INC	HL
	INC	HL			; HL = &tx_len
	LD	C,(HL)			; C = tx_len actual
	INC	(HL)			; tx_len++

	; Guardar byte en tx_buf[C]
	LD	A,(NET_CUR_SLOT)
	CALL	NET_TXBUF_PTR		; DE = base tx_buf
	LD	L,C
	LD	H,0
	ADD	HL,DE
	LD	A,(NET_TMP_BYTE)
	LD	(HL),A

	; Hacer flush si el byte es CR/LF o si el buffer alcanzo NET_TX_SIZE
	CP	CR
	JR	Z,@NBP_FLUSH
	CP	LF
	JR	Z,@NBP_FLUSH
	LD	A,C
	INC	A
	CP	NET_TX_SIZE
	JR	C,@NBP_OK

@NBP_FLUSH:
	CALL	NET_FLUSH_TX
@NBP_OK:
	XOR	A
	RET

; =============================================================================
; NET_SHUT:
; Vaciar buffer TX, cerrar conexion TCP y liberar slot.
;   Inputs: B = handle virtual (80h | slot_idx)
; =============================================================================
NET_SHUT:
	LD	A,B
	AND	7FH
	LD	(NET_CUR_SLOT),A
	CALL	NET_SLOT_PTR
	LD	A,(HL)
	OR	A
	RET	Z			; Ya estaba libre

	CALL	NET_FLUSH_TX

	LD	A,(NET_CUR_SLOT)
	CALL	NET_SLOT_PTR
	LD	B,(HL)			; B = conn_id
	LD	(HL),0			; Liberar slot
	LD	A,TCPIP_TCP_CLOSE
	CALL	NET_CALL_UNAPI
	RET

; =============================================================================
; NET_STAT:
; Comprobar EOF# para un socket TCP.
;   Inputs:  B = handle virtual (80h | slot_idx)
;   Outputs: A = 0 (Z) si EOF/cerrado, A = 1 (NZ) si quedan datos o abierto
; =============================================================================
NET_STAT:
	LD	A,B
	AND	7FH
	LD	(NET_CUR_SLOT),A
	CALL	NET_SLOT_PTR
	LD	A,(HL)
	OR	A
	JR	Z,@NST_EOF		; Slot libre -> EOF

	; 1. Si quedan bytes en rx_buf local -> NO es EOF
	INC	HL
	LD	E,(HL)			; rx_pos
	INC	HL
	LD	A,E
	CP	(HL)			; rx_pos < rx_len?
	JR	C,@NST_NOT_EOF

	; 2. Consultar estado real en UNAPI
	LD	A,TCPIP_WAIT
	CALL	NET_CALL_UNAPI
	LD	A,(NET_CUR_SLOT)
	CALL	NET_SLOT_PTR
	LD	B,(HL)			; B = conn_id
	LD	HL,0
	LD	A,TCPIP_TCP_STATE
	CALL	NET_CALL_UNAPI
	OR	A
	JR	NZ,@NST_EOF		; Error / cerrada -> EOF
	LD	A,H
	OR	L
	JR	NZ,@NST_NOT_EOF		; Hay bytes pendientes de leer en UNAPI
	LD	A,B
	CP	TCP_ST_ESTAB
	JR	Z,@NST_NOT_EOF
	CP	TCP_ST_SYNSENT
	JR	Z,@NST_NOT_EOF
	CP	TCP_ST_SYNRCVD
	JR	Z,@NST_NOT_EOF

@NST_EOF:
	XOR	A			; A = 0, Z = 1 (EOF)
	RET

@NST_NOT_EOF:
	LD	A,1
	OR	A			; A = 1, NZ (no es EOF)
	RET

; =============================================================================
; RUTINAS AUXILIARES INTERNAS
; =============================================================================

; NET_FLUSH_TX: Envia los bytes pendientes de tx_buf del slot NET_CUR_SLOT
NET_FLUSH_TX:
	LD	A,(NET_CUR_SLOT)
	CALL	NET_SLOT_PTR
	LD	A,(HL)
	OR	A
	RET	Z			; Slot cerrado
	LD	(NET_TMP_CONN),A
	INC	HL
	INC	HL
	INC	HL
	LD	A,(HL)			; tx_len
	OR	A
	RET	Z			; Nada que enviar
	LD	(NET_TMP_LEN),A
	LD	(HL),0			; Reset tx_len = 0

@NFT_RETRY:
	CALL	LTRAP
	LD	A,TCPIP_WAIT
	CALL	NET_CALL_UNAPI
	LD	A,(NET_CUR_SLOT)
	CALL	NET_TXBUF_PTR		; DE = tx_buf
	LD	A,(NET_TMP_LEN)
	LD	L,A
	LD	H,0			; HL = longitud
	LD	A,(NET_TMP_CONN)
	LD	B,A			; B = conn_id
	LD	C,1			; C = 1 (PUSH flag)
	LD	A,TCPIP_TCP_SEND
	CALL	NET_CALL_UNAPI
	CP	ERR_BUFFER
	JR	Z,@NFT_RETRY		; Buffer lleno -> reintentar
	OR	A
	RET	Z			; Enviado OK (A = 0)
	LD	(NET_DBG_ERR),A		; Guardar codigo de error de TCP_SEND
	LD	A,10			; 10 = fallo en TCPIP_TCP_SEND
	LD	(NET_DBG_STEP),A
	RET

; NET_ALLOC_SLOT: Busca un slot libre (conn_id == 0)
;   Outputs: A = slot_idx, Carry = 0 si OK / Carry = 1 si lleno
NET_ALLOC_SLOT:
	LD	HL,NET_SOCK_TBL
	LD	B,0
@NAS_LP:
	LD	A,(HL)
	OR	A
	JR	Z,@NAS_OK
	LD	DE,NET_SLOT_SZ
	ADD	HL,DE
	INC	B
	LD	A,B
	CP	NET_MAX_SOCK
	JR	C,@NAS_LP
	SCF
	RET
@NAS_OK:
	LD	A,B
	OR	A			; Carry = 0
	RET

; NET_SLOT_PTR: A = slot_idx -> HL = &NET_SOCK_TBL[A]
NET_SLOT_PTR:
	ADD	A,A			; *2
	ADD	A,A			; *4 (NET_SLOT_SZ)
	LD	E,A
	LD	D,0
	LD	HL,NET_SOCK_TBL
	ADD	HL,DE
	RET

; NET_RXBUF_PTR: A = slot_idx -> DE = &NET_RX_POOL[A * NET_RX_SIZE]
NET_RXBUF_PTR:
	LD	L,A
	LD	H,0
	; * 128 (NET_RX_SIZE) = << 7
	ADD	HL,HL
	ADD	HL,HL
	ADD	HL,HL
	ADD	HL,HL
	ADD	HL,HL
	ADD	HL,HL
	ADD	HL,HL
	LD	DE,NET_RX_POOL
	ADD	HL,DE
	EX	DE,HL
	RET

; NET_TXBUF_PTR: A = slot_idx -> DE = &NET_TX_POOL[A * NET_TX_SIZE]
NET_TXBUF_PTR:
	LD	L,A
	LD	H,0
	; * 64 (NET_TX_SIZE) = << 6
	ADD	HL,HL
	ADD	HL,HL
	ADD	HL,HL
	ADD	HL,HL
	ADD	HL,HL
	ADD	HL,HL
	LD	DE,NET_TX_POOL
	ADD	HL,DE
	EX	DE,HL
	RET

; NET_UPP: Convierte a..z en A..Z
NET_UPP:
	CP	'a'
	RET	C
	CP	'z'+1
	RET	NC
	AND	5FH
	RET

; =============================================================================
; VARIABLES Y BUFFERS EN PAGINA 0 (siempre visibles al conmutar Pagina 1)
; =============================================================================
NET_UNAPI_RDY:	DEFB	0		; 1 = UNAPI inicializado
NET_UNAPI_SEG:	DEFB	0		; Byte bajo para LD IY,(NET_UNAPI_SEG) -> IYl
NET_UNAPI_SLOT:	DEFB	0		; Byte alto para LD IY,(NET_UNAPI_SEG) -> IYh
NET_UNAPI_ADDR:	DEFW	0		; Direccion de entrada implementacion UNAPI

NET_CUR_SLOT:	DEFB	0
NET_TMP_CONN:	DEFB	0
NET_TMP_BYTE:	DEFB	0
NET_TMP_LEN:	DEFB	0
NET_DBG_STEP:	DEFB	0		; Ultimo paso con error (1..7)
NET_DBG_ERR:	DEFB	0		; Codigo de error A o estado B devuelto

NET_PAR:	DEFS	12		; Bloque parametros TCPIP_TCP_OPEN (11 bytes)
NET_HOSTBUF:	DEFS	64		; Hostname ASCIIZ para TCPIP_DNS_Q

NET_SOCK_TBL:	DEFS	NET_MAX_SOCK * NET_SLOT_SZ
NET_RX_POOL:	DEFS	NET_MAX_SOCK * NET_RX_SIZE
NET_TX_POOL:	DEFS	NET_MAX_SOCK * NET_TX_SIZE