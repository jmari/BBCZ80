; =============================================================================
; NET.ASM - Soporte TCP/IP y UDP UNAPI (INL 2.0 / GR8NET / MSXPi / ROM)
;           para BBC BASIC (Z80) bajo MSX-DOS 2 / Nextor
;
; UBICACION OBLIGATORIA: Pagina 0 (0100h-3FFFh), enlazado junto a msx.asm.
; Todos los buffers de red residen aqui para permanecer visibles cuando el
; RAM Helper o CALSLT conmuta la Pagina 1 hacia la pila TCP/IP UNAPI.
;
; Compilador objetivo: z88dk-z80asm
; =============================================================================

	PUBLIC	NET_OPEN
	PUBLIC	NET_BGET
	PUBLIC	NET_BPUT
	PUBLIC	NET_SHUT
	PUBLIC	NET_STAT
	PUBLIC	NET_EXT

	EXTERN	LTRAP

; --- Constantes del sistema MSX / UNAPI ---
EXTBIO		EQU	0FFCAH		; Hook Extended BIOS
UNAPI_ARG	EQU	0F847H		; Buffer ARG en Pagina 3 para nombre spec
UNAPI_DEV	EQU	22H		; Device ID UNAPI en EXTBIO (D=22h, E=22h)
NEWKEY_ROW7	EQU	0FBECH		; Fila 7 teclado MSX en Pagina 3 (bit 2 = ESC)

; --- Funciones TCP/IP UNAPI 1.0 (valor en registro A) ---
TCPIP_DNS_Q	EQU	6		; Iniciar consulta DNS (HL=host, B=flags)
TCPIP_DNS_S	EQU	7		; Estado consulta DNS (B=flags -> B=st, HL:DE=IP)
TCPIP_UDP_OPEN	EQU	8		; Abrir UDP (HL=puerto local, B=flags -> B=conn)
TCPIP_UDP_CLOSE	EQU	9		; Cerrar UDP (B=conn)
TCPIP_UDP_STATE	EQU	10		; Estado UDP (B=conn -> B=dgrams, HL=port, DE=sz)
TCPIP_UDP_SEND	EQU	11		; Enviar UDP (B=conn, HL=buf, DE=params8)
TCPIP_UDP_RCV	EQU	12		; Recibir UDP (B=conn, HL=buf, DE=max -> BC=read)
TCPIP_TCP_OPEN	EQU	13		; Abrir TCP (HL=params -> B=conn)
TCPIP_TCP_CLOSE	EQU	14		; Cerrar TCP (B=conn)
TCPIP_TCP_ABORT	EQU	15		; Abortar TCP (B=conn)
TCPIP_TCP_STATE	EQU	16		; Estado TCP (B=conn, HL=0 -> B=st, HL=rx_avail)
TCPIP_TCP_SEND	EQU	17		; Enviar TCP (B=conn, DE=buf, HL=len, C=flags)
TCPIP_TCP_RCV	EQU	18		; Recibir TCP (B=conn, DE=buf, HL=max -> BC=read)
TCPIP_WAIT	EQU	29		; Polling / espera 1 tick (1/50 o 1/60 s)

; --- Codigos de error y estado TCP/IP UNAPI 1.0 ---
ERR_OK		EQU	0
ERR_NO_DATA	EQU	3		; Sin datagramas pendientes
ERR_BUFFER	EQU	13		; Buffer de envio lleno (reintentar)
TCP_ST_CLOSED	EQU	0
TCP_ST_SYNSENT	EQU	2
TCP_ST_SYNRCVD	EQU	3
TCP_ST_ESTAB	EQU	4
TCP_ST_CLSWAIT	EQU	7

; --- Protocolos internos ---
PROTO_FREE	EQU	0
PROTO_TCP	EQU	1
PROTO_UDP	EQU	2

; --- Configuracion de sockets virtuales ---
; Estructura de cada slot (16 bytes):
;   +0:     conn_id
;   +1:     rx_pos
;   +2:     rx_len
;   +3:     tx_len
;   +4:     proto (0 = libre, 1 = TCP, 2 = UDP)
;   +5..+8: IP remota (4 bytes)          \
;   +9..+10: Puerto remoto (2 bytes)      > Bloque de 8 bytes para TCPIP_UDP_SEND
;   +11..+12: Longitud TX UDP (2 bytes)  /
;   +13..+15: Reservado (alineacion a 16 bytes)
NET_MAX_SOCK	EQU	2		; Numero maximo de sockets simultaneos (1..4)
NET_RX_SIZE	EQU	128		; Bytes de buffer RX por socket
NET_TX_SIZE	EQU	64		; Bytes de buffer TX por socket
NET_SLOT_SZ	EQU	16		; Tamano de entrada en NET_SOCK_TBL
NET_UDP_TICKS	EQU	100		; Timeout RX UDP (~2 segundos a 50/60 Hz)

CR		EQU	0DH
LF		EQU	0AH

; =============================================================================
; NET_CALL_UNAPI:
; Invoca una funcion TCP/IP UNAPI via RAM Helper, CALSLT (ROM) o salto directo.
; Preserva IX, IY y registros sombra (AF', BC', DE', HL') de BBC BASIC.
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
	CALL	NET_JP_HELPER		; Salta al RAM Helper, CALSLT o directo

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
; Detecta la primera implementacion TCP/IP UNAPI y su puente (una sola vez).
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

	; 4. Si punto de entrada >= C000h (Pagina 3), no requiere puente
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
; Intercepta nombres "TCP:host:puerto" y "UDP:host:puerto" en OSOPEN.
;   Inputs:  HL = puntero al nombre de archivo (terminado en CR)
;   Outputs:
;     - Carry = 0: NO es una ruta de red (HL restaurado -> seguir a disco)
;     - Carry = 1, A != 0 (NZ): abierto OK, B = 80h | slot_idx (handle virtual)
;     - Carry = 1, A == 0 (Z):  era TCP:/UDP: pero fallo la apertura
; =============================================================================
NET_OPEN:
	PUSH	HL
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

@NO_CHK_PFX:
	LD	A,(HL)
	CALL	NET_UPP
	CP	'T'
	JR	Z,@NO_CHK_TCP
	CP	'U'
	JR	Z,@NO_CHK_UDP
	JP	@NO_NOT_NET

@NO_CHK_TCP:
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
	LD	A,PROTO_TCP
	JR	@NO_PFX_OK

@NO_CHK_UDP:
	INC	HL
	LD	A,(HL)
	CALL	NET_UPP
	CP	'D'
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
	LD	A,PROTO_UDP

@NO_PFX_OK:
	LD	(NET_TMP_PROTO),A
	INC	HL			; HL apunta ahora al inicio de "host:puerto"

	; Confirmado: es protocolo de red -> descartar HL original de la pila
	POP	AF

	; Reiniciar codigos de diagnostico
	LD	A,0FFH
	LD	(NET_DBG_OPEN),A
	LD	(NET_DBG_TX),A
	LD	(NET_DBG_RX),A

	; 1. Inicializar TCP/IP UNAPI
	PUSH	HL
	CALL	NET_INIT_UNAPI
	POP	HL
	JP	C,@NO_FAIL

	; 2. Buscar slot libre en NET_SOCK_TBL
	PUSH	HL
	CALL	NET_ALLOC_SLOT		; Devuelve A = slot_idx (0..N-1), Carry si lleno
	POP	HL
	JP	C,@NO_FAIL
	LD	(NET_CUR_SLOT),A

	; 3. Extraer hostname en NET_HOSTBUF (hasta ':', CR, espacio o '"')
	LD	DE,NET_HOSTBUF
	LD	B,0
@NO_CPY_HOST:
	LD	A,(HL)
	CP	':'
	JR	Z,@NO_HOST_END
	CP	CR
	JP	Z,@NO_FAIL		; Falta ":puerto"
	CP	'"'
	JP	Z,@NO_FAIL
	CP	' '
	JP	Z,@NO_FAIL
	LD	(DE),A
	INC	DE
	INC	HL
	INC	B
	LD	A,B
	CP	63
	JR	C,@NO_CPY_HOST
	JP	@NO_FAIL		; Hostname demasiado largo

@NO_HOST_END:
	XOR	A
	LD	(DE),A			; Terminador ASCIIZ
	LD	A,B
	OR	A
	JP	Z,@NO_FAIL		; Hostname vacio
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
	JP	Z,@NO_FAIL		; Sin digitos de puerto
	LD	A,D
	OR	E
	JP	Z,@NO_FAIL		; Puerto 0 invalido
	LD	(NET_PAR+4),DE		; Guardar puerto remoto

	; 5. Si NET_HOSTBUF ya es una IPv4 "a.b.c.d", parsearla directo sin DNS
	CALL	NET_PARSE_IP
	JP	NC,@NO_DNS_DONE

	; Resolver nombre por DNS: TCPIP_DNS_Q (HL=NET_HOSTBUF, B=0)
	LD	HL,NET_HOSTBUF
	LD	B,0
	LD	A,TCPIP_DNS_Q
	CALL	NET_CALL_UNAPI
	OR	A
	JP	NZ,@NO_FAIL
	LD	A,B
	CP	2			; Resuelto inmediatamente en L.H.E.D?
	JR	Z,@NO_DNS_SAVE

	; Esperar resultado con TCPIP_DNS_S (B=0)
@NO_DNS_WAIT:
	CALL	NET_CHK_ESC
	JP	C,@NO_FAIL
	LD	A,TCPIP_WAIT
	CALL	NET_CALL_UNAPI
	LD	B,0
	LD	A,TCPIP_DNS_S
	CALL	NET_CALL_UNAPI
	OR	A
	JP	NZ,@NO_FAIL		; Error DNS
	LD	A,B
	CP	1			; 1 = consulta en curso
	JR	Z,@NO_DNS_WAIT
	CP	2			; 2 = resuelto OK (IP en L.H.E.D)
	JP	NZ,@NO_FAIL

@NO_DNS_SAVE:
	LD	(NET_PAR+0),HL		; IP octetos 1 y 2 (L, H)
	LD	(NET_PAR+2),DE		; IP octetos 3 y 4 (E, D)

@NO_DNS_DONE:
	; 6. Bifurcar segun protocolo (TCP vs UDP)
	LD	A,(NET_TMP_PROTO)
	CP	PROTO_UDP
	JR	Z,@NO_OPEN_UDP

	; --- Apertura TCP ---
	LD	HL,0FFFFH		; Puerto local efimero (automatico UNAPI)
	LD	(NET_PAR+6),HL
	LD	HL,0			; Timeout por defecto
	LD	(NET_PAR+8),HL
	XOR	A			; Flags = 0 (conexion activa)
	LD	(NET_PAR+10),A

	LD	HL,NET_PAR
	LD	A,TCPIP_TCP_OPEN
	CALL	NET_CALL_UNAPI
	LD	(NET_DBG_OPEN),A
	OR	A
	JP	NZ,@NO_FAIL
	LD	A,B			; B = conn_id UNAPI
	LD	(NET_TMP_CONN),A

	; Esperar hasta estado ESTABLISHED (4)
@NO_CONN_WAIT:
	CALL	NET_CHK_ESC
	JR	C,@NO_CONN_ABORT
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
	LD	A,(NET_TMP_CONN)
	LD	B,A
	LD	A,TCPIP_TCP_ABORT
	CALL	NET_CALL_UNAPI
	JR	@NO_FAIL

	; --- Apertura UDP ---
@NO_OPEN_UDP:
	LD	HL,0FFFFH		; Puerto local efimero
	LD	B,0			; Flags = 0 (transient)
	LD	A,TCPIP_UDP_OPEN
	CALL	NET_CALL_UNAPI
	LD	(NET_DBG_OPEN),A
	OR	A
	JR	NZ,@NO_FAIL
	LD	A,B			; B = conn_id UDP
	LD	(NET_TMP_CONN),A

@NO_CONN_OK:
	; 7. Registrar datos del socket en NET_SOCK_TBL[slot]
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
	INC	HL
	LD	A,(NET_TMP_PROTO)
	LD	(HL),A			; +4: proto (1=TCP, 2=UDP)
	INC	HL			; HL = &slot+5 (IP remota + puerto remoto)
	EX	DE,HL			; DE = destino en slot
	LD	HL,NET_PAR		; HL = origen (6 bytes: IP + puerto)
	LD	BC,6
	LDIR

	; Devolver B = 80h | slot_idx, A != 0 (NZ), Carry = 1
	LD	A,(NET_CUR_SLOT)
	OR	80H
	LD	B,A
	SCF
	RET

@NO_NOT_NET:
	POP	HL			; Restaurar HL original
	OR	A			; Carry = 0 (no es red)
	RET

@NO_FAIL:
	XOR	A			; A = 0 (Z)
	SCF				; Carry = 1 (era TCP:/UDP:, fallo)
	RET

; =============================================================================
; NET_BGET:
; Leer 1 byte desde un socket TCP o UDP (con auto-flush TX y timeout UDP).
;   Inputs:  B = handle virtual (80h | slot_idx)
;   Outputs: A = byte leido (0 si EOF), Carry = 0 OK / Carry = 1 EOF
; =============================================================================
NET_BGET:
	CALL	NET_PREP_HANDLE		; HL = &slot, A = proto
	JR	Z,@NBG_EOF		; Slot cerrado o invalido

	; Si quedan bytes pendientes en tx_buf, enviarlos antes de esperar RX
	CALL	NET_MAYBE_FLUSH_TX	; Restaura HL = &slot

	; Comprobar si quedan bytes en el buffer RX local
	INC	HL
	LD	E,(HL)			; E = rx_pos
	INC	HL
	LD	D,(HL)			; D = rx_len
	LD	A,E
	CP	D
	JR	C,@NBG_FROM_BUF		; rx_pos < rx_len -> devolver directo

	; Comprobar protocolo (+4)
	INC	HL
	INC	HL			; HL = &slot+4 (proto)
	LD	A,(HL)
	CP	PROTO_UDP
	JR	Z,@NBG_UDP_START

	; --- Polling RX para TCP ---
@NBG_POLL:
	CALL	NET_CHK_ESC
	JR	C,@NBG_EOF
	CALL	NET_RX_TRY		; TCPIP_WAIT + TCPIP_TCP_RCV
	OR	A
	JR	NZ,@NBG_EOF		; Error en TCPIP_TCP_RCV
	LD	A,B
	OR	C
	JR	NZ,@NBG_FROM_BUF	; Datos ya guardados en rx_buf

	; 0 bytes recibidos -> consultar si el socket sigue abierto
	CALL	NET_TCP_OPEN_CHK
	JR	NZ,@NBG_POLL
	JR	@NBG_EOF

	; --- Polling RX para UDP (con timeout de seguridad) ---
@NBG_UDP_START:
	LD	HL,NET_UDP_TICKS
	LD	(NET_TMP_TMO),HL

@NBG_UDP_POLL:
	CALL	NET_CHK_ESC
	JR	C,@NBG_EOF
	CALL	NET_RX_TRY		; TCPIP_WAIT + TCPIP_UDP_RCV
	CP	ERR_NO_DATA
	JR	Z,@NBG_UDP_WAIT		; Sin datagrama aun -> descontar tick
	OR	A
	JR	NZ,@NBG_EOF		; Error real en TCPIP_UDP_RCV
	LD	A,B
	OR	C
	JR	NZ,@NBG_FROM_BUF

@NBG_UDP_WAIT:
	LD	HL,(NET_TMP_TMO)
	DEC	HL
	LD	(NET_TMP_TMO),HL
	LD	A,H
	OR	L
	JR	NZ,@NBG_UDP_POLL
	JR	@NBG_EOF		; Timeout agotado -> EOF sin colgar el MSX

@NBG_FROM_BUF:
	; Leer rx_pos actual, incrementarlo y devolver rx_buf[rx_pos]
	CALL	NET_SLOT_PTR
	INC	HL
	LD	C,(HL)			; C = rx_pos actual
	INC	(HL)			; rx_pos++

	CALL	NET_RXBUF_PTR		; DE = base rx_buf (preserva C)
	LD	L,C
	LD	H,0
	ADD	HL,DE			; HL = &rx_buf[old_pos]
	LD	A,(HL)
	OR	A			; Carry = 0 (byte valido)
	RET

@NBG_EOF:
	XOR	A
	SCF				; Carry = 1 (EOF)
	RET

; =============================================================================
; NET_EXT:
; Sondeo no bloqueante de bytes disponibles en NET_RX_POOL (para EXT#ch%).
; Si hay bytes TX pendientes los envia primero; si RX esta vacio hace 1 poll.
;   Inputs:  B = handle virtual (80h | slot_idx)
;   Outputs: HL = bytes disponibles en NET_RX_POOL (0..NET_RX_SIZE)
; =============================================================================
NET_EXT:
	CALL	NET_PREP_HANDLE		; HL = &slot, A = proto
	JR	Z,@NE_ZERO		; Slot libre o fuera de rango

	; Vaciar tx_buf pendiente (claves Viewdata sin LF / datagramas UDP)
	CALL	NET_MAYBE_FLUSH_TX	; Restaura HL = &slot

	; Fast-path: si ya hay bytes sin leer en NET_RX_POOL, devolverlos
	INC	HL
	LD	E,(HL)			; E = rx_pos
	INC	HL
	LD	A,(HL)			; A = rx_len
	SUB	E			; A = rx_len - rx_pos
	JR	NZ,@NE_RET_A

	; Buffer vacio: 1 sondeo no bloqueante UNAPI (TCPIP_WAIT + RCV)
	CALL	NET_RX_TRY
	OR	A
	JR	NZ,@NE_ZERO		; Error o ERR_NO_DATA -> 0 bytes
	LD	A,B
	OR	C
	JR	Z,@NE_ZERO		; 0 bytes recibidos
	LD	A,C			; BC <= NET_RX_SIZE (128)

@NE_RET_A:
	LD	L,A
	LD	H,0
	RET

@NE_ZERO:
	LD	HL,0
	RET

; =============================================================================
; NET_BPUT:
; Escribir 1 byte en el buffer TX del socket.
; En TCP hace flush en LF o buffer lleno; en UDP mantiene el datagrama unido
; hasta NET_BGET, NET_EXT, NET_SHUT o buffer lleno.
;   Inputs: B = handle virtual (80h | slot_idx), A = byte a enviar
; =============================================================================
NET_BPUT:
	LD	(NET_TMP_BYTE),A
	CALL	NET_PREP_HANDLE		; HL = &slot, A = proto
	RET	Z			; Slot cerrado o invalido
	LD	B,A			; B = proto
	INC	HL
	INC	HL
	INC	HL			; HL = &tx_len (+3)
	LD	C,(HL)			; C = tx_len actual
	INC	(HL)			; tx_len++

	; Guardar byte en tx_buf[C] (NET_TXBUF_PTR preserva BC)
	CALL	NET_TXBUF_PTR		; DE = base tx_buf
	LD	L,C
	LD	H,0
	ADD	HL,DE
	LD	A,(NET_TMP_BYTE)
	LD	(HL),A

	; Flush si el buffer alcanzo NET_TX_SIZE
	LD	A,C
	INC	A
	CP	NET_TX_SIZE
	JR	NC,@NBP_FLUSH

	; En TCP hacer flush al completar linea (LF); en UDP conservar datagrama
	LD	A,B
	CP	PROTO_UDP
	JR	Z,@NBP_OK
	LD	A,(NET_TMP_BYTE)
	CP	LF
	JR	NZ,@NBP_OK

@NBP_FLUSH:
	CALL	NET_FLUSH_TX
@NBP_OK:
	XOR	A
	RET

; =============================================================================
; NET_SHUT:
; Vaciar buffer TX, cerrar conexion TCP/UDP y liberar slot.
;   Inputs: B = handle virtual (80h | slot_idx)
; =============================================================================
NET_SHUT:
	CALL	NET_PREP_HANDLE		; HL = &slot, A = proto
	RET	Z			; Ya estaba libre

	CALL	NET_FLUSH_TX

	CALL	NET_SLOT_PTR
	LD	B,(HL)			; B = conn_id
	LD	DE,4
	ADD	HL,DE
	LD	A,(HL)			; proto
	LD	(HL),PROTO_FREE		; Liberar slot
	CP	PROTO_UDP
	LD	A,TCPIP_TCP_CLOSE
	JR	NZ,@NSH_DO
	LD	A,TCPIP_UDP_CLOSE
@NSH_DO:
	JP	NET_CALL_UNAPI

; =============================================================================
; NET_STAT:
; Comprobar EOF# para un socket TCP o UDP.
;   Inputs:  B = handle virtual (80h | slot_idx)
;   Outputs: A = 0 (Z) si EOF/cerrado, A = 1 (NZ) si quedan datos o abierto
; =============================================================================
NET_STAT:
	CALL	NET_PREP_HANDLE		; HL = &slot, A = proto
	RET	Z			; Slot libre -> A=0, Z=1 (EOF)

	; 1. Si quedan bytes en rx_buf local -> NO es EOF
	INC	HL
	LD	E,(HL)			; rx_pos
	INC	HL
	LD	A,E
	CP	(HL)			; rx_pos < rx_len?
	JR	C,@NST_NOT_EOF

	; 2. Si es UDP y el slot esta abierto -> NO es EOF
	INC	HL
	INC	HL			; HL = &slot+4 (proto)
	LD	A,(HL)
	CP	PROTO_UDP
	JR	Z,@NST_NOT_EOF

	; 3. TCP: consultar estado real en UNAPI
	LD	A,TCPIP_WAIT
	CALL	NET_CALL_UNAPI
	JP	NET_TCP_OPEN_CHK

@NST_NOT_EOF:
	LD	A,1
	OR	A			; A = 1, NZ (no es EOF)
	RET

; =============================================================================
; RUTINAS AUXILIARES INTERNAS
; =============================================================================

; NET_PREP_HANDLE: Valida handle virtual B, fija NET_CUR_SLOT, devuelve HL=&slot
;   Outputs: HL = &slot, A = proto (Z=1 si libre o fuera de rango)
NET_PREP_HANDLE:
	LD	A,B
	AND	7FH
	CP	NET_MAX_SOCK
	JR	C,@NPH_OK
	XOR	A
	RET
@NPH_OK:
	LD	(NET_CUR_SLOT),A
	CALL	NET_SLOT_PTR
	PUSH	HL
	LD	DE,4
	ADD	HL,DE
	LD	A,(HL)			; proto (+4)
	POP	HL
	OR	A
	RET

; NET_MAYBE_FLUSH_TX: Si tx_len (+3) != 0, envia TX y restaura HL = &slot
NET_MAYBE_FLUSH_TX:
	PUSH	HL
	INC	HL
	INC	HL
	INC	HL			; HL = &slot+3 (tx_len)
	LD	A,(HL)
	POP	HL
	OR	A
	RET	Z
	CALL	NET_FLUSH_TX
	JP	NET_SLOT_PTR

; NET_RX_TRY: Sondeo RX no bloqueante unico (TCPIP_WAIT + TCP_RCV / UDP_RCV).
; Si llegan bytes (A==0 y BC!=0), actualiza rx_pos=0 y rx_len=C.
;   Outputs: A = codigo UNAPI (0=OK, 3=ERR_NO_DATA, ...), BC = bytes recibidos
NET_RX_TRY:
	LD	A,TCPIP_WAIT
	CALL	NET_CALL_UNAPI

	CALL	NET_SLOT_PTR
	LD	B,(HL)			; B = conn_id
	LD	DE,4
	ADD	HL,DE
	LD	A,(HL)			; A = proto
	PUSH	AF
	CALL	NET_RXBUF_PTR		; DE = rx_buf del slot (preserva B)
	POP	AF
	CP	PROTO_UDP
	JR	Z,@NRT_UDP

	; TCP: B=conn_id, DE=buf, HL=max
	LD	HL,NET_RX_SIZE
	LD	A,TCPIP_TCP_RCV
	JR	@NRT_DO

@NRT_UDP:
	; UDP: B=conn_id, HL=buf, DE=max (orden invertido vs TCP)
	EX	DE,HL
	LD	DE,NET_RX_SIZE
	LD	A,TCPIP_UDP_RCV

@NRT_DO:
	CALL	NET_CALL_UNAPI		; Preserva IX/IY; A=err, BC=bytes leidos
	LD	(NET_DBG_RX),A
	OR	A
	RET	NZ
	LD	A,B
	OR	C
	RET	Z

	PUSH	BC
	CALL	NET_SLOT_PTR
	INC	HL
	LD	(HL),0			; +1: rx_pos = 0
	INC	HL
	POP	BC
	LD	(HL),C			; +2: rx_len = C
	XOR	A
	RET

; NET_TCP_OPEN_CHK: Comprueba TCPIP_TCP_STATE del slot actual.
;   Outputs: A = 1 (NZ) si abierto/con datos, A = 0 (Z) si cerrado/error
NET_TCP_OPEN_CHK:
	CALL	NET_SLOT_PTR
	LD	B,(HL)			; B = conn_id
	LD	HL,0
	LD	A,TCPIP_TCP_STATE
	CALL	NET_CALL_UNAPI
	OR	A
	JR	NZ,@NTOC_CLS
	LD	A,H
	OR	L
	JR	NZ,@NTOC_OPN
	LD	A,B
	CP	TCP_ST_ESTAB
	JR	Z,@NTOC_OPN
	CP	TCP_ST_SYNSENT
	JR	Z,@NTOC_OPN
	CP	TCP_ST_SYNRCVD
	JR	Z,@NTOC_OPN
@NTOC_CLS:
	XOR	A
	RET
@NTOC_OPN:
	LD	A,1
	OR	A
	RET

; NET_FLUSH_TX: Envia los bytes pendientes de tx_buf del slot NET_CUR_SLOT
NET_FLUSH_TX:
	CALL	NET_SLOT_PTR
	LD	A,(HL)
	LD	(NET_TMP_CONN),A
	INC	HL
	INC	HL
	INC	HL			; HL = &tx_len (+3)
	LD	E,(HL)			; E = tx_len
	INC	HL			; HL = &proto (+4)
	LD	A,(HL)
	OR	A
	RET	Z			; Slot cerrado
	LD	A,E
	OR	A
	RET	Z			; Nada que enviar
	LD	(NET_TMP_LEN),A
	DEC	HL
	LD	(HL),0			; Reset tx_len = 0
	INC	HL			; HL = &proto (+4)
	LD	A,(HL)
	CP	PROTO_UDP
	JR	Z,@NFT_UDP_PREP

	; --- Envio TCP ---
@NFT_RETRY:
	CALL	NET_CHK_ESC
	RET	C
	LD	A,TCPIP_WAIT
	CALL	NET_CALL_UNAPI
	CALL	NET_TXBUF_PTR		; DE = tx_buf
	LD	A,(NET_TMP_LEN)
	LD	L,A
	LD	H,0			; HL = longitud
	LD	A,(NET_TMP_CONN)
	LD	B,A			; B = conn_id
	LD	C,1			; C = 1 (PUSH flag)
	LD	A,TCPIP_TCP_SEND
	CALL	NET_CALL_UNAPI
	LD	(NET_DBG_TX),A
	CP	ERR_BUFFER
	JR	Z,@NFT_RETRY		; Buffer lleno -> reintentar
	RET

	; --- Envio UDP ---
@NFT_UDP_PREP:
	; Escribir longitud (16 bits) en slot+11..+12
	LD	DE,7
	ADD	HL,DE			; HL = &slot+11
	LD	A,(NET_TMP_LEN)
	LD	(HL),A
	INC	HL
	LD	(HL),0

@NFT_UDP_RETRY:
	CALL	NET_CHK_ESC
	RET	C
	LD	A,TCPIP_WAIT
	CALL	NET_CALL_UNAPI
	CALL	NET_TXBUF_PTR		; DE = tx_buf
	PUSH	DE			; Guardar tx_buf en pila
	CALL	NET_SLOT_PTR		; HL = &slot
	LD	BC,5
	ADD	HL,BC			; HL = &slot+5 (bloque 8 bytes: IP+puerto+len)
	EX	DE,HL			; DE = &slot+5 (parametros)
	POP	HL			; HL = tx_buf (datos)
	LD	A,(NET_TMP_CONN)
	LD	B,A			; B = conn_id
	LD	A,TCPIP_UDP_SEND
	CALL	NET_CALL_UNAPI
	LD	(NET_DBG_TX),A
	CP	ERR_BUFFER
	JR	Z,@NFT_UDP_RETRY
	RET

; NET_PARSE_IP: Intenta parsear NET_HOSTBUF como IPv4 literal "a.b.c.d"
;   Outputs: Carry = 0 si OK (4 bytes en NET_PAR+0..3), Carry = 1 si es hostname
NET_PARSE_IP:
	LD	HL,NET_HOSTBUF
	LD	DE,NET_PAR
	LD	B,4
@NPI_OCT:
	LD	C,0
	LD	A,(HL)
	CP	'0'
	JR	C,@NPI_FAIL
	CP	'9'+1
	JR	NC,@NPI_FAIL
@NPI_DIG:
	LD	A,(HL)
	CP	'0'
	JR	C,@NPI_SEP
	CP	'9'+1
	JR	NC,@NPI_SEP
	SUB	'0'
	PUSH	BC
	LD	B,A
	LD	A,C
	CP	26
	JR	NC,@NPI_OVF
	ADD	A,A			; *2
	LD	C,A
	ADD	A,A			; *4
	ADD	A,A			; *8
	ADD	A,C			; *10
	ADD	A,B			; *10 + digito
	JR	C,@NPI_OVF
	POP	BC
	LD	C,A
	INC	HL
	JR	@NPI_DIG
@NPI_OVF:
	POP	BC
	SCF
	RET
@NPI_SEP:
	LD	A,C
	LD	(DE),A
	INC	DE
	DEC	B
	JR	Z,@NPI_LAST
	LD	A,(HL)
	CP	'.'
	JR	NZ,@NPI_FAIL
	INC	HL
	JR	@NPI_OCT
@NPI_LAST:
	LD	A,(HL)
	OR	A			; Fin exacto ASCIIZ -> Carry = 0
	RET	Z
@NPI_FAIL:
	SCF
	RET

; NET_CHK_ESC: Llama a LTRAP y comprueba tecla ESC en matriz MSX (Pagina 3)
;   Outputs: Carry = 1 si ESC pulsado, Carry = 0 si normal
NET_CHK_ESC:
	CALL	LTRAP
	LD	A,(NEWKEY_ROW7)
	BIT	2,A			; Bit 2 == 0 -> ESC pulsado
	JR	Z,@NCE_ESC
	OR	A
	RET
@NCE_ESC:
	SCF
	RET

; NET_ALLOC_SLOT: Busca un slot libre (proto == PROTO_FREE)
;   Outputs: A = slot_idx, Carry = 0 si OK / Carry = 1 si lleno
NET_ALLOC_SLOT:
	LD	HL,NET_SOCK_TBL+4	; Apuntar al campo proto (+4)
	LD	B,0
@NAS_LP:
	LD	A,(HL)
	OR	A			; 0 = PROTO_FREE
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

; NET_SLOT_PTR: Usa NET_CUR_SLOT -> HL = &NET_SOCK_TBL[slot * 16] (preserva BC)
NET_SLOT_PTR:
	LD	A,(NET_CUR_SLOT)
	ADD	A,A			; *2
	ADD	A,A			; *4
	ADD	A,A			; *8
	ADD	A,A			; *16 (NET_SLOT_SZ)
	LD	E,A
	LD	D,0
	LD	HL,NET_SOCK_TBL
	ADD	HL,DE
	RET

; NET_RXBUF_PTR: Usa NET_CUR_SLOT -> DE = &NET_RX_POOL[slot * 128] (preserva BC)
NET_RXBUF_PTR:
	LD	A,(NET_CUR_SLOT)
	SRL	A			; H = slot >> 1, Carry = slot & 1
	LD	H,A
	LD	A,0			; No altera Carry
	RRA				; L = (slot & 1) ? 80h : 00h
	LD	L,A
	LD	DE,NET_RX_POOL
	ADD	HL,DE
	EX	DE,HL
	RET

; NET_TXBUF_PTR: Usa NET_CUR_SLOT -> DE = &NET_TX_POOL[slot * 64] (1..4 slots, preserva BC)
NET_TXBUF_PTR:
	LD	A,(NET_CUR_SLOT)
	RRCA
	RRCA				; 0->00h, 1->40h, 2->80h, 3->C0h
	LD	L,A
	LD	H,0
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
NET_TMP_PROTO:	DEFB	0
NET_TMP_BYTE:	DEFB	0
NET_TMP_LEN:	DEFB	0
NET_TMP_TMO:	DEFW	0

NET_PAR:	DEFS	12		; Bloque parametros TCPIP_TCP_OPEN (11 bytes)
NET_HOSTBUF:	DEFS	64		; Hostname ASCIIZ para TCPIP_DNS_Q

NET_SOCK_TBL:	DEFS	NET_MAX_SOCK * NET_SLOT_SZ
NET_RX_POOL:	DEFS	NET_MAX_SOCK * NET_RX_SIZE
NET_TX_POOL:	DEFS	NET_MAX_SOCK * NET_TX_SIZE

NET_DBG_OPEN:	DEFB	0FFH		; Codigo A de TCPIP_UDP_OPEN / TCP_OPEN
NET_DBG_TX:	DEFB	0FFH		; Codigo A de TCPIP_UDP_SEND / TCP_SEND
NET_DBG_RX:	DEFB	0FFH		; Codigo A de TCPIP_UDP_RCV / TCP_RCV