;	TITLE	BBC BASIC (C) R.T.RUSSELL 1984-2024
;
;PATCH FOR BBC BASIC TO MSX-DOS 2 / NEXTOR
;*   NATIVE MSX-DOS 2 FILE HANDLES & SUBDIRECTORIES   *
;*   + TCP/IP UNAPI (INTERNESTOR LITE 2.0) CHANNELS   *
;(C) COPYRIGHT R.T.RUSSELL, 25-12-1986
;VERSION 5.0, 25-05-2024 / MSX-DOS 2 PORT
;
	PUBLIC	OSINIT
	PUBLIC	OSRDCH
	PUBLIC	OSWRCH
	PUBLIC	OSLINE
	PUBLIC	OSSAVE
	PUBLIC	OSLOAD
	PUBLIC	OSOPEN
	PUBLIC	OSSHUT
	PUBLIC	OSBGET
	PUBLIC	OSBPUT
	PUBLIC	OSSTAT
	PUBLIC	GETEXT
	PUBLIC	GETPTR
	PUBLIC	PUTPTR
	PUBLIC	PROMPT
	PUBLIC	RESET
	PUBLIC	LTRAP
	PUBLIC	OSCLI
	PUBLIC	TRAP
	PUBLIC	OSKEY
	PUBLIC	OSCALL
	PUBLIC	PAGEMODE
	PUBLIC	PAGECNT
	PUBLIC	RESTORE_FNKSTR
;
	EXTERN	BYE
	EXTERN	GETKEY
;
	EXTERN	ESCAPE
	EXTERN	EXTERR
	EXTERN	CHECK
	EXTERN	CRLF
;
	EXTERN	ACCS
	EXTERN	PAGE
	EXTERN	CLEAR
	EXTERN	FREE
	EXTERN	HIMEM
	EXTERN	CURLIN
	EXTERN	AUTONO
	EXTERN	USER
	EXTERN	VERMSG
	EXTERN	KEY_TAB_END
	EXTERN	BDOS0
	EXTERN	START_OF_P2
	EXTERN	SWITCH_EDIT_CONTEXT
;
; --- Modulo TCP/IP UNAPI (net.asm en Pagina 0) ---
	EXTERN	NET_OPEN
	EXTERN	NET_BGET
	EXTERN	NET_BPUT
	EXTERN	NET_SHUT
	EXTERN	NET_STAT
	EXTERN	NET_EXT
;
; --- MSX-DOS 2 / Nextor BDOS Function Numbers ---
CPM		EQU	0005H
DSKBUF		EQU	0080H
HOKVLD		EQU	0FB20H		; Bit 0 = Extended BIOS activa
EXTBIO		EQU	0FFCAH		; Vector Extended BIOS
DOS_ID		EQU	155		; DEVICE_ID de DOS.LIB (9Bh)
BSLASH		EQU	5CH		; Backslash (5Ch evita escape en z80asm)
;
DOS_SELDSK	EQU	0EH		; Select default drive (E=0..7)
DOS_CURDRV	EQU	19H		; Get current drive (A=0..7)
DOS_FFIRST	EQU	40H		; Find first entry (DE=path, B=attr, IX=FIB)
DOS_FNEXT	EQU	41H		; Find next entry (IX=FIB)
DOS_OPEN	EQU	43H		; Open file handle (DE=path, A=mode -> B=handle)
DOS_CREATE	EQU	44H		; Create file/dir (DE=path, A=mode, B=attr -> B=handle)
DOS_CLOSE	EQU	45H		; Close file handle (B=handle)
DOS_READ	EQU	48H		; Read from handle (B=handle, DE=buf, HL=len -> HL=read)
DOS_WRITE	EQU	49H		; Write to handle (B=handle, DE=buf, HL=len -> HL=written)
DOS_SEEK	EQU	4AH		; Move file pointer (B=handle, A=method, DE:HL=off -> DE:HL)
DOS_DELETE	EQU	4DH		; Delete file or empty dir (DE=path)
DOS_RENAME	EQU	4EH		; Rename file or dir (DE=old path, HL=new name)
DOS_GETCD	EQU	59H		; Get current directory (B=drive, DE=buf)
DOS_CHDIR	EQU	5AH		; Change current directory (DE=path)
DOS_FLUSH	EQU	5FH		; Flush disk buffers (B=drive, D=0)
DOS_EXPLAIN	EQU	66H		; Explain error code (B=err, DE=buf)
;
; --- MSX-DOS 2 Error Codes ---
ERR_EOF		EQU	0C7H		; .EOF
ERR_RDONLY	EQU	0D3H		; .RDONLY
ERR_DKFUL	EQU	0D4H		; .DKFUL
ERR_DRFUL	EQU	0D6H		; .DRFUL
ERR_NOFIL	EQU	0D7H		; .NOFIL
;
; =============================================================================
; DOS2_CALL / DOS2_CALL_IX:
; Llamada directa a BDOS (0005h) preservando IY (y IX en DOS2_CALL).
; No pasa por msx.asm::BDOS porque BDOS machaca A (necesario en _OPEN/_SEEK).
; =============================================================================
DOS2_CALL:
	PUSH	IX
	CALL	DOS2_CALL_IX
	POP	IX
	RET
;
DOS2_CALL_IX:
	PUSH	IY
	EX	AF,AF'
	PUSH	AF
	EX	AF,AF'
	EXX
	PUSH	BC
	PUSH	DE
	PUSH	HL
	EXX
	CALL	CPM
	EXX
	POP	HL
	POP	DE
	POP	BC
	EXX
	EX	AF,AF'
	POP	AF
	EX	AF,AF'
	POP	IY
	RET
;
; =============================================================================
; DOSERR - Traduce codigo de error MSX-DOS 2 / Nextor via _EXPLAIN (66h)
;          y lanza EXTERR con el mensaje exacto del sistema operativo.
;   Inputs: A = codigo de error DOS2 (!= 0)
; =============================================================================
DOSERR:
	PUSH	AF
	LD	B,A
	LD	DE,ERRMSG
	LD	C,DOS_EXPLAIN
	CALL	DOS2_CALL
	POP	AF
	CP	ERR_NOFIL
	JR	NZ,@DE_DKFUL
	LD	A,214			; BBC BASIC ERR 214: File not found
	JR	@DE_THROW
@DE_DKFUL:
	CP	ERR_DKFUL
	JR	NZ,@DE_DRFUL
	LD	A,198			; BBC BASIC ERR 198: Disk full
	JR	@DE_THROW
@DE_DRFUL:
	CP	ERR_DRFUL
	JR	NZ,@DE_THROW
	LD	A,190			; BBC BASIC ERR 190: Directory full
@DE_THROW:
	LD	HL,ERRMSG
	PUSH	HL
	JP	EXTERR
;
; =============================================================================
; OSSAVE / STSAVE (*SAVE) - Guardar bloque de memoria en disco (precision 1 byte)
;   Inputs: HL addresses filename (term CR)
;           DE = start address of data to save
;           BC = length of data to save (bytes)
; Destroys: A,B,C,D,E,H,L,F
; =============================================================================
STSAVE:
	CALL	MKPATH_BBC		; *SAVE file start end  |  *SAVE file start +len
	CALL	SAVLOD
	LD	B,H
	LD	C,L
	JR	OSSAVE_GO
;
OSSAVE:
	PUSH	DE
	PUSH	BC
	CALL	MKPATH_BBC
	POP	BC
	POP	DE
OSSAVE_GO:
	PUSH	DE			; Guardar direccion origen
	PUSH	BC			; Guardar longitud
	LD	DE,PATHBUF
	XOR	A			; Modo 0: R/W
	LD	B,0			; Atributos 0: archivo normal (sobrescribe)
	LD	C,DOS_CREATE
	CALL	DOS2_CALL
	OR	A
	JR	Z,@OSS_CREATED
	POP	BC
	POP	DE
	JP	DOSERR
@OSS_CREATED:
	POP	HL			; HL = longitud en bytes
	POP	DE			; DE = direccion origen
	LD	A,H
	OR	L
	JR	Z,@OSS_CLOSE		; 0 bytes -> cerrar directamente
	PUSH	BC			; Guardar B = handle
	LD	C,DOS_WRITE
	CALL	DOS2_CALL
	POP	BC			; Recuperar B = handle
	OR	A
	JR	Z,@OSS_CLOSE
	PUSH	AF			; Error en escritura -> cerrar antes de lanzar DOSERR
	LD	C,DOS_CLOSE
	CALL	DOS2_CALL
	POP	AF
	JP	DOSERR
@OSS_CLOSE:
	LD	C,DOS_CLOSE
	CALL	DOS2_CALL
	OR	A
	JP	NZ,DOSERR
	LD	B,0			; Todas las unidades
	LD	D,0			; Flush sin invalidar buffers
	LD	C,DOS_FLUSH
	CALL	DOS2_CALL
	RET
;
; =============================================================================
; OSLOAD / STLOAD (*LOAD) - Cargar archivo en bloque directo desde MSX-DOS 2
;   Inputs: HL addresses filename (term CR)
;           DE = address at which to load
;           BC = maximum allowed size (bytes)
;  Outputs: Carry set = OK; Carry reset = no room for file
; Destroys: A,B,C,D,E,H,L,F
; =============================================================================
STLOAD:
	CALL	MKPATH_BBC		; *LOAD file addr  |  *LOAD file start end/+len
	CALL	HEX			; DE = direccion de carga
	CP	CR
	JR	NZ,@STL_2ARG
	; Un solo argumento (*LOAD file addr): tope = FFFFh - addr
	LD	HL,0FFFFH
	OR	A
	SBC	HL,DE
	LD	B,H
	LD	C,L
	JR	@STL_DO
@STL_2ARG:
	CALL	SAVLOD2			; DE = start, HL = max length
	LD	B,H
	LD	C,L
@STL_DO:
	CALL	OSLOAD_GO
	RET	C
	XOR	A
	CALL	EXTERR
	DEFM	"No room"
	DEFB	0
;
OSLOAD:
	PUSH	DE
	PUSH	BC
	CALL	MKPATH_BBC
	POP	BC
	POP	DE
OSLOAD_GO:
	PUSH	DE			; [SP+2] = direccion de carga
	PUSH	BC			; [SP+0] = tamano maximo permitido
	LD	DE,PATHBUF
	LD	A,1			; Solo lectura (permite cargar archivos R/O)
	LD	C,DOS_OPEN
	CALL	DOS2_CALL
	OR	A
	JR	Z,@OSL_OPENED
	POP	BC
	POP	DE
	JP	DOSERR
@OSL_OPENED:
	LD	A,B
	LD	(TMP_HANDLE),A		; Guardar handle
	; Obtener tamano exacto con _SEEK(A=2, 0)
	LD	A,2
	LD	DE,0
	LD	HL,0
	LD	C,DOS_SEEK
	CALL	DOS2_CALL
	OR	A
	JP	NZ,@OSL_ERR
	; Si tamano >= 64 KB (DE != 0) -> No room
	LD	A,D
	OR	E
	JP	NZ,@OSL_NOROOM
	; Comprobar file_size (HL) <= max_size (en [SP+0])
	EX	DE,HL			; DE = file_size
	POP	HL			; HL = max_size
	OR	A
	SBC	HL,DE			; Carry si max_size < file_size
	JP	C,@OSL_NOROOM_1
	; Volver al inicio del archivo (pos 0)
	PUSH	DE			; Guardar file_size
	LD	A,(TMP_HANDLE)
	LD	B,A
	XOR	A			; Metodo 0: desde inicio
	LD	DE,0
	LD	HL,0
	LD	C,DOS_SEEK
	CALL	DOS2_CALL
	POP	HL			; HL = file_size
	POP	DE			; DE = load_addr
	OR	A
	JR	NZ,@OSL_ERR_0
	; Si tamano == 0, cerrar y salir OK
	LD	A,H
	OR	L
	JR	Z,@OSL_DONE
	LD	(TMP_EXT_LO),DE		; Guardar direccion destino por si falla _READ
	LD	A,(TMP_HANDLE)
	LD	B,A
	LD	C,DOS_READ
	CALL	DOS2_CALL
	OR	A
	JR	Z,@OSL_DONE
	CP	ERR_EOF
	JR	NZ,@OSL_ERR_READ
@OSL_DONE:
	LD	A,(TMP_HANDLE)
	LD	B,A
	LD	C,DOS_CLOSE
	CALL	DOS2_CALL
	OR	A
	JP	NZ,DOSERR
	SCF				; Carry = 1 -> OK
	RET
;
@OSL_NOROOM:
	POP	BC			; Descartar max_size
@OSL_NOROOM_1:
	POP	DE			; Descartar load_addr
	LD	A,(TMP_HANDLE)
	LD	B,A
	LD	C,DOS_CLOSE
	CALL	DOS2_CALL
	OR	A			; Carry = 0 -> No room
	RET
;
@OSL_ERR:
	POP	BC
	POP	DE
@OSL_ERR_READ:
	PUSH	AF
	; Si se estaba cargando un programa BASIC en (PAGE), limpiar memoria (NEW)
	; para evitar que queden restos corruptos tras un fallo de lectura en disco
	LD	HL,(TMP_EXT_LO)
	LD	DE,(PAGE)
	OR	A
	SBC	HL,DE
	JR	NZ,@OSL_ERR_0_P
	EX	DE,HL			; HL = (PAGE)
	LD	(HL),0			; Marcar fin de programa vacio
	CALL	CLEAR			; Reiniciar LOMEM, FREE y variables dinamicas
	JR	@OSL_ERR_0_P
@OSL_ERR_0:
	PUSH	AF
@OSL_ERR_0_P:
	LD	A,(TMP_HANDLE)
	LD	B,A
	LD	C,DOS_CLOSE
	CALL	DOS2_CALL
	POP	AF
	JP	DOSERR
;
OSCALL:	RET
;
; =============================================================================
; OSSHUT - Cerrar canales de disco y red (E=0 cierra canales 1..7, no SPOOL/EXEC)
;   Inputs: E = file channel (0 = todos 1..7, 1..7 = canal especifico)
; Destroys: A,B,C,D,E,H,L,F
; =============================================================================
OSSHUT:
	LD	A,E
	OR	A
	JR	NZ,SHUTIT
SHUT0:
	INC	E
	BIT	3,E			; E = 1..7 (parar al llegar a 8)
	RET	NZ
	PUSH	DE
	CALL	SHUT1
	POP	DE
	JR	SHUT0
;
SHUTIT:
	CALL	FINDH_CHK		; Valida canal 1..8 y busca handle en HANDLES
	JR	NZ,SHUT2
	JP	CHANER
;
SESHUT:
	LD	HL,FLAGS
	RES	0,(HL)			; STOP EXEC
	RES	1,(HL)			; STOP SPOOL
	LD	E,8			; SPOOL/EXEC CHANNEL (HANDLES[0])
SHUT1:
	CALL	FINDH_CHK
	RET	Z			; Ya cerrado
SHUT2:
	LD	(HL),0FFH		; Marcar canal como libre
	BIT	7,B			; Canal virtual TCP/IP UNAPI (bit 7 = 1)?
	JP	NZ,NET_SHUT
	LD	C,DOS_CLOSE
	CALL	DOS2_CALL		; B = handle MSX-DOS 2
	RET
;
; =============================================================================
; TYPE - *TYPE command (soporta subdirectorios, rutas y TCP:host:puerto)
; =============================================================================
TYPE:
	SCF
	CALL	OSOPEN
	OR	A
	JR	NZ,@TYPE_OK
	LD	A,ERR_NOFIL
	JP	DOSERR
@TYPE_OK:
	LD	E,A
TYPE1:
	LD	A,(FLAGS)
	BIT	7,A			; ESCape?
	JR	NZ,TYPESC
	CALL	OSBGET
	JP	C,OSSHUT		; EOF exacto -> cerrar canal
	CALL	OSWRCH
	JR	TYPE1
;
TYPESC:
	CALL	OSSHUT
	JP	ABORT
;
; =============================================================================
; OSOPEN - Abrir archivo con handles nativos MSX-DOS 2 o socket "TCP:host:port"
;   Inputs: HL addresses filename (term CR)
;           Carry set = OPENIN/OPENUP, Carry clear = OPENOUT
;  Outputs: A = file channel (1..7, o 0 si no se pudo abrir)
;           DE = direccion del slot en HANDLES
; Destroys: A,B,C,D,E,H,L,F
; =============================================================================
OPENIT:
	PUSH	AF			; Guardar Carry (modo)
	CALL	MKPATH_BBC
	POP	AF
	LD	DE,PATHBUF
	JR	C,@OPEN_IN
	; OPENOUT: crear/sobrescribir archivo R/W
	XOR	A
	LD	B,0
	LD	C,DOS_CREATE
	CALL	DOS2_CALL
	OR	A
	JP	NZ,DOSERR
	JR	@OPEN_OK
@OPEN_IN:
	; OPENIN/OPENUP: intentar primero R/W (A=0); si R/O reintentar solo lectura (A=1)
	XOR	A
	LD	C,DOS_OPEN
	CALL	DOS2_CALL
	OR	A
	JR	Z,@OPEN_OK
	CP	ERR_RDONLY
	JR	NZ,@OPEN_FAIL
	LD	DE,PATHBUF
	LD	A,1
	LD	C,DOS_OPEN
	CALL	DOS2_CALL
@OPEN_CHK:
	OR	A
	JR	NZ,@OPEN_FAIL
@OPEN_OK:
	LD	A,B			; B = handle MSX-DOS 2 (0..63)
	OR	1			; Asegurar NZ (exito); handle real sigue en B
	RET
@OPEN_FAIL:
	XOR	A			; A = 0, Z = 1 (error de apertura)
	RET
;
OSOPEN:
	; Comprobar primero si es canal virtual "TCP:host:puerto"
	PUSH	AF			; Guardar Carry (modo OPENIN/OPENOUT)
	CALL	NET_OPEN		; Carry=1 si era "TCP:" (B=80h|slot si OK, A=0 si fallo)
	JR	NC,@OPEN_DISK
	POP	DE			; Descartar AF guardado
	OR	A
	RET	Z			; Fallo al conectar -> devolver A = 0
	JR	@OPEN_HAVE_H		; B = handle virtual (80h|slot) -> asignar canal 1..7
@OPEN_DISK:
	POP	AF			; Restaurar Carry (modo)
	CALL	OPENIT
	RET	Z			; Devuelve A = 0 si no se pudo abrir
@OPEN_HAVE_H:
	LD	C,B			; C = handle MSX-DOS 2 o virtual (80h|slot)
	; Buscar canal libre en HANDLES[1..7]
	LD	HL,HANDLES+1
	LD	B,1
@OPEN_SCAN:
	LD	A,(HL)
	CP	0FFH
	JR	Z,@OPEN_ALLOC
	INC	HL
	INC	B
	LD	A,B
	CP	8
	JR	C,@OPEN_SCAN
	; Sin canales libres -> cerrar handle DOS2 o socket y lanzar Error 192
	LD	B,C
	BIT	7,B
	JR	NZ,@OPEN_CL_NET
	LD	C,DOS_CLOSE
	CALL	DOS2_CALL
	JR	@OPEN_TMOF
@OPEN_CL_NET:
	CALL	NET_SHUT
@OPEN_TMOF:
	LD	A,192
	CALL	EXTERR
	DEFM	"Too many open files"
	DEFB	0
@OPEN_ALLOC:
	LD	(HL),C			; Guardar handle en HANDLES[canal]
	EX	DE,HL			; DE = direccion del slot
	LD	A,B			; A = numero de canal (1..7)
	RET
;
; =============================================================================
; OSBPUT - Escribir 1 byte en canal abierto (disco o socket TCP/UDP)
;   Inputs: E = file channel, A = byte to write
; Destroys: A,B,C,F
; =============================================================================
OSBPUT:
	PUSH	DE
	PUSH	HL
	LD	(IOBYTE),A
	CALL	FINDH			; B = handle MSX-DOS 2 o virtual (80h|slot)
	BIT	7,B
	JR	NZ,@BPUT_NET
	LD	DE,IOBYTE
	LD	HL,1
	LD	C,DOS_WRITE
	CALL	DOS2_CALL
	POP	HL
	POP	DE
	OR	A
	RET	Z
	JP	DOSERR
@BPUT_NET:
	LD	A,(IOBYTE)
	CALL	NET_BPUT
	POP	HL
	POP	DE
	RET
;
; =============================================================================
; OSBGET - Leer 1 byte de canal abierto (disco o socket TCP/UDP)
;   Inputs: E = file channel
;  Outputs: A = byte leido (0 si EOF), Carry set si EOF
; Destroys: A,B,C,F
; =============================================================================
OSBGET:
	PUSH	DE
	PUSH	HL
	CALL	FINDH			; B = handle MSX-DOS 2 o virtual (80h|slot)
	BIT	7,B
	JR	NZ,@BGET_NET
	LD	DE,IOBYTE
	LD	HL,1
	LD	C,DOS_READ
	CALL	DOS2_CALL
	CP	ERR_EOF
	JR	Z,@BGET_EOF
	OR	A
	JR	Z,@BGET_CHK
	POP	HL
	POP	DE
	JP	DOSERR
@BGET_CHK:
	LD	A,H
	OR	L
	JR	Z,@BGET_EOF
	LD	A,(IOBYTE)
	OR	A			; Carry = 0 (byte valido)
	POP	HL
	POP	DE
	RET
@BGET_EOF:
	XOR	A			; A = 0
	SCF				; Carry = 1 (EOF)
	POP	HL
	POP	DE
	RET
@BGET_NET:
	CALL	NET_BGET		; Devuelve A = byte (Carry=0) o 0 (Carry=1 EOF)
	POP	HL
	POP	DE
	RET
;
; =============================================================================
; OSSTAT - Comprobar EOF# de un canal (disco o socket TCP/UDP)
;   Inputs: E = file channel
;  Outputs: Z flag set si PTR# >= EXT# o socket cerrado (A=0), NZ si quedan datos (A=1)
; Destroys: A,D,E,H,L,F  (preserva BC)
; =============================================================================
OSSTAT:
	PUSH	BC
	CALL	FINDH			; B = handle
	BIT	7,B
	JR	NZ,@STAT_NET
	LD	A,B
	LD	(TMP_HANDLE),A		; Guardar handle (BDOS puede alterar B)
	; 1. Obtener posicion actual (cur)
	LD	A,1
	LD	DE,0
	LD	HL,0
	LD	C,DOS_SEEK
	CALL	DOS2_CALL
	PUSH	DE			; cur_hi
	PUSH	HL			; cur_lo
	; 2. Obtener tamano total (ext)
	LD	A,(TMP_HANDLE)
	LD	B,A
	LD	A,2
	LD	DE,0
	LD	HL,0
	LD	C,DOS_SEEK
	CALL	DOS2_CALL
	LD	(TMP_EXT_LO),HL
	LD	(TMP_EXT_HI),DE
	; 3. Restaurar posicion a cur
	POP	HL
	POP	DE
	PUSH	DE
	PUSH	HL
	LD	A,(TMP_HANDLE)
	LD	B,A
	XOR	A
	LD	C,DOS_SEEK
	CALL	DOS2_CALL
	; 4. Comparar cur (pila) vs ext (TMP_EXT): Carry=0 => cur >= ext (EOF)
	POP	HL			; cur_lo
	POP	DE			; cur_hi
	LD	BC,(TMP_EXT_LO)
	OR	A
	SBC	HL,BC
	EX	DE,HL
	LD	BC,(TMP_EXT_HI)
	SBC	HL,BC
	POP	BC
	LD	A,0
	JR	NC,@STAT_EOF
	INC	A			; A = 1 -> NZ (no es EOF)
@STAT_EOF:
	OR	A			; A = 0 -> Z (EOF)
	RET
@STAT_NET:
	CALL	NET_STAT		; Devuelve A=0 (Z=EOF) o A=1 (NZ=abierto/datos)
	POP	BC
	OR	A
	RET
;
; =============================================================================
; GETEXT - Tamano exacto del archivo en bytes o bytes RX disponibles (EXT#ch)
;   Inputs: E = file channel (1..7)
;  Outputs: DEHL = file size (32-bit) o bytes disponibles en NET_RX_POOL
; Destroys: A,B,C,D,E,H,L,F
; =============================================================================
GETEXT:
	CALL	FINDH			; B = handle MSX-DOS 2 o virtual (80h|slot)
	BIT	7,B
	JR	NZ,@GETEXT_NET
	LD	A,B
	LD	(TMP_HANDLE),A		; Guardar handle (BDOS puede alterar B)
	LD	A,1
	LD	DE,0
	LD	HL,0
	LD	C,DOS_SEEK
	CALL	DOS2_CALL		; DE:HL = pos actual
	PUSH	DE
	PUSH	HL
	LD	A,(TMP_HANDLE)
	LD	B,A
	LD	A,2
	LD	DE,0
	LD	HL,0
	LD	C,DOS_SEEK
	CALL	DOS2_CALL		; DE:HL = tamano exacto
	LD	(TMP_EXT_LO),HL
	LD	(TMP_EXT_HI),DE
	POP	HL
	POP	DE
	LD	A,(TMP_HANDLE)
	LD	B,A
	XOR	A
	LD	C,DOS_SEEK
	CALL	DOS2_CALL		; Restaurar pos actual
	LD	HL,(TMP_EXT_LO)
	LD	DE,(TMP_EXT_HI)
	RET
@GETEXT_NET:
	PUSH	IX
	PUSH	IY
	CALL	NET_EXT			; B = 80h|slot_idx -> HL = bytes RX disponibles
	LD	DE,0			; Extension a 32 bits: DEHL = 0000:HL
	POP	IY
	POP	IX
	RET
NET_ZERO32:
	LD	HL,0
	LD	DE,0
	RET
;
; =============================================================================
; GETPTR - Posicion exacta del puntero de archivo en bytes (PTR#ch)
;   Inputs: E = file channel
;  Outputs: DEHL = pointer (32-bit); 0 para canales TCP/UDP
; Destroys: A,B,C,D,E,H,L,F
; =============================================================================
GETPTR:
	CALL	FINDH			; B = handle
	BIT	7,B
	JR	NZ,NET_ZERO32
	LD	A,1
	LD	DE,0
	LD	HL,0
	LD	C,DOS_SEEK
	JP	DOS2_CALL
;
; =============================================================================
; PUTPTR - Mover puntero de archivo a posicion exacta (PTR#ch = DEHL)
;   Inputs: A = file channel, DEHL = new pointer (32-bit)
; Destroys: A,B,C,D,E,H,L,F
; =============================================================================
PUTPTR:
	PUSH	DE
	PUSH	HL
	LD	E,A
	CALL	FINDH			; B = handle
	POP	HL
	POP	DE
	BIT	7,B
	RET	NZ			; No aplica seek a sockets TCP/UDP
	XOR	A			; Metodo 0: desde el principio
	LD	C,DOS_SEEK
	CALL	DOS2_CALL
	OR	A
	RET	Z
	JP	DOSERR
;
; =============================================================================
; FINDH / FINDH_CHK - Resolver canal BBC BASIC (1..8) -> handle MSX-DOS 2 (B)
;   Inputs: E = canal (1..7 BASIC, 8 SPOOL/EXEC)
;  Outputs: B = handle MSX-DOS 2 (o 80h|slot), HL = ptr a HANDLES[slot], NZ si abierto
; =============================================================================
FINDH:
	CALL	FINDH_CHK
	RET	NZ
CHANER:
	LD	A,222
	CALL	EXTERR
	DEFM	"Invalid channel"
	DEFB	0
;
FINDH_CHK:
	LD	A,E
	OR	A
	RET	Z			; Canal 0 invalido -> Z
	CP	9
	JR	C,@FH_OK
	XOR	A			; Canal > 8 invalido -> Z
	RET
@FH_OK:
	AND	7			; Canal 8 -> indice 0; 1..7 -> 1..7
	LD	HL,HANDLES
	ADD	A,L
	LD	L,A
	JR	NC,@FH_NC
	INC	H
@FH_NC:
	LD	B,(HL)			; B = handle (0FFh si cerrado)
	LD	A,B
	CP	0FFH			; Z si cerrado, NZ si abierto
	RET
;
; =============================================================================
; MKPATH_BBC / MKPATH_RAW / MKPATH_TO:
; Extrae una ruta ASCIIZ (con soporte de subdirectorios y comillas) en PATHBUF
; (o en DE si se entra por MKPATH_TO).
;   - MKPATH_BBC: anade ".BBC" si no hay '.' tras el ultimo '' o ':'
;                 (si acaba en '.' solitario, ej "README.", quita el punto)
;   - MKPATH_RAW: copia la ruta tal cual sin anadir ".BBC" (CD, MD, RD, DIR)
;   Inputs: HL = puntero al texto de entrada
;  Outputs: HL = primer caracter no-espacio tras la ruta
;           A  = (HL)
; Destroys: A,B,C,D,E,H,L,F
; =============================================================================
MKPATH_BBC:
	LD	DE,PATHBUF
	LD	A,1			; 1 = anadir .BBC por defecto
	JR	MKPATH_GO
;
MKPATH_RAW:
	LD	DE,PATHBUF
MKPATH_RAW_TO:
	XOR	A			; 0 = ruta literal (sin .BBC)
	JR	MKPATH_GO
;
MKPATH_BBC_TO:
	LD	A,1
MKPATH_GO:
	LD	(PATH_DEFEXT),A
	CALL	SKIPSP
	XOR	A
	LD	(PATH_QUOTED),A
	LD	(PATH_HASDOT),A
	LD	A,(HL)
	CP	'"'
	JR	NZ,@MP_START
	INC	HL
	LD	A,1
	LD	(PATH_QUOTED),A
	CALL	SKIPSP
@MP_START:
	LD	B,0			; B = longitud escrita (max 60 para dejar sitio a .BBC+0)
	LD	C,0			; C = ultimo caracter escrito
@MP_LOOP:
	LD	A,(HL)
	CP	CR
	JR	Z,@MP_END_CR
	LD	A,(PATH_QUOTED)
	OR	A
	LD	A,(HL)
	JR	NZ,@MP_CHK_Q
	; Modo sin comillas: terminar en espacio, '=' o '"'
	CP	' '
	JP	Z,@MP_END
	CP	'='
	JP	Z,@MP_END
	CP	'"'
	JP	Z,@MP_END
	JR	@MP_STORE
@MP_CHK_Q:
	CP	'"'
	JR	NZ,@MP_STORE
	INC	HL			; Saltar comilla de cierre
	JP	@MP_END
@MP_END_CR:
	LD	A,(PATH_QUOTED)
	OR	A
	JP	Z,@MP_END
	LD	A,253
	CALL	EXTERR
	DEFM	"Bad string"
	DEFB	0
@MP_STORE:
	LD	A,B
	CP	60
	JR	C,@MP_DO_PUT
	INC	HL
	JP	@MP_LOOP
@MP_DO_PUT:
	LD	A,(HL)
	INC	HL
	CALL	UPPRC
	CP	'/'			; Aceptar '/' como separador y convertir a '\' (5Ch)
	JR	NZ,@MP_CHK_SEP
	LD	A,BSLASH
@MP_CHK_SEP:
	; Actualizar flag PATH_HASDOT
	CP	BSLASH
	JR	Z,@MP_RST_DOT
	CP	':'
	JR	Z,@MP_RST_DOT
	CP	'.'
	JR	NZ,@MP_PUT
	LD	C,A
	LD	A,1
	LD	(PATH_HASDOT),A
	LD	A,C
	JR	@MP_PUT
@MP_RST_DOT:
	LD	C,A
	XOR	A
	LD	(PATH_HASDOT),A
	LD	A,C
@MP_PUT:
	LD	(DE),A
	INC	DE
	LD	C,A			; Guardar ultimo caracter escrito
	INC	B
	JP	@MP_LOOP
;
@MP_END:
	LD	A,(PATH_DEFEXT)
	OR	A
	JP	Z,@MP_TERM
	LD	A,B
	OR	A
	JR	Z,@MP_TERM		; Cadena vacia
	LD	A,(PATH_HASDOT)
	OR	A
	JR	NZ,@MP_CHK_TRAIL
	; No habia '.' tras el ultimo '' o ':' -> anadir ".BBC" salvo si acaba en '' o ':'
	LD	A,C
	CP	BSLASH
	JP	Z,@MP_TERM
	CP	':'
	JP	Z,@MP_TERM
	LD	A,'.'
	LD	(DE),A
	INC	DE
	LD	A,'B'
	LD	(DE),A
	INC	DE
	LD	(DE),A
	INC	DE
	LD	A,'C'
	LD	(DE),A
	INC	DE
	JP	@MP_TERM
@MP_CHK_TRAIL:
	; Si termina en un unico '.' (ej "README."), quitarlo para extension vacia
	LD	A,C
	CP	'.'
	JP	NZ,@MP_TERM
	LD	A,B
	CP	2
	JR	C,@MP_TERM		; No tocar "." solo
	DEC	DE
	DEC	DE
	LD	A,(DE)
	INC	DE
	CP	'.'
	JR	NZ,@MP_TERM		; Quitamos el punto final (DE ya retrocedio 1)
	INC	DE			; Era ".." -> restaurar el punto
@MP_TERM:
	XOR	A
	LD	(DE),A			; Terminador NUL ASCIIZ
	JR	SKIPSP
;
SKIPSP:
	LD	A,(HL)
	CP	' '
	RET	NZ
	INC	HL
	JR	SKIPSP
;
; =============================================================================
; HEX - Read a hex string & convert to binary
;   Inputs: HL = text pointer
;  Outputs: HL = updated, DE = value, A = terminator
; =============================================================================
HEX:
	LD	DE,0
	CALL	SKIPSP
HEX1:
	LD	A,(HL)
	CALL	UPPRC
	CP	'0'
	JR	C,SKIPSP
	CP	'9'+1
	JR	C,HEX2
	CP	'A'
	JR	C,SKIPSP
	CP	'F'+1
	JR	NC,SKIPSP
	SUB	7
HEX2:
	AND	0FH
	EX	DE,HL
	ADD	HL,HL
	ADD	HL,HL
	ADD	HL,HL
	ADD	HL,HL
	EX	DE,HL
	OR	E
	LD	E,A
	INC	HL
	JR	HEX1
;
; =============================================================================
; OSCLI - Procesador de comandos '*' (MSX-DOS 2 / Nextor)
; =============================================================================
OSCLI:
	CALL	SKIPSP
	CP	CR
	RET	Z
	CP	'|'
	RET	Z
	CP	'.'
	JP	Z,DOT			; *.
	EX	DE,HL
	LD	HL,COMDS
OSCLI0:
	LD	A,(DE)
	CALL	UPPRC
	CP	(HL)
	JR	Z,OSCLI2
	JP	C,OSCLI_EXT
OSCLI1:
	BIT	7,(HL)
	INC	HL
	JR	Z,OSCLI1
	INC	HL
	INC	HL
	JR	OSCLI0
;
OSCLI2:
	PUSH	DE
OSCLI3:
	INC	DE
	INC	HL
	LD	A,(DE)
	CALL	UPPRC
	CP	'.'			; ABBREVIATED?
	JR	Z,OSCLI4
	XOR	(HL)
	JR	Z,OSCLI3
	CP	80H
	JR	Z,OSCLI4
	POP	DE
	JR	OSCLI1
;
OSCLI4:
	POP	AF
	INC	DE
OSCLI5:
	BIT	7,(HL)
	INC	HL
	JR	Z,OSCLI5
	LD	A,(HL)
	INC	HL
	LD	H,(HL)
	LD	L,A
	PUSH	HL
	EX	DE,HL
	JP	SKIPSP
;
; --- *ERA / *ERASE [ruta\]archivo (soporta comodines y rutas) ---
ERA:
	CALL	MKPATH_BBC
	CP	CR
	JP	NZ,HUH
	LD	DE,PATHBUF
	LD	C,DOS_DELETE
	CALL	DOS2_CALL
	OR	A
	RET	Z
	JP	DOSERR
;
; --- *RESET (vuelca buffers de disco MSX-DOS 2) ---
RES:
	CP	CR
	JP	NZ,HUH
	LD	B,0			; Todas las unidades
	LD	D,0			; Flush sin invalidar
	LD	C,DOS_FLUSH
	CALL	DOS2_CALL
	RET
;
; --- *DRIVE X[:] ---
DRV:
	CALL	SKIPSP
	CALL	UPPRC
	CP	'A'
	JP	C,HUH
	CP	'H'+1
	JP	NC,HUH
	SUB	'A'
	LD	E,A
	INC	HL
	LD	A,(HL)
	CP	':'
	JR	NZ,@DRV_CHK
	INC	HL
@DRV_CHK:
	CALL	SKIPSP
	CP	CR
	JP	NZ,HUH
	LD	C,DOS_SELDSK
	CALL	DOS2_CALL
	RET
;
; --- *CD / *CHDIR [ruta] (sin argumento muestra directorio actual) ---
CHDIR:
	CALL	SKIPSP
	CP	CR
	JR	Z,SHOWCD
	CALL	MKPATH_RAW
	CP	CR
	JP	NZ,HUH
	LD	DE,PATHBUF
	LD	C,DOS_CHDIR
	CALL	DOS2_CALL
	OR	A
	RET	Z
	JP	DOSERR
;
; --- *PWD / *CD (sin argumentos): imprime A:\RUTA\ACTUAL ---
SHOWCD:
	LD	C,DOS_CURDRV
	CALL	DOS2_CALL
	ADD	A,'A'
	CALL	OSWRCH
	LD	A,':'
	CALL	OSWRCH
	LD	A,BSLASH
	CALL	OSWRCH
	LD	B,0			; Unidad actual
	LD	DE,PATHBUF
	LD	C,DOS_GETCD
	CALL	DOS2_CALL
	OR	A
	JP	NZ,DOSERR
	LD	HL,PATHBUF
	CALL	PRZ
	JP	CRLF
;
; --- *MD / *MKDIR ruta ---
MKDIR:
	CALL	MKPATH_RAW
	CP	CR
	JP	NZ,HUH
	LD	A,(PATHBUF)
	OR	A
	JP	Z,HUH
	LD	DE,PATHBUF
	XOR	A
	LD	B,10H			; Atributo 10h = Subdirectorio (no devuelve handle)
	LD	C,DOS_CREATE
	CALL	DOS2_CALL
	OR	A
	RET	Z
	JP	DOSERR
;
; --- *RD / *RMDIR ruta ---
RMDIR:
	CALL	MKPATH_RAW
	CP	CR
	JP	NZ,HUH
	LD	A,(PATHBUF)
	OR	A
	JP	Z,HUH
	LD	DE,PATHBUF
	LD	C,DOS_DELETE
	CALL	DOS2_CALL
	OR	A
	RET	Z
	JP	DOSERR
;
; --- *REN / *RENAME: soporta tanto *REN nuevo=viejo (BBC) como *REN viejo nuevo (DOS) ---
REN:
	LD	DE,PATHBUF
	CALL	MKPATH_BBC_TO
	CP	'='
	JR	Z,@REN_EQ
	CP	CR
	JP	Z,HUH
	; Formato MSX-DOS: *REN viejo nuevo (PATHBUF=viejo, PATHBUF2=nuevo)
	LD	DE,PATHBUF2
	CALL	MKPATH_BBC_TO
	CP	CR
	JP	NZ,HUH
	LD	DE,PATHBUF		; DE = ruta antigua
	LD	HL,PATHBUF2		; HL = nombre nuevo
	JR	@REN_EXEC
@REN_EQ:
	; Formato BBC BASIC: *REN nuevo=viejo (PATHBUF=nuevo, PATHBUF2=viejo)
	INC	HL
	LD	DE,PATHBUF2
	CALL	MKPATH_BBC_TO
	CP	CR
	JP	NZ,HUH
	LD	DE,PATHBUF2		; DE = ruta antigua
	LD	HL,PATHBUF		; HL = nombre nuevo
@REN_EXEC:
	LD	C,DOS_RENAME
	CALL	DOS2_CALL
	OR	A
	RET	Z
	JP	DOSERR
;
OSCLI_EXT:
	; Delegar comandos '*' desconocidos a DOS.LIB (EXTBIO ID=155, E=1)
	LD	A,(HOKVLD)
	BIT	0,A
	JR	Z,HUH
	CALL	DOS_SYNC_HOOK		; Registrar CAP_FLAG/BDOS0 una sola vez (SP ya en P3)
	LD	HL,DSKBUF		; Copiar linea a 0080h (Pagina 0, visible para DOS.LIB)
	LD	B,126
@OCE_CP:
	LD	A,(DE)
	CP	CR
	JR	Z,@OCE_END
	LD	(HL),A
	INC	HL
	INC	DE
	DJNZ	@OCE_CP
@OCE_END:
	LD	(HL),0
	PUSH	IX
	PUSH	IY
	LD	HL,DSKBUF
	LD	BC,BDOS0
	LD	DE,09B01H		; D=155 (DOS.LIB), E=1 (DOS_OSCLI)
	LD	A,0FFH			; Centinela != 0 si DOS.LIB no esta cargado
	CALL	EXTBIO
	POP	IY
	POP	IX
	OR	A			; A=0 -> ejecutado por DOS.LIB; !=0 -> desconocido/no cargado
	RET	Z
HUH:
	LD	A,254
	CALL	EXTERR
	DEFM	"Bad command"
	DEFB	0
;
; --- SAVLOD / SAVLOD2: parsea start end o start +len ---
SAVLOD:
	CALL	HEX			; DE = start
SAVLOD2:
	CP	'+'
	PUSH	AF
	PUSH	DE			; Guardar start
	JR	NZ,SAVLO1
	INC	HL
SAVLO1:
	CALL	HEX			; DE = end o length
	CP	CR
	JP	NZ,HUH
	EX	DE,HL			; HL = end o length
	POP	DE			; DE = start
	POP	AF			; Z si '+'
	RET	Z
	OR	A
	SBC	HL,DE			; HL = end - start
	RET	NZ
	JP	HUH
;
; =============================================================================
; *DIR / *. [ruta|patron] - Listado nativo MSX-DOS 2 con <DIR> y comodines
; Formato: 2 columnas x 19 chars (38 cols max, limpio en 40 y 80 columnas)
; =============================================================================
DOT:
	INC	HL
DIR:
	CALL	MKPATH_RAW
	CP	CR
	JP	NZ,HUH
	; Si esta vacio -> "*.*"
	LD	HL,PATHBUF
	LD	A,(HL)
	OR	A
	JR	NZ,@DIR_NONEMPTY
	LD	A,1
	LD	(DIR_WILD),A
	CALL	@DIR_SET_ALL
	JR	@DIR_SEARCH
@DIR_NONEMPTY:
	; Buscar fin de cadena y comprobar si hay '*' o '?' o acaba en '' / ':'
	XOR	A
	LD	(DIR_WILD),A
	LD	C,0			; C = ultimo caracter
@DIR_SCAN_P:
	LD	A,(HL)
	OR	A
	JR	Z,@DIR_SCAN_END
	LD	C,A
	CP	'*'
	JR	Z,@DIR_MKW
	CP	'?'
	JR	NZ,@DIR_SCAN_N
@DIR_MKW:
	LD	A,1
	LD	(DIR_WILD),A
@DIR_SCAN_N:
	INC	HL
	JR	@DIR_SCAN_P
@DIR_SCAN_END:
	LD	A,C
	CP	BSLASH
	JR	Z,@DIR_APP_ALL
	CP	':'
	JR	NZ,@DIR_SEARCH
@DIR_APP_ALL:
	CALL	@DIR_SET_ALL
	LD	A,1
	LD	(DIR_WILD),A
@DIR_SEARCH:
	LD	DE,PATHBUF
	LD	B,10H			; Archivos normales + subdirectorios
	LD	IX,FIBBUF
	LD	C,DOS_FFIRST
	CALL	DOS2_CALL_IX
	CP	ERR_NOFIL
	JP	Z,CRLF
	OR	A
	JP	NZ,DOSERR
	; Si no habia comodines y lo encontrado es un directorio (ej: *DIR LIBS),
	; expandir a "LIBS\*.*" para listar su contenido directamente.
	LD	A,(DIR_WILD)
	OR	A
	JR	NZ,@DIR_LIST
	LD	A,(FIBBUF+14)
	BIT	4,A
	JR	Z,@DIR_LIST
	; Anadir "\*.*" al final de PATHBUF
	LD	HL,PATHBUF
@DIR_FIND0:
	LD	A,(HL)
	OR	A
	JR	Z,@DIR_ADD_SL
	INC	HL
	JR	@DIR_FIND0
@DIR_ADD_SL:
	LD	(HL),BSLASH
	INC	HL
	CALL	@DIR_SET_ALL
	LD	A,1
	LD	(DIR_WILD),A
	JR	@DIR_SEARCH
;
@DIR_SET_ALL:
	LD	(HL),'*'
	INC	HL
	LD	(HL),'.'
	INC	HL
	LD	(HL),'*'
	INC	HL
	LD	(HL),0
	RET
;
@DIR_LIST:
	LD	B,2			; 2 columnas por linea
@DIR_LOOP:
	CALL	LTRAP			; Permite cancelar con ESC
	PUSH	BC
	; Imprimir nombre desde FIBBUF+1 rellenado a 12 caracteres
	LD	HL,FIBBUF+1
	LD	C,12
@DIR_PRN:
	LD	A,(HL)
	OR	A
	JR	Z,@DIR_PAD
	CALL	OSWRCH
	INC	HL
	DEC	C
	JR	NZ,@DIR_PRN
	JR	@DIR_ATTR
@DIR_PAD:
	LD	A,' '
	CALL	OSWRCH
	DEC	C
	JR	NZ,@DIR_PAD
@DIR_ATTR:
	; Marca '*' si es solo lectura (bit 0 de FIB+14)
	LD	A,(FIBBUF+14)
	BIT	0,A
	LD	A,' '
	JR	Z,@DIR_RO_OK
	LD	A,'*'
@DIR_RO_OK:
	CALL	OSWRCH
	; Mostrar "<DIR>" si bit 4 activo, o 5 espacios
	LD	A,(FIBBUF+14)
	BIT	4,A
	LD	HL,@DIR_TAG
	JR	NZ,@DIR_TAG_PR
	LD	HL,@DIR_SPC
@DIR_TAG_PR:
	CALL	PRZ
	POP	BC
	DEC	B
	JR	Z,@DIR_NL
	LD	A,' '
	CALL	OSWRCH
	JR	@DIR_NEXT
@DIR_NL:
	CALL	CRLF
	LD	B,2
@DIR_NEXT:
	PUSH	BC
	LD	IX,FIBBUF
	LD	C,DOS_FNEXT
	CALL	DOS2_CALL_IX
	POP	BC
	OR	A
	JP	Z,@DIR_LOOP
	LD	A,B
	CP	2
	RET	Z
	JP	CRLF
;
@DIR_TAG:	DEFM	"<DIR>"
	DEFB	0
@DIR_SPC:	DEFM	"     "
	DEFB	0
;
; PRZ - Imprimir cadena ASCIIZ apuntada por HL
PRZ:
	LD	A,(HL)
	OR	A
	RET	Z
	CALL	OSWRCH
	INC	HL
	JR	PRZ
;
; =============================================================================
; *OPT / RESET / *EXEC / *SPOOL / *HELP / *ESC
; =============================================================================
OPT:
	CALL	HEX
	LD	A,E
	AND	3
SETOPT:
	LD	(OPTVAL),A
	RET
;
RESET:
	XOR	A
	JR	SETOPT
;
EXEC:
	LD	A,00000001B		; *EXEC
	DEFB	1			; SKIP 2 BYTES (LD BC)
SPOOL:
	LD	A,00000010B		; *SPOOL
	PUSH	AF
	PUSH	HL
	CALL	SESHUT			; Cerrar SPOOL/EXEC anterior
	POP	HL
	POP	BC
	LD	A,(HL)
	CP	CR			; Sin argumento = solo cerrar
	RET	Z
	PUSH	BC
	LD	A,B
	RRA				; Carry=1 para EXEC, Carry=0 para SPOOL
	CALL	OPENIT
	POP	DE			; D = mascara bit (1=EXEC, 2=SPOOL)
	RET	Z			; No se pudo abrir
	LD	A,B
	LD	(HANDLES),A		; Guardar handle en HANDLES[0] (canal 8)
	LD	A,(FLAGS)
	OR	D
	LD	(FLAGS),A
	RET
;
UPPRC:
	AND	7FH
	CP	'`'
	RET	C
	CP	'z'+1
	RET	NC
	AND	5FH			; CONVERT TO UPPER CASE (solo a..z)
	RET
;
HELP:
	LD	B,32
	LD	HL,VERMSG
	JP	PTEXT
;
ESCCTL:
	LD	A,(HL)
	CALL	UPPRC
	CP	'O'
	JR	NZ,ESCC1
	INC	HL
ESCC1:
	CALL	HEX
	LD	A,E
	OR	A
	LD	HL,FLAGS
	RES	6,(HL)			; ENABLE ESCAPE
	RET	Z
	SET	6,(HL)			; DISABLE ESCAPE
	RET
;
; --- Tabla de comandos '*' (ESTRICTAMENTE EN ORDEN ALFABETICO) ---
COMDS:
	DEFM	"BY"
	DEFB	'E'+80H
	DEFW	BYE
	DEFM	"C"
	DEFB	'D'+80H
	DEFW	CHDIR
	DEFM	"CHDI"
	DEFB	'R'+80H
	DEFW	CHDIR
	DEFM	"DI"
	DEFB	'R'+80H
	DEFW	DIR
	DEFM	"DRIV"
	DEFB	'E'+80H
	DEFW	DRV
	DEFM	"ERAS"
	DEFB	'E'+80H
	DEFW	ERA
	DEFM	"ER"
	DEFB	'A'+80H
	DEFW	ERA
	DEFM	"ES"
	DEFB	'C'+80H
	DEFW	ESCCTL
	DEFM	"EXE"
	DEFB	'C'+80H
	DEFW	EXEC
	DEFM	"HEL"
	DEFB	'P'+80H
	DEFW	HELP
	DEFM	"LOA"
	DEFB	'D'+80H
	DEFW	STLOAD
	DEFM	"M"
	DEFB	'D'+80H
	DEFW	MKDIR
	DEFM	"MKDI"
	DEFB	'R'+80H
	DEFW	MKDIR
	DEFM	"OP"
	DEFB	'T'+80H
	DEFW	OPT
	DEFM	"PW"
	DEFB	'D'+80H
	DEFW	SHOWCD
	DEFM	"QUI"
	DEFB	'T'+80H
	DEFW	BYE
	DEFM	"R"
	DEFB	'D'+80H
	DEFW	RMDIR
	DEFM	"RENAM"
	DEFB	'E'+80H
	DEFW	REN
	DEFM	"RE"
	DEFB	'N'+80H
	DEFW	REN
	DEFM	"RESE"
	DEFB	'T'+80H
	DEFW	RES
	DEFM	"RMDI"
	DEFB	'R'+80H
	DEFW	RMDIR
	DEFM	"SAV"
	DEFB	'E'+80H
	DEFW	STSAVE
	DEFM	"SPOO"
	DEFB	'L'+80H
	DEFW	SPOOL
	DEFM	"TYP"
	DEFB	'E'+80H
	DEFW	TYPE
	DEFB	0FFH
;
PTEXT:
	LD	A,(HL)
	AND	7FH
	INC	HL
	CALL	OSWRCH
	DJNZ	PTEXT
	RET
;
; =============================================================================
; OSINIT - Inicializa tabla de handles MSX-DOS 2 y copia linea de comandos
;   Outputs: DE = initial HIMEM (top of RAM, page aligned)
;            HL = initial PAGE (USER)
;            Z-flag reset = AUTO-RUN (comando en 0080h copiado a ACCS)
; Destroys: A,B,C,D,E,H,L,F
; =============================================================================
OSINIT:
	; Inicializar HANDLES[0..7] = 0FFh (cerrados)
	LD	A,0FFH
	LD	B,8
	LD	HL,HANDLES
@INI_H:
	LD	(HL),A
	INC	HL
	DJNZ	@INI_H
	; Limpiar FLAGS, INKEY, EDPTR, OPTVAL
	XOR	A
	LD	B,VARLEN
	LD	HL,FLAGS
@INI_V:
	LD	(HL),A
	INC	HL
	DJNZ	@INI_V
	; Guardar y silenciar FNKSTR (F1..F10) para evitar inyeccion en KEYBUF
	; (NO llamar a EXTBIO aqui: en COLD, SP apunta a STAVAR en Pagina 1)
	CALL	MUTE_FNKSTR
	XOR	A
	LD	B,A			; B=0 para LDIR tras leer C=(0080h)
	; Copiar argumento de linea de comandos (0080h) a ACCS preservando Z-flag
	LD	DE,ACCS
	LD	HL,DSKBUF
	LD	C,(HL)
	INC	HL
	CP	C			; A=0, B=0 -> Z=1 si sin args, Z=0 si AUTO-RUN
	JR	Z,NOBOOT
	LDIR				; LDIR preserva Z-flag en Z80!
NOBOOT:
	EX	DE,HL
	LD	(HL),CR
	LD	DE,(6)			; DE = HIMEM
	LD	E,A			; Alineado a pagina (A=0)
	LD	HL,USER
	RET
;
;
;TRAP - Test ESCAPE flag & abort if set;
;       every 20th call, test for keypress.
; Destroys: A,H,L,F
;
;LTRAP - Test ESCAPE flag & abort if set.
; Destroys: A,F
;
TRAP:	LD	HL,TRPCNT
	DEC	(HL)
	CALL	Z,TEST20	;TEST KEYBOARD
LTRAP:	LD	A,(FLAGS)	;ESCAPE FLAG
	OR	A		;TEST
	RET	P
ABORT:	XOR	A
	LD	(CAP_FLAG),A	; Salir de captura silenciosa si se pulsa ESC
	LD	HL,FLAGS	;ACKNOWLEDGE
	RES	7,(HL)		;ESCAPE
	JP	ESCAPE		;AND ABORT
;
;TEST - Sample for ESCape & CTRL/S. If ESCape
;       pressed set ESCAPE flag & return.
; Destroys: A,F
;
TEST20:	LD	(HL),20
TEST:	LD	A,(NEWKEY+7)	; Comprobar tecla STOP de MSX (fila 7, bit 4 = 0)
	BIT	4,A
	JR	Z,PAUSE_STOP
	PUSH	DE
	LD	A,06H
	LD	E,0FFH
	CALL	BDOS0
	POP	DE
	OR	A
	RET	Z
	CP	'S' & 1FH	; PAUSE DISPLAY (CTRL+S)?
	JP	Z,OSRDCH
	CP	ESC
	JP	Z,ESCSET
	LD	(INKEY),A
	RET
;
PAUSE_STOP:
	; Esperar a soltar STOP antes de pausar para evitar rebotes
	LD	A,(NEWKEY+7)
	BIT	4,A
	JR	Z,PAUSE_STOP
	JP	OSRDCH		; Pausar hasta pulsar cualquier tecla (o ESC)
;
;OSRDCH - Read from the current input stream (keyboard).
;  Outputs: A = character
; Destroys: A,F
;
FNKSTR		EQU	0F87FH		; Tabla BIOS de 10 teclas de funcion (16 B c/u)
PUTPNT		EQU	0F3F8H		; Puntero escritura buffer teclado BIOS
GETPNT		EQU	0F3FAH		; Puntero lectura buffer teclado BIOS

; MUTE_FNKSTR / RESTORE_FNKSTR: guarda y silencia primer byte de F1..F10 en BIOS
MUTE_FNKSTR:
	XOR	A			; A=0 -> guardar y silenciar
	JR	FNK_GO
RESTORE_FNKSTR:
	PUSH	AF
	LD	A,1			; A=1 -> restaurar
	CALL	FNK_GO
	POP	AF
	RET
FNK_GO:
	PUSH	BC
	PUSH	DE
	PUSH	HL
	LD	C,A			; C=0 mute, C=1 restore
	LD	HL,FNKSTR
	LD	DE,OLD_FNKSTR
	LD	B,10
@FNK_LP:
	LD	A,C
	OR	A
	JR	NZ,@FNK_RS
	LD	A,(HL)
	LD	(DE),A
	LD	(HL),0
	JR	@FNK_NX
@FNK_RS:
	LD	A,(DE)
	LD	(HL),A
@FNK_NX:
	INC	DE
	LD	A,L
	ADD	A,16
	LD	L,A
	JR	NC,@FNK_NC
	INC	H
@FNK_NC:
	DJNZ	@FNK_LP
	POP	HL
	POP	DE
	POP	BC
	RET

; SCAN_FKEY: Escanea F1..F5 (+ SHIFT para F6..F10) directamente en NEWKEY+6/7
; Salida: Carry=1 y A=0..9 si hay tecla F pulsada; Carry=0 si ninguna
SCAN_FKEY:
	LD	A,(NEWKEY+6)
	LD	C,A			; C = fila 6 (bit0=SHIFT, bit5=F1, bit6=F2, bit7=F3)
	BIT	5,A
	LD	A,0
	JR	Z,@SF_HIT
	BIT	6,C
	LD	A,1
	JR	Z,@SF_HIT
	BIT	7,C
	LD	A,2
	JR	Z,@SF_HIT
	LD	A,(NEWKEY+7)		; Fila 7 (bit0=F4, bit1=F5)
	BIT	0,A
	LD	A,3
	JR	Z,@SF_HIT
	LD	A,(NEWKEY+7)
	BIT	1,A
	LD	A,4
	JR	Z,@SF_HIT
	OR	A			; Carry = 0 (ninguna tecla F)
	RET
@SF_HIT:
	BIT	0,C			; SHIFT pulsado -> F6..F10 (+5)
	JR	NZ,@SF_OK
	ADD	A,5
@SF_OK:
	SCF				; Carry = 1
	RET

; WAIT_FKEY_REL: Espera a que se suelten todas las teclas F1..F5 (antirebote)
WAIT_FKEY_REL:
	LD	A,(NEWKEY+6)
	AND	0E0H			; Bits 5, 6, 7 = F1, F2, F3
	CP	0E0H
	JR	NZ,WAIT_FKEY_REL
	LD	A,(NEWKEY+7)
	AND	03H			; Bits 0, 1 = F4, F5
	CP	03H
	JR	NZ,WAIT_FKEY_REL
	RET

KEYGET:	; Comprobar si estamos en modo edicion (CURLIN=0, AUTONO=0, sin *EXEC)
	LD	A,(FLAGS)
	RRA
	JR	C,@KG_NORM		; *EXEC activo -> lectura normal
	LD	A,(CURLIN)
	LD	B,A
	LD	A,(CURLIN+1)
	OR	B
	JR	NZ,@KG_NORM		; Programa en ejecucion (INPUT) -> lectura normal
	LD	A,(AUTONO)
	LD	B,A
	LD	A,(AUTONO+1)
	OR	B
	JR	NZ,@KG_NORM		; Modo AUTO activo -> lectura normal

@KG_EDIT_LP:
	CALL	SCAN_FKEY
	JR	NC,@KG_POLL_KEY
	; Tecla de funcion F1..F10 detectada en modo edicion (A = 0..9)
	PUSH	AF
	CALL	WAIT_FKEY_REL
	DI
	LD	DE,(GETPNT)		; Vaciar buffer teclado BIOS por seguridad
	LD	(PUTPNT),DE
	EI
	POP	AF
	CALL	SWITCH_EDIT_CONTEXT
	JR	C,@KG_EDIT_LP		; No existe libreria N -> ignorar sin perder linea
	; Contexto cambiado: salir limpiamente de OSLINE con linea vacia a CLOOP
	POP	DE			; Descartar retorno a OSWAIT/LIMIT
	LD	L,0			; HL = ACCS (inicio buffer OSLINE)
	LD	(HL),CR
	XOR	A
	RET				; Retorna directo desde OSLINE a CLOOP

@KG_POLL_KEY:
	PUSH	HL
	LD	HL,0
	CALL	OSKEY
	POP	HL
	JR	NC,@KG_EDIT_LP
	LD	B,(IX-12)		; SCREEN WIDTH
	JR	@KG_CHK224

@KG_NORM:
	LD	B,(IX-12)		; SCREEN WIDTH
	CALL	OSRDCH
@KG_CHK224:
	CP	224
	RET	NZ
	CALL	OSRDCH
	SUB	65
	RET
;

OSRDCH:	LD	A,(FLAGS)
	RRA			;*EXEC ACTIVE?
	JR	C,EXECIN
	PUSH	HL
	SBC	HL,HL		;HL=0
	CALL	OSKEY
	POP	HL
	RET	C
	JR	OSRDCH
;
;EXECIN - Read byte from EXEC file
;  Outputs: A = byte read
; Destroys: A,F
;
EXECIN:	PUSH	BC		;SAVE REGISTERS
	PUSH	DE
	PUSH	HL
	LD	E,8		;SPOOL/EXEC CHANNEL
	LD	HL,FLAGS
	RES	0,(HL)
	CALL	OSBGET
	SET	0,(HL)
	JR	NC,EXECIN1
	CALL	SESHUT		;END EXEC IF EOF
	POP	HL
	POP	DE
	POP	BC
	JR	OSRDCH		;RESUME KEYBOARD INPUT
EXECIN1:	POP	HL		;RESTORE REGISTERS
	POP	DE
	POP	BC
	RET
;
;
;OSKEY - Read key with time-limit (HL >= 0) or direct NEWKEY scan (HL < 0).
;   Inputs: HL >= 0 -> time limit (centiseconds)
;           HL < 0  -> -1..-128 (BBC BASIC key code) or -129..-216 (MSX matrix)
;  Outputs: Carry reset if time-out / key not pressed
;           Carry set if pressed (A = ASCII for HL>=0, A = FFh for HL<0)
; Destroys: A,H,L,F (preserves BC, DE, IX, IY)
;
NEWKEY		EQU	0FBE5H		; Matriz de teclado MSX (11 filas en Pagina 3)
CALSLT		EQU	001CH		; Llamada inter-slot a ROM BIOS
EXPTBL		EQU	0FCC1H		; Tabla de slots (byte 0 = slot ROM BIOS)
SCRMOD		EQU	0FCAFH		; Modo de pantalla actual (0=S0 texto, 1=S1 texto)
LINLEN		EQU	0F3B0H		; Ancho logico de linea (29/32, 39/40, 79/80)
NAMBAS		EQU	0F922H		; Base Name Table activa en VRAM (0000h S0, 1800h S1)
CSRY		EQU	0F3DCH		; Fila actual del cursor (1..24)
RG0SAV		EQU	0F3DFH		; Copia VDP R#0 (bit 2 = M4: 0=40 col, 1=80 col)
CHPUT		EQU	00A2H		; Salida de caracter / ESC en ROM BIOS
VDP_DATA	EQU	98H		; Puerto de datos VRAM del VDP (V9938/V9958)
VDP_CTRL	EQU	99H		; Puerto de control del VDP (V9938/V9958)

;
OSKEY:	BIT	7,H			; Argumento negativo: INKEY(-n)?
	JR	NZ,OSKEY_NEG
	PUSH	HL
	LD	HL,INKEY
	LD	A,(HL)
	LD	(HL),0
	POP	HL
	OR	A
	SCF
	RET	NZ
	PUSH	DE
	CALL	GETKEY
	POP	DE
	RET	NC
	CP	ESC
	SCF
	RET	NZ
ESCSET:	PUSH	HL
	LD	HL,FLAGS
	BIT	6,(HL)		;ESC DISABLED?
	JR	NZ,ESCDIS
	SET	7,(HL)		;SET ESCAPE FLAG
ESCDIS:	POP	HL
	RET
;
; --- Escaneo rapido multitecla directo desde NEWKEY (0FBE5h..0FBEFh) ---
OSKEY_NEG:
	LD	A,H
	INC	A			; Solo valido H = FFh (-1..-256)
	JR	NZ,@OKN_FALSE
	LD	A,L
	OR	A			; -256 -> no mapeado
	JR	Z,@OKN_FALSE
	BIT	7,A			; 80h..FFh -> rango BBC BASIC (-1..-128)
	JR	Z,@OKN_MSX_RAW
	; Rango estandar BBC BASIC (-1..-128): indice = ~L (0..127)
	CPL
	PUSH	DE
	LD	E,A
	LD	D,0
	LD	HL,MSX_INKEY_TBL
	ADD	HL,DE
	LD	A,(HL)
	POP	DE
	CP	0FFH
	JR	Z,@OKN_FALSE
	JR	@OKN_SCAN
@OKN_MSX_RAW:
	; Rango directo matriz MSX (-129..-216): indice = 7Fh - L = fila*8 + bit (0..87)
	NEG
	ADD	A,7FH
	CP	88			; 11 filas x 8 bits = 88 teclas fisicas
	JR	NC,@OKN_FALSE
@OKN_SCAN:
	PUSH	BC
	PUSH	DE
	LD	C,A
	AND	07H
	LD	E,A
	LD	D,0
	LD	HL,MSX_BIT_MASK
	ADD	HL,DE
	LD	B,(HL)			; B = 1 << bit
	LD	A,C
	RRCA
	RRCA
	RRCA
	AND	0FH			; A = fila MSX (0..10)
	LD	E,A
	LD	HL,NEWKEY
	ADD	HL,DE
	LD	A,(HL)			; Lectura directa NEWKEY (0 = tecla pulsada)
	AND	B
	POP	DE
	POP	BC
	JR	Z,@OKN_TRUE
@OKN_FALSE:
	XOR	A			; A = 0, Carry = 0 (no pulsada)
	RET
@OKN_TRUE:
	LD	A,0FFH
	SCF				; A = FFh, Carry = 1 (pulsada)
	RET
;
MSX_BIT_MASK:
	DEFB	01H, 02H, 04H, 08H, 10H, 20H, 40H, 80H
;
; Tabla BBC BASIC INKEY(-1..-128) -> (fila_MSX << 3) | bit_MSX (FFh = no mapeada)
MSX_INKEY_TBL:
	; -1..-16:   SHIFT, CTRL
	DEFB	30H, 31H, 0FFH,0FFH,0FFH,0FFH,0FFH,0FFH,0FFH,0FFH,0FFH,0FFH,0FFH,0FFH,0FFH,0FFH
	; -17..-32:  Q, 3, 4, 5, F4, 8, F7, -, =, LEFT
	DEFB	26H, 03H, 04H, 05H, 38H, 08H, 0FFH,0AH, 0BH, 44H, 0FFH,0FFH,0FFH,0FFH,0FFH,0FFH
	; -33..-48:  F0, W, E, T, 7, I, 9, 0, \, DOWN
	DEFB	0FFH,2CH, 1AH, 29H, 07H, 1EH, 09H, 00H, 0CH, 46H, 0FFH,0FFH,0FFH,0FFH,0FFH,0FFH
	; -49..-64:  1, 2, D, R, 6, U, O, P, [, UP
	DEFB	01H, 02H, 19H, 27H, 06H, 2AH, 24H, 25H, 0DH, 45H, 0FFH,0FFH,0FFH,0FFH,0FFH,0FFH
	; -65..-80:  CAPS, A, X, F, Y, J, K, `, ', RETURN
	DEFB	33H, 16H, 2DH, 1BH, 2EH, 1FH, 20H, 11H, 10H, 3FH, 0FFH,0FFH,0FFH,0FFH,0FFH,0FFH
	; -81..-96:  GRAPH, S, C, G, H, N, L, ;, ], BS
	DEFB	32H, 28H, 18H, 1CH, 1DH, 23H, 21H, 0FH, 0EH, 3DH, 0FFH,0FFH,0FFH,0FFH,0FFH,0FFH
	; -97..-112: TAB, Z, SPACE, V, B, M, ,, ., /, HOME, INS, DEL
	DEFB	3BH, 2FH, 40H, 2BH, 17H, 22H, 12H, 13H, 14H, 41H, 42H, 43H, 0FFH,0FFH,0FFH,0FFH
	; -113..-128: ESC, F1, F2, F3, F5, F6, F8, F9, \, RIGHT
	DEFB	3AH, 35H, 36H, 37H, 39H, 0FFH,0FFH,0FFH,0CH, 47H, 0FFH,0FFH,0FFH,0FFH,0FFH,0FFH
;
;OSWRCH - Write a character to console output.
;   Inputs: A = character.
; Destroys: Nothing
;
OSWRCH:	
	PUSH	AF
	PUSH	DE
	PUSH	HL
	LD	E,A
	CALL	TEST
	CALL	EDPUT
	LD	A,E
	CP	14			; VDU 14: Activar modo paginado
	JR	Z,@PAGE_ON
	CP	15			; VDU 15: Desactivar modo paginado
	JR	Z,@PAGE_OFF
	CP	12			; VDU 12 (CLS): Reiniciar contador de lineas
	JR	Z,@PAGE_RST
	CP	LF			; Salto de linea: descontar si paginado activo
	JR	NZ,@WRCH_DONE
	LD	A,(PAGEMODE)
	OR	A
	JR	Z,@WRCH_DONE
	LD	HL,PAGECNT
	DEC	(HL)
	JR	NZ,@WRCH_DONE
	LD	(HL),22			; Recargar (22 lineas por pantalla)
	CALL	OSRDCH			; Pausar hasta pulsar cualquier tecla
	JR	@WRCH_DONE
@PAGE_ON:
	LD	A,1
	LD	(PAGEMODE),A
@PAGE_RST:
	LD	A,22
	LD	(PAGECNT),A
	JR	@WRCH_DONE
@PAGE_OFF:
	XOR	A
	LD	(PAGEMODE),A
@WRCH_DONE:
	POP	HL
	POP	DE
	POP	AF
	RET
;
EDPUT:	LD	A,(FLAGS)
	BIT	3,A
	JR	Z,WRCH
	LD	A,E
	CP	' '
	RET	C
	LD	HL,(EDPTR)
	LD	(HL),E
	INC	L
	RET	Z
	LD	(EDPTR),HL
	RET
;
PROMPT:	LD	E,'>'
WRCH:	LD	A,(CAP_FLAG)	; 0=OFF, 1=TEE, 2=SILENT (DOS.LIB)
	OR	A
	JR	Z,@WRCH_GO
	PUSH	BC
	PUSH	DE
	PUSH	HL
	PUSH	IX
	PUSH	IY
	LD	A,E			; A = caracter a capturar
	LD	DE,09B0FH		; D=155 (DOS.LIB), E=15 (DOS_CAP_PUTC)
	CALL	EXTBIO
	POP	IY
	POP	IX
	POP	HL
	POP	DE
	POP	BC
	LD	A,(CAP_FLAG)
	CP	2
	RET	Z			; Modo silencioso: no imprimir en pantalla
@WRCH_GO:	LD	A,(OPTVAL)	;FAST ENTRY
	ADD	A,3
	CP	3
	JR	NZ,WRCH1
	ADD	A,E
	LD	A,2
	JR	C,WRCH1
	LD	A,6
WRCH1:	CALL	BDOS0
	LD	HL,FLAGS
	BIT	2,(HL)
	LD	A,5		;PRINTER O/P
	CALL	NZ,BDOS0
	BIT	1,(HL)	;SPOOLING?
	RET	Z
	RES	1,(HL)
	LD	A,E		;BYTE TO WRITE
	LD	E,8		;SPOOL/EXEC CHANNEL
	PUSH	BC
	CALL	OSBPUT
	POP	BC
	SET	1,(HL)
	RET
;
TOGGLE:	LD	BC,0
	LD	A,(FLAGS)
	XOR	00000100B
	LD	(FLAGS),A
	RET
;
INSERT:	LD	A,(FLAGS)
	XOR	00010000B
	LD	(FLAGS),A
	RET
;
;OSLINE - Read/edit a complete line, terminated by CR.
;   Inputs: HL addresses destination buffer.
;           (L=0)
;  Outputs: Buffer filled, terminated by CR.
;           A=0.
; Destroys: A,B,C,D,E,H,L,F
;
DOS_SYNC_HOOK:
	; Registra CAP_FLAG y BDOS0 en DOS.LIB una unica vez cuando SP ya esta en P3
	LD	A,(DOS_HOOKED)
	OR	A
	RET	NZ
	INC	A
	LD	(DOS_HOOKED),A
	LD	A,(HOKVLD)
	BIT	0,A
	RET	Z
	PUSH	BC
	PUSH	DE
	PUSH	HL
	PUSH	IX
	PUSH	IY
	XOR	A
	LD	HL,CAP_FLAG
	LD	BC,BDOS0
	LD	DE,09B0BH		; D=155 (DOS.LIB), E=11 (HOOK_INIT)
	CALL	EXTBIO
	POP	IY
	POP	IX
	POP	HL
	POP	DE
	POP	BC
	RET
;
OSLINE:	CALL	DOS_SYNC_HOOK		; Sincronizar DOS.LIB al entrar en modo interactivo
	LD	A,22
	LD	(PAGECNT),A
	LD	IX, KEY_TAB_END
	LD	A,(FLAGS)
	BIT	3,A		;EDIT MODE?
	JR	Z,OSLIN1
	RES	3,A
	LD	(FLAGS),A
	LD	HL,(EDPTR)
	CP	L
OSLIN1:	LD	A,CR
	LD	(HL),A
	CALL	NZ,OSWRCH
	LD	L,0
	LD	C,L		;REPEAT FLAG
	JR	Z,OSWAIT	;SUPPRESS UNWANTED SPACE
UPDATE:	LD	B,0
UPD1:	LD	A,(HL)
	INC	B
	INC	HL
	CP	CR
	PUSH	AF
	PUSH	HL
	LD	E,A
	CALL	NZ,WRCH		;FAST WRCH
	POP	HL
	POP	AF
	JR	NZ,UPD1
	LD	A,' '
	CALL	OSWRCH
	LD	E,BS
UPD2:	PUSH	HL
	CALL	WRCH		;FAST WRCH
	POP	HL
	DEC	HL
	DJNZ	UPD2
OSWAIT:	LD	A,C
	DEC	B
	JR	Z,LIMIT
	OR	A		;REPEAT COMMAND?
LIMIT:	CALL	Z,KEYGET	;READ KEYBOARD
	LD	C,A		;SAVE FOR REPEAT
	LD	DE,OSWAIT	;RETURN ADDRESS
	PUSH	DE
	LD	A,(FLAGS)
	OR	A		;TEST FOR ESCAPE
	LD	A,C
	JP	M,OSEXIT
	CP	'P' & 1FH
	JP	Z,TOGGLE
	CP	(IX-11)		;CURSOR UP     (IX-11)
	JP	Z,SCR_UP
	CP	(IX-10)		;CURSOR DOWN   (IX-10)
	JP	Z,SCR_DN
	LD	B,0
	CP	(IX-5)		;CLEAR LEFT    (IX-5)
	JR	Z,BACK
	CP	(IX-9)		;START OF LINE (IX-9)
	JR	Z,LEFT
	CP	(IX-8)		;END OF LINE   (IX-8)
	JP	Z,RIGHT
	CP	(IX-7)		;CLEAR RIGHT   (IX-7)
	JR	Z,DELETE
	LD	C,0		;INHIBIT REPEAT
	CP	(IX-1)		;INSERT / OVR  (IX-1)
	JP	Z,INSERT
	CP	(IX-6)		;DELETE LEFT   (IX-6)
	JR	Z,BACK
	CP	(IX-4)		;CURSOR LEFT   (IX-4)
	JR	Z,LEFT
	CP	(IX-2)		;DELETE RIGHT  (IX-2)
	JR	Z,DELETE
	CP	(IX-3)		;CURSOR RIGHT  (IX-3)
	JP	Z,RIGHT
	CP	' '		;PRINTING CHARACTER
	JR	NC,SAVECH
	CP	CR		;ENTER LINE
	RET	NZ
OSEXIT:	LD	A,(HL)
	CALL	OSWRCH		;WRITE REST OF LINE
	INC	HL
	SUB	CR
	JR	NZ,OSEXIT
	POP	DE		;DITCH RETURN ADDRESS
	CP	C
	JP	NZ,ABORT	;ESCAPE
	LD	A,LF
	CALL	OSWRCH
	XOR	A
	LD	L,A
	LD	(EDPTR),HL
	LD	DE,(CURLIN)
	CP	D
	RET	NZ
	CP	E
	RET	NZ
	LD	DE,(AUTONO)
	CP	D
	RET	NZ
	CP	E
	RET	NZ
	LD	DE,EDITST
	LD	B,4
CMPARE:	LD	A,(DE)
	CP	(HL)
	LD	A,0
	RET	NZ
	INC	HL
	INC	DE
	LD	A,(HL)
	CP	'.'
	JR	Z,ABBR
	DJNZ	CMPARE
ABBR:	XOR	A
	LD	B,A
	LD	C,L
	LD	L,A
	LD	DE,LISTST
	EX	DE,HL
	LDIR
	LD	HL,FLAGS
	SET	3,(HL)
	RET
;
BACK:	SCF			;DELETE LEFT
LEFT:	INC	L		;CURSOR LEFT
	DEC	L
	JR	Z,STOP
	LD	A,BS
	CALL	OSWRCH
	DEC	L
	RET	NC
DELETE:	LD	A,(HL)		;DELETE RIGHT
	CP	CR
	JR	Z,STOP
	LD	D,H
	LD	E,L
DEL1:	INC	DE
	LD	A,(DE)
	DEC	DE
	LD	(DE),A
	INC	DE
	CP	CR
	JR	NZ,DEL1
DEL2:	POP	DE		;DITCH
	JP	UPDATE
;
SAVECH:	LD	D,A
	LD	A,(FLAGS)
	AND	00010000B
	LD	A,D
	JR	NZ,RIGHT1
	LD	D,A
	LD	A,CR		;INSERT SPACE
	CP	(HL)
	LD	A,D
	JR	Z,RIGHT1
	LD	D,H
	LD	E,254
	PUSH	AF
INS1:	INC	DE
	LD	(DE),A
	DEC	DE
	LD	A,E
	CP	L
	DEC	DE
	LD	A,(DE)
	JR	NZ,INS1
	POP	AF
	LD	(HL),A
	INC	L
	JR	Z,WONTGO
	CALL	OSWRCH
	JR	DEL2
;
RIGHT:	LD	A,(HL)		;CURSOR RIGHT
	CP	CR
	JR	Z,STOP
RIGHT1:	LD	D,(HL)		;PRINTING CHARACTER
	LD	(HL),A
	INC	L
	JR	Z,WONTGO	;LINE TOO LONG
	CALL	OSWRCH
	LD	A,CR
	CP	D
	RET	NZ
	LD	(HL),A
	RET
;
WONTGO:	DEC	L
	LD	(HL),CR
	LD	A,BEL
	CALL	OSWRCH		;BEEP!
STOP:	LD	C,0		;STOP REPEAT
	RET
;

; =============================================================================
; NAVEGACION DE PANTALLA EN MODOS TEXTO (SCREEN 0 Y SCREEN 1) EN OSLINE
; Mueve el cursor a la fila superior/inferior, carga esa fila desde VRAM en el
; buffer de OSLINE (H:00) y devuelve el control a OSWAIT para editarla con el
; editor nativo (insercion por defecto, INS/Ctrl+R, BS, DEL, RETURN).
; =============================================================================
SCR_UP:
	LD	A,(SCRMOD)
	CP	2
	JP	NC,LEFT			; Solo modos texto BIOS (SCREEN 0 y SCREEN 1)
	LD	A,VT			; VDU 11 = Cursor arriba
	JR	SCR_LOAD_ROW
;
SCR_DN:
	LD	A,(SCRMOD)
	CP	2
	JP	NC,RIGHT		; Solo modos texto BIOS (SCREEN 0 y SCREEN 1)
	LD	A,LF			; VDU 10 = Cursor abajo
;
SCR_LOAD_ROW:
	CALL	OSWRCH			; Mover cursor a la fila destino
	LD	A,CR
	CALL	OSWRCH			; Situar cursor en columna logica 1
;
	; Ocultar cursor en ROM BIOS (ESC x 5) para que restaure el byte real en VRAM
	LD	B,'x'
	CALL	SCR_CUR_BIOS
;
	; Calcular direccion VRAM = (NAMBAS) + (CSRY - 1) * ancho_fisico + margen_izq
	;   SCREEN 1 (SCRMOD=1): ancho_fisico = 32, NAMBAS = 1800h
	;   SCREEN 0 Text 1:     ancho_fisico = 40, NAMBAS = 0000h
	;   SCREEN 0 Text 2:     ancho_fisico = 80, NAMBAS = 0000h
	;   margen_izq = (ancho_fisico - LINLEN + 1) >> 1  (centrado nativo MSX BIOS)
	LD	L,0			; HL = inicio del buffer de OSLINE (H:00)
	PUSH	HL			; Guardar H:00 en pila
	LD	A,(CSRY)
	OR	A
	JR	Z,@SLR_R0
	DEC	A
@SLR_R0:
	LD	B,A			; B = fila 0..23
	LD	E,32			; Paso fisico SCREEN 1 (32 cols)
	LD	A,(SCRMOD)
	OR	A
	JR	NZ,@SLR_W_OK		; SCRMOD == 1 -> E = 32
	LD	E,40			; Paso fisico SCREEN 0 Text 1 (40 cols)
	LD	A,(RG0SAV)
	BIT	2,A			; ¿VDP R#0 bit 2 (M4) = 1 -> Text 2 (80 cols)?
	JR	Z,@SLR_W_OK
	LD	E,80			; Paso fisico SCREEN 0 Text 2 (80 cols)
@SLR_W_OK:
	LD	D,0			; DE = paso fisico de fila (32, 40 u 80)
	LD	HL,(NAMBAS)		; HL = base Name Table activa (0000h o 1800h)
	LD	A,B
	OR	A
	JR	Z,@SLR_ROW_OK
@SLR_MUL:
	ADD	HL,DE
	DJNZ	@SLR_MUL
@SLR_ROW_OK:
	; Sumar margen izquierdo de centrado BIOS: (E - LINLEN + 1) >> 1
	LD	A,(LINLEN)
	LD	B,A			; B = LINLEN (columnas logicas visibles)
	LD	A,E			; A = ancho fisico (32, 40 u 80)
	SUB	B			; A = width - LINLEN
	JR	C,@SLR_M0		; Si LINLEN > width, margen = 0
	INC	A			; width - LINLEN + 1
	SRL	A			; / 2  (2 en S1/29, 1 en S0/39 o 79, 0 si completo)
	LD	E,A
	ADD	HL,DE			; HL += margen_izq (D ya es 0)
@SLR_M0:
	POP	DE			; DE = buffer destino (H:00)
	PUSH	DE			; Conservar H:00 en pila
	; Lectura directa VRAM fijando VDP R#14 (evita fallo de RDVRM si R#14 != 0)
	DI
	LD	A,H
	RLCA
	RLCA
	AND	03H			; A15..A14 (A16 = 0)
	OUT	(VDP_CTRL),A
	LD	A,8EH			; VDP R#14
	OUT	(VDP_CTRL),A
	LD	A,L
	OUT	(VDP_CTRL),A		; A0..A7
	LD	A,H
	AND	3FH			; A8..A13 (bit 6 = 0: lectura VRAM)
	OUT	(VDP_CTRL),A
	EX	(SP),HL			; Espera de prefetch V9938/R800
	EX	(SP),HL
@SLR_RD_LP:
	IN	A,(VDP_DATA)		; Leer byte de VRAM (autoincremento VDP)
	CP	0FFH			; Filtro extra: nunca dejar &FF (token OSCLI)
	JR	Z,@SLR_SPC
	CP	' '
	JR	NC,@SLR_PUT
@SLR_SPC:
	LD	A,' '
@SLR_PUT:
	LD	(DE),A
	INC	DE
	DJNZ	@SLR_RD_LP
	EI
;
	; Volver a mostrar el cursor en ROM BIOS (ESC y 5)
	LD	B,'y'
	CALL	SCR_CUR_BIOS
;
	POP	HL			; HL = inicio del buffer (H:00)
;
	; 1. Quitar espacios finales y terminar con CR
	LD	A,(LINLEN)
	LD	B,A
	LD	L,A			; HL apunta justo tras el ultimo caracter
@SLR_TRIM:
	LD	A,B
	OR	A
	JR	Z,@SLR_TRIM_OK
	DEC	L
	LD	A,(HL)
	CP	' '
	JR	NZ,@SLR_TRIM_END
	DEC	B
	JR	@SLR_TRIM
@SLR_TRIM_END:
	INC	L
@SLR_TRIM_OK:
	LD	(HL),CR
	LD	L,0			; Volver al inicio del buffer (H:00)
;
	; 2. Si empieza por '>', quitarlo del buffer y avanzar cursor 1 col en pantalla
	LD	A,(HL)
	CP	'>'
	JR	NZ,@SLR_DONE
	LD	D,H
	LD	E,L
	INC	HL
@SLR_SHIFT:
	LD	A,(HL)
	LD	(DE),A
	INC	HL
	INC	DE
	CP	CR
	JR	NZ,@SLR_SHIFT
	LD	L,0			; HL = H:00
	LD	A,HT			; VDU 9 = Cursor derecha (saltar '>' en pantalla)
	CALL	OSWRCH
@SLR_DONE:
	LD	C,0			; Inhibir autorrepeticion en OSWAIT
	RET				; Retorno directo a OSWAIT (ya en pila)
;
; SCR_CUR_BIOS: Envia ESC, B ('x'=ocultar, 'y'=mostrar), '5' via CHPUT (00A2h)
; Preserva HL, DE, IX, IY.
SCR_CUR_BIOS:
	PUSH	HL
	PUSH	DE
	LD	A,ESC
	CALL	@SCB_CH
	LD	A,B
	CALL	@SCB_CH
	LD	A,'5'
	CALL	@SCB_CH
	POP	DE
	POP	HL
	RET
@SCB_CH:
	PUSH	BC
	PUSH	IX
	PUSH	IY
	LD	IX,CHPUT
	LD	IY,(EXPTBL-1)
	CALL	CALSLT
	POP	IY
	POP	IX
	POP	BC
	RET
;
;
EDITST:	DEFM	"EDIT"
LISTST:	DEFM	"LIST"
;
BEL	EQU	7
BS	EQU	8
HT	EQU	9
LF	EQU	0AH
VT	EQU	0BH
CR	EQU	0DH
ESC	EQU	1BH
DEL	EQU	7FH
;
;
; =============================================================================
; VARIABLES Y BUFFERS EN RAM FIJA (MSX-DOS 2 / NEXTOR)
; =============================================================================
TRPCNT:		DEFB	10
HANDLES:	DEFS	8		; [0]=canal 8 (SPOOL/EXEC), [1..7]=canales 1..7 (0FFh=libre)
FLAGS:		DEFB	0
INKEY:		DEFB	0
EDPTR:		DEFW	0
OPTVAL:		DEFB	0
PAGEMODE:	DEFB	0		; 1 = VDU 14 (modo paginado activo)
PAGECNT:	DEFB	22		; Lineas restantes antes de pausar
CAP_FLAG:	DEFB	0		; 0=OFF, 1=TEE, 2=SILENT (captura consola DOS.LIB)
DOS_HOOKED:	DEFB	0		; 1 = HOOK_INIT (E=11) ya enviado con SP en P3
VARLEN		EQU	$-FLAGS
;
IOBYTE:		DEFB	0		; Buffer 1 byte para OSBGET / OSBPUT
TMP_HANDLE:	DEFB	0		; Handle temporal en OSLOAD
PATH_DEFEXT:	DEFB	0		; 1 = anadir .BBC por defecto
PATH_QUOTED:	DEFB	0		; 1 = ruta entre comillas
PATH_HASDOT:	DEFB	0		; 1 = punto visto tras ultimo '' o ':'
DIR_WILD:	DEFB	0		; 1 = patron de *DIR ya contiene comodines
TMP_EXT_LO:	DEFW	0		; Tamano archivo LSW (OSSTAT / GETEXT)
TMP_EXT_HI:	DEFW	0		; Tamano archivo MSW (OSSTAT / GETEXT)
;
PATHBUF:	DEFS	66		; Ruta ASCIIZ principal (max 64 + NUL)
; PATHBUF2 (*REN), ERRMSG (DOSERR) y FIBBUF (*DIR) son mutuamente excluyentes:
; compartir 66 B recupera 130 B criticos en Pagina 0 (evita cruzar 4000h).
PATHBUF2:
ERRMSG:
FIBBUF:		DEFS	66		; Buffer compartido: *REN / _EXPLAIN / FIB (64 B)
;
OLD_FNKSTR:	DEFS	10		; Primer byte original de FNKSTR[0..9]
FIN:		DEFS	0