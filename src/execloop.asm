    PUBLIC  INSTALL ; THIS IS THE COMMAND WE IMPLEMENT IN THIS MODULE
    PUBLIC  SEGMENT_COUNTER
    PUBLIC  RESERVED_SEGMENTS
    PUBLIC  TOTAL_SEGMENTS
    PUBLIC  MAPPER_JUMP_TABLE
    PUBLIC  MAIN_SEGMENT
    PUBLIC  COPY_ACTIVE_CONTEXT_TO_BUFFER
    PUBLIC  COPY_BUFFER_TO_ACTIVE_CONTEXT
    PUBLIC  COPY_P2_TO_BUFFER
    PUBLIC  COPY_BUFFER_TO_P2
    PUBLIC  COPY_ACTIVE_CONTEXT_TO_P2
    PUBLIC  COPY_P2_TO_ACTIVE_CONTEXT
	PUBLIC  INIT_CONTEXT_IN_A_SEGMENT
    PUBLIC  CONTEXT_COPY
	
    PUBLIC  NEWLIN
    PUBLIC  XEQ
    PUBLIC  XEQ0
    PUBLIC  XEQ1
    PUBLIC  END
    PUBLIC  EXEC_REMOTE
    PUBLIC  BACK_FROM_ENDPRO
    PUBLIC START_OF_P2 
    PUBLIC  FIND_REMOTE_PROC
    PUBLIC  RPROCHK
    PUBLIC  RFNCHK
    PUBLIC  ENDPR_REM
    PUBLIC  FNEND_REM
    PUBLIC  RESTORE_MAIN_ON_ERROR
    PUBLIC  SWITCH_EDIT_CONTEXT
    PUBLIC  EDIT_CTX_IDX


    EXTERN ALLOCATE_SEGMENT         ;MAPPER.ASM
    EXTERN SELECT_SEGMENT_P2        ;MAPPER.ASM
    EXTERN GET_CURRENT_SEGMENT_P2   ;MAPPER.ASM
    
    ;-------------------------------------------
    EXTERN  EXPRS   ; EVAL.ASM
    EXTERN  HIMEM   ; DATA.ASM
	EXTERN	RANDOM  ; DATA.ASM
	EXTERN	ERRTRP  ; DATA.ASM
	EXTERN	TRACEN  ; DATA.ASM
    EXTERN  TRAP    ; CMOS.ASM
    EXTERN  TLAST   ; EXEC.ASM
    EXTERN  CLOOP   ; MAIN.ASM
    EXTERN  OSSHUT  ; CMOS.ASM
    EXTERN  WARM    ; MAIN.ASM
    EXTERN  CLEAR   ; MAIN.ASM
    EXTERN  PBCDL   ; MAIN.ASM
    EXTERN  OUTCHR  ; MAIN.ASM
    EXTERN  OSCLI   ; CMOS.ASM
    ;----VARS
    EXTERN  DATPTR  ; DATA.ASM
    EXTERN  PAGE    ; DATA.ASM
    EXTERN  DSRCH   ; DSRCH
    EXTERN  CURLIN  ; DATA.ASM
    EXTERN  CMDTAB  ; EXEC.ASM
    EXTERN  ARGUE   ;EXEC.ASM
    EXTERN  DEFPROC_SEG;EXEC.ASM
    EXTERN  CURRENT_SEG;EXEC.ASM
    ;---
    EXTERN	TELSE
	EXTERN  MELSE	;ELSE
	EXTERN	TWHEN
	EXTERN  WHEN	;WHEN
	EXTERN  TOTHERWISE
    ;----
    EXTERN  CR
    EXTERN  NXT
    EXTERN  LET0
    EXTERN  TCMD
    EXTERN  EXTRAS
    EXTERN  ERROR
    EXTERN  LOAD0

    ;-----DATA MODULE
    EXTERN  ACCS
    EXTERN  USER
	EXTERN	GETDEF
    EXTERN  PROCADDR
    EXTERN  STAVAR          ; DATA.ASM
    EXTERN  RANGE           ; MAIN.ASM
    EXTERN  CREATE          ; MAIN.ASM
    EXTERN  SEARCH_TOK      ; EXEC.ASM
    EXTERN  FNEND3          ; EXEC.ASM
    EXTERN  SAVLOC          ; EXEC.ASM
    EXTERN  RESLOC          ; EXEC.ASM
    EXTERN  STOREN          ; EXEC.ASM
    EXTERN  STACCS          ; EXEC.ASM
    EXTERN  EXPR            ; EVAL.ASM
    EXTERN  PUSHS           ; EVAL.ASM
    EXTERN  BRAKET          ; EVAL.ASM
    EXTERN  CHECK           ; EXEC.ASM
    EXTERN  FREE            ; DATA.ASM
    EXTERN  GETVAR          ; MAIN.ASM
    EXTERN  WRITE_VDU       ; MSX.ASM
    EXTERN  AUTONO          ; DATA.ASM
    EXTERN  ERR             ; DATA.ASM
    EXTERN  ERL             ; DATA.ASM
    EXTERN  ERRTXT          ; DATA.ASM
    EXTERN  CRLF            ; MAIN.ASM
    EXTERN  TELL            ; MAIN.ASM




START_OF_P2 EQU 8000h



;----------------COPIA DEL CONTEXTO PRINCIPAL 1KBYTE ---------------
CONTEXT_COPY: DEFS 1028
MAPPER_JUMP_TABLE:  DEFW 0
MAIN_SEGMENT:       DEFB 0
TOTAL_SEGMENTS:     DEFB 0                ; Cuántos segmentos he pedido
SEGMENT_COUNTER:    DEFB 0                ; helper byte for loops
RESERVED_SEGMENTS:  DEFS 249,0      ; Reserve ten segments, asumming 256 segments (max 4096 bytes in RAM)
                                    ; msxdos has almost 6 ram segments reserved and VDU ext has one
CURRENT_SEG:        DEFB 0
DEFPROC_SEG:        DEFB 0
IN_INSTALL:         DEFB 0      ; >0 mientras hay un INSTALL en curso
INSTALL_PHASE:      DEFB 0      ; 0=none, 1=loading (LOAD0), 2=running init
EDIT_CTX_IDX:       DEFB 0      ; 0=F1 (MAIN), 1..9=F2..F10 (LIB 1..9)
RME_SAV_ERR:        DEFB 0
RME_SAV_ERL:        DEFW 0
RME_SAV_TXT:        DEFW 0

; Register the segment as reserved by us
; inputs: A, segment number
; output: A, segment number
; destroys AF'
REG_SEGMENT:
    ; Guardamos el segmento en nuestra lista
    EX   AF,AF'
    LD    HL, RESERVED_SEGMENTS
    LD    A, (TOTAL_SEGMENTS)
    LD    E, A
    LD    D, 0
    ADD   HL, DE            ; HL = LISTA_SEGS + TOTAL_SEGMENTS
    INC   A
    LD    (TOTAL_SEGMENTS), A
    EX   AF,AF'            ; Do not destroy AF it has the segment number
    LD    (HL), A           ; Guardamos el ID en el array
    RET
COPY_ACTIVE_CONTEXT_TO_BUFFER:
    LD  HL, ACCS
    LD  DE, CONTEXT_COPY
    LD  BC, USER-ACCS
    LDIR
    RET 
COPY_P2_TO_BUFFER:
    LD  HL, START_OF_P2
    LD  DE, CONTEXT_COPY
    LD  BC, USER-ACCS
    LDIR
    RET 
COPY_BUFFER_TO_P2:
    LD  HL, CONTEXT_COPY
    LD  DE, START_OF_P2
    LD  BC, USER-ACCS
    LDIR
    RET 
COPY_BUFFER_TO_ACTIVE_CONTEXT:
    LD  HL, CONTEXT_COPY
    LD  DE, ACCS
    LD  BC, USER-ACCS
    LDIR
    RET 
COPY_ACTIVE_CONTEXT_TO_P2:
    LD  HL, ACCS
    LD  DE, START_OF_P2
    LD  BC, USER-ACCS
    LDIR
    RET 
COPY_P2_TO_ACTIVE_CONTEXT:
    LD  HL, START_OF_P2
    LD  DE, ACCS
    LD  BC, USER-ACCS
    LDIR
    RET 


INIT_CONTEXT_IN_A_SEGMENT:
    LD  IX,(HIMEM)
    LD  (START_OF_P2 + USER - ACCS + 1),IX ;Guarda HIMEM del contexto al final de la tabla (+1 y +2)
    LD  IY,START_OF_P2 + USER - ACCS +3
    LD  (CURLIN),IY
    LD  (PAGE),IY ; CARGAMOS EL PROGRAMA A PARTIR DEL INICIO DE LA PAGINA 
    LD  IX,2
    ADD IX,SP
    LD (HIMEM),IX  ;nuevo HIMEM es el SP del contexto anterior
    RET


RESTORE_HIMEM:
    LD  IX,(HIMEM)  ;nuevo HIMEM es el SP del contexto anterior
    LD  SP,IX
    LD  IX, (START_OF_P2 + USER - ACCS + 1) ;recuperamos HIMEM del contexto anterior
    LD (HIMEM),IX  ;nuevo HIMEM es el SP del contexto anterior
    JP BACK_TO_P2 


; =============================================================================
; COMANDO INSTALL: Clon funcional de CHAIN para inicializar el sistema de carga
; =============================================================================



    ;------------------FALTAN LOS PROC Y FUNC Y DYNVARS...................
INSTALL:
    ; --- PARTE 1: Procesamiento del nombre de archivo ---
    CALL    EXPRS       ; Evalúa la expresión (el nombre del archivo tras INSTALL)
    LD      A,CR        ; Carga el retorno de carro
    LD      (DE),A      ; Termina la cadena del nombre del archivo en memoria
    PUSH    IY
    ;CHECK_DOS_VERSION:
    ;LD   C, 6Fh          ; Función _DOSVER de MSX-DOS 2
    ;CALL 0F37Dh           ; Llamada al BDOS
    ;LD   A, B            ; B devuelve la versión principal (Major version)
    ;CP   2
    ;JP   C, ERROR      ; Si es menor que 2, es DOS 1

    CALL GET_CURRENT_SEGMENT_P2
    ;--- NECESITAMOS EL SEGMENTO
		
	LD 		(CURRENT_SEG),A
    PUSH AF             ;Guarda el segmento activo en la pila
    XOR A               ;solicitamos RAM DE USUARIO
    CALL ALLOCATE_SEGMENT
    ; A = Segmento, B = Slot (o Carry si error)
    JP  C,_ERROR ;no room
    ; --- SELECCIONA UN SEGMENTO DE 16k LIBRE ---
    CALL REG_SEGMENT
    ;ENTRADA: A = Número de segmento (0-255)
SWAP_SEGMENT:
    PUSH    AF                  ; Preservar numero de segmento nuevo
    CALL    SAVE_CTX_CUR        ; Garantiza CONTEXT_COPY actualizado del llamador (MAIN)
    POP     AF
    LD      HL, IN_INSTALL
    INC     (HL)                ; Marca que estamos ejecutando un INSTALL activo
    PUSH    AF
    LD      A, 1
    LD      (INSTALL_PHASE), A  ; Fase 1: cargando fichero (LOAD0)
    POP     AF
    CALL SELECT_SEGMENT_P2  
    CALL COPY_ACTIVE_CONTEXT_TO_P2
    ; --- PARTE 2: Limpieza de Pila y Carga ---  
INIT_CONTEXT:
    CALL INIT_CONTEXT_IN_A_SEGMENT
    CALL LOAD0       ; Carga el archivo desde disco/dispositivo a la dirección PAGE
    LD      A, 2
    LD      (INSTALL_PHASE), A  ; Fase 2: fichero cargado, ejecutando init
    ;JR force_fin
    ; --- PARTE 4: El punto crítico del Heap ---
    CALL    CLEAR       ; BORRA DYNVAR, LOMEM y VARTOP  PREPARA el nuevo contexto
    ; --- PARTE 5: Preparación de punteros de datos y programa ---
    LD      HL,0
    LD      (ERRTRP),HL ; Desactiva trampas de error actuales
    LD      HL,(PAGE)
    CALL    DSRCH       ; Escanea el código cargado buscando sentencias "DATA"
    LD      (DATPTR),HL ; Guarda el puntero al primer dato disponible
; --- BUCLE PRINCIPAL DE EJECUCIÓN (XEQ0) ---
XEQ0:
    CALL    NEWLIN      ; Procesa número de línea, longitud y chequea TRACE
    LD      A,(IY)      ; Lee el primer token/carácter de la línea
    CP      TELSE
    JP      Z,MELSE     ; Salta si es ELSE
    CP      TWHEN
    JP      Z,WHEN      ; Salta si es WHEN
    CP      TOTHERWISE
    JP      Z,WHEN
XEQ:
    LD      (CURLIN),IY ; Guarda la línea actual para posibles mensajes de error
    CALL    TRAP        ; Comprueba si el usuario pulsó ESC (Keyboard break)

XEQ1:
    CALL    NXT         ; Obtiene el siguiente carácter/token saltando espacios
    INC     IY          ; Avanza el puntero de ejecución
    CP      ':'         ; ¿Hay más de una sentencia en la misma línea?
    JR      Z,XEQ1
    CP      CR          ; ¿Fin de línea (Carriage Return)?
    JR      Z,XEQ0      ; Salta a la siguiente línea del programa

    ; --- PARTE 6: Decodificación de Comandos ---
    CP      TLAST       ; Comprueba si es un token de comando o una asignación
    JP      PE,LET0     ; Si no es token, asume que es un LET implícito (ej: A=1)
    
    SUB     TCMD        ; Resta el offset de la tabla de comandos
    JP      M,EXTRAS    ; Si es menor, busca en tabla de comandos extra
    
    ADD     A,A         ; Multiplica por 2 (cada entrada en CMDTAB es un DW)
    LD      C,A
    LD      B,0
    LD      HL,CMDTAB   ; HL apunta a la base de la tabla de saltos
    ADD     HL,BC
    
    LD      A,(HL)      ; Lee la dirección de la rutina del comando (LSB)
    INC     HL
    LD      H,(HL)      ; Lee la dirección (MSB)
    LD      L,A
    
    CALL    NXT         ; Prepara el siguiente token para la rutina del comando
    JP      (HL)        ; SALTO FINAL: Ejecuta la rutina (PRINT, FOR, GOTO, etc.)
                        ; ¡como controlamos que vuelva aqui y no al WARM!!
;
;END
;

ENDIM:	
   ; CALL GET_CURRENT_SEGMENT_P2
   ; IF ERROR OR ESC WE ARE HERE WE CAN NOT CHANGE CONTEXT..
   ; WE SHOULD EDIT AND FIX THE PROBLEM...SAVE AND COM BACK USING END
    PUSH	IY
	POP	HL
	LD	BC,(PAGE)
	SBC	HL,BC		;IMMEDIATE MODE ?
	JP	C,CLOOP
END:
    CALL GET_CURRENT_SEGMENT_P2
    LD	HL,(MAIN_SEGMENT)   ;IF MAIN SEGMENT GO TO WARM ELSE SWITCH BACK CONTEXT
    CP L
    JR NZ,SWAP_CONTEXT
    LD	E,0
	CALL	OSSHUT		;CLOSE ALL FILES
	JP	WARM		;"Ready"
;
NEWLIN:	LD	A,(IY+0)	;A=LINE LENGTH
	LD	BC,3
	ADD	IY,BC
	OR	A
	JR	Z,ENDIM		;LENGTH=0, EXIT
	LD	HL,(TRACEN)
	LD	A,H
	OR	L
	RET	Z
	LD	D,(IY-1)	;DE = LINE NUMBER
	LD	E,(IY-2)
	SBC	HL,DE
	RET	C
	EX	DE,HL
	LD	A,'['		;TRACE
	CALL	OUTCHR
	CALL	PBCDL
	LD	A,']'
	CALL	OUTCHR
	LD	A,' '
	JP	OUTCHR
; --- FINALIZACIÓN ---
;
;ROUTINES FOR EACH STATEMENT:
;
;OSCLI
;
    CALL	EXPRS
	LD	A,CR
	LD	(DE),A
	LD	HL,ACCS
	CALL	OSCLI
	JP	XEQ
SWAP_CONTEXT:
    LD      A, (IN_INSTALL)
    OR      A
    JP      NZ, RESTORE_HIMEM   ; Retorno normal de INSTALL (restaura pila y sigue llamador)

    ; Si el usuario cambio a esta libreria con F2..F10 en modo edicion, permanecer en ella
    LD      A, (EDIT_CTX_IDX)
    OR      A
    JR      NZ, @END_STAY_IN_LIB

    ; Retorno limpio tras depurar (o ejecutar END) dentro de un PROC/FN remoto en P2
    CALL    SAVE_CTX_CUR        ; Guarda el contexto/ediciones de la libreria en su segmento P2
    LD      A, (MAIN_SEGMENT)
    CALL    SELECT_SEGMENT_P2   ; Mapea el segmento principal en Pagina 2
    CALL    LOAD_CTX_CUR        ; Restaura STAVAR..USER del principal desde CONTEXT_COPY
@END_STAY_IN_LIB:
    LD      E, 0
    CALL    OSSHUT              ; Cierra archivos abiertos
    JP      WARM                ; Vuelve limpio al prompt '>' del contexto activo

BACK_TO_P2:
    LD      HL, IN_INSTALL
    DEC     (HL)                ; Finaliza el INSTALL activo
    XOR     A
    LD      (INSTALL_PHASE), A
    CALL COPY_ACTIVE_CONTEXT_TO_BUFFER   ;EN BUFFER ESTA EL CONTEXTO ACTIVO
    CALL COPY_P2_TO_ACTIVE_CONTEXT       ;EN P2 ESTABA EL CONTEXTO ANTERIOR, LO CARGAMOS DE NUEVO
    CALL COPY_BUFFER_TO_P2
               ; Por algún motivo la pila tiene un word de más
    POP AF                   ;recupera el segmento activo
    CALL SELECT_SEGMENT_P2
    POP IY
    INC IY
    JP	XEQ0

_ERROR:
    XOR	A   ;No Room!
    JP ERROR


BACK_FROM_ENDPRO:
    CALL COPY_ACTIVE_CONTEXT_TO_P2   ;EN BUFFER ESTA EL CONTEXTO ACTIVO
    CALL COPY_BUFFER_TO_ACTIVE_CONTEXT       ;EN P2 ESTABA EL CONTEXTO ANTERIOR, LO CARGAMOS DE NUEVO
               
    POP AF                   ;recupera el segmento activo
    CALL SELECT_SEGMENT_P2
    POP IY
    INC IY
    JP	XEQ0

; venimos de un PROC 
EXEC_REMOTE:
    ; --- PARTE 1: Carga en la pila ---  
    ; ARGUE: DE addresses parameter list . Debe estar en el "(" de la llamada al PROCnnn(
    ;  IY addresses dummy variable list  . Parece que tiene que estar en el "(" de DEF PROCnnn(
    ;  IX addresses RETURNed parameter data block. parece una posición de retorno en la pila...
   
    
    CALL ARGUE
    LD IY,(PROCADDR)
;COPY_PROC_TO_BUFFER:
    EXX
    LD     HL,IY ;IY
    LD     DE, ACCS  ;copy of string Buffer
    LD	   BC, 0FFH  ;solo vamos a aprovecharlo para el proc...
    LDIR
    EXX
    CALL    NXT         ; Lee lo que sigue (debería ser PROC)
    CALL    GETDEF      ; Compara el nombre del DEF encontrado con el buscado
    INC     HL
	LD      A,(HL)  
    LD      (DEFPROC_SEG),A
    CALL GET_CURRENT_SEGMENT_P2
    LD  C,A       ;Guarda el segmento activo en C
    EXX           ;conservar C
;SWAP_SEGMENT:
	LD  A,(DEFPROC_SEG) ; segmento DE LA LIBRERIA
    CALL SELECT_SEGMENT_P2  
    CALL COPY_ACTIVE_CONTEXT_TO_BUFFER 
    CALL COPY_P2_TO_ACTIVE_CONTEXT        ;copiamos el contexto al segmento destino
    EXX

    LD IY,CONTEXT_COPY
    CALL    NXT         ; Lee lo que sigue (debería ser PROC)
    CALL    GETDEF      ; Compara el nombre del DEF encontrado con el buscado
    LD      IY,(HL)       ; Guarda la dirección (LSB) en la tabla del segmento correspondiente
OLD_BRAKET:	CALL	NXT
	INC	IY
	CP	')'
	JR NZ,OLD_BRAKET
  
    JP      XEQ
; =============================================================================
; LLAMADAS REMOTAS A PROC Y FN EN PAGINA 2 CON PASO DE PARAMETROS REENTRANTE
; SOPORTA ANIDAMIENTO EN ARGUMENTOS (EJ: FN1(FN2(X), FN3$(A$))) USANDO LA PILA
; MARCOS DE PILA: RPROCHK (ENDPROC) Y RFNCHK (FNEND / =)
; =============================================================================
TDEF            EQU 0DDH
TFN_TOK         EQU 0A4H
REM_MAX_PARAMS  EQU 32              ; Maximo de parametros formales por PROC/FN

; Variables de trabajo (solo se usan en fases sin llamadas reentrantes a EXPR)
REM_NAME_BUF:   DEFS 32             ; Copia del token (TPROC/TFN) + nombre + CR
REM_CALLER_SEG: DEFB 0              ; Segmento del llamador (temporal en Fase 0)
REM_DEST_SEG:   DEFB 0              ; Segmento destino (temporal en Fase 2)
REM_CALLER_IY:  DEFW 0              ; Puntero de texto en el llamador
REM_IS_FN:      DEFB 0              ; 0 = PROC remoto, 1 = FN remota
REM_HAS_ARGS:   DEFB 0              ; 0 = sin '(', 1 = con '('
REM_ARGC:       DEFB 0              ; Numero de argumentos evaluados en la pila
REM_ERR_CODE:   DEFB 0              ; Codigo de error para restaurar llamador
REM_TMP_TYPE:   DEFB 0              ; Tipo formal temporal al desapilar string
REM_RET_SLOT:   DEFW 0              ; Direccion del slot CALLER_RET_IY en pila
REM_FORMAL_IY:  DEFW 0              ; Puntero a '(' de parametros formales
REM_BODY_IY:    DEFW 0              ; Puntero al cuerpo del DEF tras ')'
REM_FORMAL_PTR: DEFW 0              ; Cursor de recorrido inverso en REM_FORMALS
REM_FORMALS:    DEFS REM_MAX_PARAMS * 3 ; Tabla [VARPTR_LO, VARPTR_HI, TYPE]

; Etiquetas marcador en pila para ENDPRO y FNEND
RPROCHK         EQU $
RFNCHK          EQU $ + 1

; -----------------------------------------------------------------------------
; SAVE_CTX_CUR / LOAD_CTX_CUR:
; Guarda/restaura STAVAR..USER sin tocar ACCS ni BUFFER.
; Si el segmento activo es MAIN_SEGMENT usa CONTEXT_COPY; si es libreria usa P2.
; -----------------------------------------------------------------------------
SAVE_CTX_CUR:
    CALL    GET_CURRENT_SEGMENT_P2
    LD      HL, MAIN_SEGMENT
    CP      (HL)
    LD      DE, CONTEXT_COPY
    JR      Z, @SC_COPY
    LD      DE, START_OF_P2 + (STAVAR - ACCS)
@SC_COPY:
    LD      HL, STAVAR
    LD      BC, USER - STAVAR
    LDIR
    RET

LOAD_CTX_CUR:
    CALL    GET_CURRENT_SEGMENT_P2
    LD      HL, MAIN_SEGMENT
    CP      (HL)
    LD      HL, CONTEXT_COPY
    JR      Z, @LC_COPY
    LD      HL, START_OF_P2 + (STAVAR - ACCS)
@LC_COPY:
    LD      DE, STAVAR
    LD      BC, USER - STAVAR
    LDIR
    RET

; -----------------------------------------------------------------------------
; FIND_REMOTE_PROC:
; Entrada desde PROC3: IY apunta al token TPROC o TFN en el llamador.
; Pila: [SP+0] = PROCHK o FNCHK, [SP+2] = AF (de PROC: o FN:)
; -----------------------------------------------------------------------------
FIND_REMOTE_PROC:
    LD      A, (TOTAL_SEGMENTS)
    OR      A
    LD      A, 29
    JP      Z, ERROR

    ; 1. Registrar si es FN (1) o PROC (0) y copiar token + nombre a REM_NAME_BUF
    ;    Replica CREATE/LOCATE: incluye '(' si va pegado al nombre, dejando IY en '('
    LD      DE, REM_NAME_BUF
    LD      A, (IY)                 ; Token TPROC (0F2h) o TFN (0A4h)
    LD      (DE), A
    CP      TFN_TOK
    LD      A, 0
    JR      NZ, @STORE_IS_FN
    INC     A
@STORE_IS_FN:
    LD      (REM_IS_FN), A
    INC     DE
    INC     IY
@COPY_NAME:
    CALL    RANGE                   ; Caracter valido de nombre (incluye $, %, &, '(')?
    JR      C, @NAME_DONE
    LD      (DE), A                 ; Copiar caracter (incluye '(' si va pegado)
    INC     DE
    CP      '0'                     ; >= '0' equivale a RANGE1 (letras, digitos, '_', '@')
    JR      NC, @COPY_NEXT
    CP      '('                     ; Si es '(', terminar dejando IY en '('
    JR      Z, @NAME_DONE
    ; Era '$', '%' o '&': continuar solo si el siguiente caracter es '('
    LD      A, (IY+1)
    CP      '('
    JR      Z, @COPY_NEXT
    INC     IY                      ; Avanzar IY mas alla de '$', '%' o '&'
    JR      @NAME_DONE
@COPY_NEXT:
    INC     IY
    JR      @COPY_NAME
@NAME_DONE:
    LD      A, CR
    LD      (DE), A                 ; Terminador para GETDEF

    ; 2. Comprobar si la llamada lleva '(' y guardar estado actual del llamador
    CALL    NXT
    LD      (REM_CALLER_IY), IY     ; Apunta a '(' o al primer token tras el nombre
    CP      '('
    LD      A, 0
    JR      NZ, @STORE_HAS_ARGS
    INC     A
@STORE_HAS_ARGS:
    LD      (REM_HAS_ARGS), A

    CALL    GET_CURRENT_SEGMENT_P2
    LD      (REM_CALLER_SEG), A
    CALL    SAVE_CTX_CUR

    ; 3. Recorrer RESERVED_SEGMENTS desde el mas reciente (TOTAL_SEGMENTS-1 .. 0)
    LD      A, (TOTAL_SEGMENTS)
    LD      B, A
    LD      E, A
    DEC     E
    LD      D, 0
    LD      HL, RESERVED_SEGMENTS
    ADD     HL, DE                  ; Apunta al ultimo segmento instalado
@SCAN_SEGS:
    PUSH    BC
    PUSH    HL
    LD      A, (HL)                 ; Segmento candidato
    LD      C, A
    LD      A, (REM_CALLER_SEG)
    CP      C
    JR      Z, @NEXT_SEG            ; Saltar el propio segmento llamador

    LD      A, C
    CALL    SELECT_SEGMENT_P2
    CALL    LOAD_CTX_CUR

    ; 3a. Buscar primero en la cache (PROPTR o FNPTR) del segmento candidato
    LD      IY, REM_NAME_BUF
    CALL    GETDEF
    JR      Z, @FOUND_REMOTE

    ; 3b. Si no estaba en cache, escanear DEF desde (PAGE) con SEARCH_TOK original
    LD      HL, (PAGE)
@RPROC2:
    LD      A, TDEF
    CALL    SEARCH_TOK
    JR      C, @RPROC_END_SCAN
    PUSH    HL
    POP     IY
    INC     IY                      ; Saltar TDEF
    CALL    NXT
    CALL    GETDEF
    PUSH    IY
    POP     DE
    JR      C, @RPROC6
    CALL    NZ, CREATE
    PUSH    IY
    POP     DE
    LD      (HL), E
    INC     HL
    LD      (HL), D
@RPROC6:
    EX      DE, HL
    LD      A, CR
    LD      B, A
    CPIR
    JR      @RPROC2

@RPROC_END_SCAN:
    LD      IY, REM_NAME_BUF
    CALL    GETDEF
    JR      Z, @FOUND_REMOTE

    ; No encontrado aqui: guardar cache actualizada del candidato y seguir
    CALL    SAVE_CTX_CUR
@NEXT_SEG:
    POP     HL
    DEC     HL                      ; Siguiente segmento anterior
    POP     BC
    DJNZ    @SCAN_SEGS

    ; 4. No existe en ningun segmento -> restaurar llamador y error 29
    LD      A, 29
    JP      @RESTORE_AND_ERROR      ; "No such FN/PROC"

; 5. Encontrado en el segmento actualmente mapeado en Pagina 2 (DEST_SEG)
@FOUND_REMOTE:
    POP     BC                      ; Descartar HL de @SCAN_SEGS
    POP     BC                      ; Descartar contador B de @SCAN_SEGS

    LD      E, (HL)                 ; DE = direccion tras el nombre en DEF PROC/FN
    INC     HL
    LD      D, (HL)

    ; Reemplazar marco local (PROCHK/FNCHK + AF) por marco remoto (RPROCHK/RFNCHK)
    POP     BC                      ; Descartar PROCHK o FNCHK
    POP     AF                      ; Descartar AF de PROC: o FN:

    PUSH    DE
    POP     IY                      ; IY apunta a '(' o tras el nombre en DEF PROC/FN
    CALL    NXT                     ; Mirar si DEF PROC/FN tiene '('

    LD      B, A                    ; B = primer caracter no-espacio en DEF
    LD      A, (REM_HAS_ARGS)
    OR      A
    JR      NZ, @HAS_REMOTE_ARGS

    ; --- Caso sin parametros: DEF tampoco debe tener '(' ---
    LD      A, B
    CP      '('
    LD      A, 31                   ; "Bad arguments"
    JP      Z, @RESTORE_AND_ERROR

    LD      HL, (REM_CALLER_IY)
    PUSH    HL                      ; [SP+4]: IY de retorno en el llamador
    LD      A, (REM_CALLER_SEG)
    PUSH    AF                      ; [SP+2]: Segmento del llamador
    LD      A, (REM_IS_FN)
    OR      A
    LD      HL, RPROCHK
    JR      Z, @NOARG_PUSH_CHK
    LD      HL, RFNCHK
@NOARG_PUSH_CHK:
    PUSH    HL                      ; [SP+0]: Marcador RPROCHK o RFNCHK
    JP      XEQ

; =============================================================================
; LLAMADA REMOTA CON PARAMETROS (100% REENTRANTE EN PILA Z80)
;   A) En DEST_SEG: apilar marco remoto + SAVLOC + descriptor reentrante en pila
;   B) En CALLER_SEG: evaluar expresiones con EXPR apilando valores en pila Z80
;   C) En DEST_SEG: parchear IY de retorno y desapilar valores a los formales
; =============================================================================
@HAS_REMOTE_ARGS:
    ; DEF debe empezar por '('
    LD      A, B
    CP      '('
    LD      A, 31                   ; "Bad arguments"
    JP      NZ, @RESTORE_AND_ERROR

    ; A1. Apilar marco remoto con placeholder para CALLER_RET_IY (se parchea tras Fase B)
    LD      HL, 0
    PUSH    HL                      ; Slot [CALLER_RET_IY]
    ADD     HL, SP                  ; HL = direccion exacta del slot en la pila
    LD      (REM_RET_SLOT), HL
    LD      A, (REM_CALLER_SEG)
    PUSH    AF                      ; Slot [CALLER_SEG]
    LD      A, (REM_IS_FN)
    OR      A
    LD      HL, RPROCHK
    JR      Z, @ARG_PUSH_CHK
    LD      HL, RFNCHK
@ARG_PUSH_CHK:
    PUSH    HL                      ; Slot [RPROCHK / RFNCHK]

    ; A2. Guardar valores previos de los formales en DEST_SEG con SAVLOC
    LD      (REM_FORMAL_IY), IY     ; Guardar puntero al '(' de formales
    EX      AF, AF'
    XOR     A                       ; Contador RETURN = 0
    EX      AF, AF'
    CALL    SAVLOC                  ; Apila LOCCHK directamente sobre RPROCHK/RFNCHK
    CALL    NXT
    CP      ')'
    JR      Z, @DEF_BRAKET_OK
    ; Error de sintaxis en el DEF remoto: parchear IY y restaurar llamador
    LD      A, 27                   ; "Missing )"
    LD      (REM_ERR_CODE), A
    LD      HL, (REM_RET_SLOT)
    LD      DE, (REM_CALLER_IY)
    LD      (HL), E
    INC     HL
    LD      (HL), D
    JP      @UNWIND_LOCALS
@DEF_BRAKET_OK:
    INC     IY                      ; Saltar ')' del DEF -> inicio del cuerpo
    LD      (REM_BODY_IY), IY

    ; Guardar contexto actualizado de DEST_SEG (SAVLOC pudo crear variables en DYNVAR)
    CALL    SAVE_CTX_CUR

    ; A3. Apilar descriptor reentrante + centinela 0FFh (sobrevive a llamadas anidadas)
    LD      HL, (REM_RET_SLOT)
    PUSH    HL                      ; +6: Direccion del slot CALLER_RET_IY
    LD      HL, (REM_BODY_IY)
    PUSH    HL                      ; +4: Inicio del cuerpo del DEF
    LD      HL, (REM_FORMAL_IY)
    PUSH    HL                      ; +2: Inicio de formales '('
    CALL    GET_CURRENT_SEGMENT_P2
    PUSH    AF                      ; +0: DEST_SEG (en byte alto A)
    LD      A, 0FFH
    PUSH    AF                      ; Centinela fin de argumentos (byte alto = 0FFh)

    ; B. FASE DE EVALUACION EN EL LLAMADOR (reentrante: ninguna var estatica viva)
    LD      A, (REM_CALLER_SEG)
    CALL    SELECT_SEGMENT_P2
    CALL    LOAD_CTX_CUR
    LD      IY, (REM_CALLER_IY)     ; IY apunta al '(' en el llamador

@EVAL_ARG_LP:
    INC     IY                      ; Saltar '(' o ','
    CALL    EXPR                    ; Evalua argumento en el llamador (puede anidar FN!)
    EX      AF, AF'
    JP      M, @PUSH_STR_ARG

    ; --- Apilar argumento numerico: LSW (H'L'), MSW (HL), BC (B=0, C=exp) ---
    EXX
    PUSH    HL                      ; LSW
    EXX
    PUSH    HL                      ; MSW
    LD      B, 0                    ; Tag 00h = numerico
    PUSH    BC                      ; [SP+0] = exp (C), [SP+1] = 00h (B)
    CALL    CHECK                   ; Verificar margen de pila
    JR      @EVAL_ARG_NEXT

@PUSH_STR_ARG:
    ; --- Apilar argumento string: bytes desde ACCS + [B=81h, C=longitud] ---
    LD      C, E                    ; C = longitud (0..255)
    LD      B, 0
    LD      HL, 0
    OR      A
    SBC     HL, BC                  ; HL = -longitud
    ADD     HL, SP                  ; HL = nuevo SP propuesto
    EX      DE, HL                  ; DE = nuevo SP propuesto
    LD      HL, (FREE)
    INC     H                       ; Margen de 256 bytes sobre FREE
    OR      A
    SBC     HL, DE                  ; Carry = 1 si FREE + 256 < nuevo SP
    LD      A, 0                    ; "No room"
    JP      NC, ERROR

    EX      DE, HL                  ; HL = nuevo SP propuesto
    LD      SP, HL                  ; Reservar C bytes en la pila
    LD      A, C                    ; A = longitud (preservado por LDIR)
    OR      A
    JR      Z, @PUSH_STR_TAG
    EX      DE, HL                  ; DE = destino en la pila (SP)
    LD      HL, ACCS                ; HL = origen en ACCS
    LDIR                            ; Copiar string a la pila (BC ya = longitud)
@PUSH_STR_TAG:
    LD      C, A                    ; C = longitud
    LD      B, 81H                  ; Tag 81h = string
    PUSH    BC                      ; [SP+0] = longitud, [SP+1] = 81h

@EVAL_ARG_NEXT:
    CALL    NXT
    CP      ','
    JP      Z, @EVAL_ARG_LP
    CALL    BRAKET                  ; Comprueba ')' en eval.asm y avanza IY tras ')'

    ; C. FASE DE ENLACE EN DEST_SEG (ya no habra mas llamadas a EXPR)
    LD      (REM_CALLER_IY), IY     ; Guardar direccion definitiva tras ')'
    CALL    SAVE_CTX_CUR            ; Guardar contexto del llamador

    ; C1. Recorrer argumentos en pila hasta el centinela 0FFh para leer el descriptor
    LD      HL, 0
    ADD     HL, SP
    LD      E, 0                    ; E = contador de argumentos evaluados
@WALK_ARGS:
    LD      C, (HL)                 ; C = exp (num) o len (str)
    INC     HL
    LD      A, (HL)                 ; A = tag (00h num, 81h str, 0FFh fin)
    INC     HL
    CP      0FFH
    JR      Z, @WALK_DONE
    INC     E                       ; Contar 1 argumento
    BIT     7, A
    JR      NZ, @WALK_STR
    INC     HL                      ; Saltar 4 bytes (MSW + LSW)
    INC     HL
    INC     HL
    INC     HL
    JR      @WALK_ARGS
@WALK_STR:
    LD      B, 0
    ADD     HL, BC                  ; Saltar longitud bytes del string
    JR      @WALK_ARGS

@WALK_DONE:
    LD      A, E
    LD      (REM_ARGC), A

    ; Leer descriptor reentrante bajo el centinela:
    ;   +0: F, +1: DEST_SEG, +2..3: FORMAL_IY, +4..5: BODY_IY, +6..7: RET_SLOT
    INC     HL                      ; +1: DEST_SEG
    LD      A, (HL)
    LD      (REM_DEST_SEG), A
    INC     HL                      ; +2: FORMAL_IY
    LD      E, (HL)
    INC     HL
    LD      D, (HL)
    LD      (REM_FORMAL_IY), DE
    INC     HL                      ; +4: BODY_IY
    LD      E, (HL)
    INC     HL
    LD      D, (HL)
    LD      (REM_BODY_IY), DE
    INC     HL                      ; +6: RET_SLOT
    LD      E, (HL)
    INC     HL
    LD      D, (HL)

    ; Parchear REM_CALLER_IY en el slot del marco remoto (en pila)
    EX      DE, HL                  ; HL = direccion del slot RET_IY
    LD      DE, (REM_CALLER_IY)
    LD      (HL), E
    INC     HL
    LD      (HL), D

    ; C2. Cambiar Pagina 2 a DEST_SEG y cargar su contexto
    LD      A, (REM_DEST_SEG)
    CALL    SELECT_SEGMENT_P2
    CALL    LOAD_CTX_CUR

    ; C3. Recoger tabla de parametros formales [VARPTR_LO, VARPTR_HI, TYPE] en REM_FORMALS
    LD      IY, (REM_FORMAL_IY)
    LD      HL, REM_FORMALS
    LD      B, 0                    ; B = numero de parametros formales
@COLLECT_FORMALS:
    INC     IY                      ; Saltar '(' o ','
    CALL    NXT
    PUSH    BC
    PUSH    HL
    CALL    GETVAR                  ; Busca parametro formal (ya creado por SAVLOC)
    POP     DE                      ; DE = puntero actual en REM_FORMALS
    POP     BC                      ; B = contador formales
    JP      C, @BIND_ERR_BADARGS
    JP      NZ, @BIND_ERR_BADARGS
    BIT     6, A                    ; Arrays no soportados en llamada remota
    JP      NZ, @BIND_ERR_BADARGS
    LD      C, A                    ; C = tipo formal (1, 4, 5 o 129)
    LD      A, B
    CP      REM_MAX_PARAMS
    JP      NC, @BIND_ERR_BADARGS
    EX      DE, HL                  ; HL = puntero en REM_FORMALS
    PUSH    IX
    POP     DE                      ; DE = VARPTR del parametro formal
    LD      (HL), E
    INC     HL
    LD      (HL), D
    INC     HL
    LD      (HL), C                 ; TYPE
    INC     HL
    INC     B
    CALL    NXT
    CP      ','
    JR      Z, @COLLECT_FORMALS
    CP      ')'
    JP      NZ, @BIND_ERR_BADARGS

    ; Verificar que coincide exactamente el numero de argumentos y formales
    LD      A, (REM_ARGC)
    CP      B
    JP      NZ, @BIND_ERR_BADARGS

    ; C4. Desapilar argumentos (del ultimo al primero) y asignarlos a REM_FORMALS en inverso
    LD      (REM_FORMAL_PTR), HL    ; HL apunta justo tras el ultimo formal
@UNSTACK_ARGS:
    POP     BC                      ; B = tag (00h num, 81h str, 0FFh fin), C = exp/len
    LD      A, B
    CP      0FFH
    JP      Z, @UNSTACK_DONE

    ; Retroceder REM_FORMAL_PTR 3 bytes -> IX = VARPTR, D = TYPE formal
    LD      HL, (REM_FORMAL_PTR)
    DEC     HL
    LD      D, (HL)                 ; D = tipo formal
    DEC     HL
    LD      A, (HL)                 ; VARPTR_HI
    DEC     HL
    LD      E, (HL)                 ; VARPTR_LO
    LD      (REM_FORMAL_PTR), HL
    LD      H, A
    LD      L, E
    PUSH    HL
    POP     IX                      ; IX = VARPTR formal

    BIT     7, B
    JR      NZ, @UNSTACK_STR

    ; --- Desapilar y asignar numero ---
    POP     HL                      ; MSW (H, L)
    EXX
    POP     HL                      ; LSW (H', L')
    EXX
    BIT     7, D                    ; Formal debe ser numerico (bit 7 = 0)
    JP      NZ, @BIND_ERR_MISMAT
    LD      A, D                    ; A = tipo formal (1, 4 o 5); C = exponente
    CALL    STOREN                  ; Almacena (convierte float->int si A=1 o 4)
    JP      @UNSTACK_ARGS

@UNSTACK_STR:
    ; --- Desapilar y asignar string ---
    LD      A, D
    LD      (REM_TMP_TYPE), A       ; Guardar tipo formal antes de mover SP
    LD      A, C                    ; A = longitud (0..255)
    OR      A
    JR      Z, @UNSTACK_STR_EMPTY
    LD      B, 0                    ; BC = longitud
    LD      HL, 0
    ADD     HL, SP                  ; HL = bytes del string en pila
    LD      DE, ACCS
    LDIR                            ; Copiar a ACCS; HL = SP + longitud (preserva A)
    LD      SP, HL                  ; Liberar bytes de la pila
@UNSTACK_STR_EMPTY:
    LD      E, A                    ; E = longitud para STACCS
    LD      A, (REM_TMP_TYPE)       ; A = tipo formal
    BIT     7, A                    ; Formal debe ser string (bit 7 = 1)
    JP      Z, @BIND_ERR_MISMAT
    CALL    STACCS                  ; Almacena ACCS en variable formal
    JP      @UNSTACK_ARGS

@UNSTACK_DONE:
    ; Descartar el descriptor reentrante (4 words) y entrar al cuerpo del DEF
    POP     BC                      ; DEST_SEG
    POP     BC                      ; FORMAL_IY
    POP     IY                      ; IY = BODY_IY
    POP     BC                      ; RET_SLOT
    ; SP apunta ahora exactamente al primer LOCCHK de SAVLOC!
    JP      XEQ

; --- Helpers de limpieza segura ante errores de argumentos o DEF ---
@BIND_ERR_MISMAT:
    LD      A, 6                    ; "Type mismatch"
    JR      @BIND_UNWIND
@BIND_ERR_BADARGS:
    LD      A, 31                   ; "Bad arguments"
@BIND_UNWIND:
    LD      (REM_ERR_CODE), A
    ; 1. Vaciar cualquier argumento pendiente en la pila hasta el centinela 0FFh
@DRAIN_ARGS:
    POP     BC
    LD      A, B
    CP      0FFH
    JR      Z, @DRAIN_DONE
    BIT     7, B
    JR      NZ, @DRAIN_STR
    POP     HL                      ; Descartar MSW
    POP     HL                      ; Descartar LSW
    JR      @DRAIN_ARGS
@DRAIN_STR:
    LD      A, C
    OR      A
    JR      Z, @DRAIN_ARGS
    LD      B, 0
    LD      HL, 0
    ADD     HL, SP
    ADD     HL, BC
    LD      SP, HL
    JR      @DRAIN_ARGS
@DRAIN_DONE:
    ; 2. Descartar descriptor reentrante (4 words)
    POP     BC
    POP     BC
    POP     BC
    POP     BC
    ; 3. Desenrollar locales de SAVLOC en DEST_SEG y restaurar llamador
@UNWIND_LOCALS:
    XOR     A
    CALL    RESLOC
    JR      NZ, @UNWIND_LOCALS
    CALL    SAVE_CTX_CUR
    POP     BC                      ; Descartar RPROCHK / RFNCHK
    POP     AF                      ; Recuperar CALLER_SEG
    CALL    SELECT_SEGMENT_P2
    CALL    LOAD_CTX_CUR
    POP     IY                      ; Recuperar CALLER_RET_IY
    LD      A, (REM_ERR_CODE)
    JP      ERROR

@RESTORE_AND_ERROR:
    LD      (REM_ERR_CODE), A
    LD      A, (REM_CALLER_SEG)
    CALL    SELECT_SEGMENT_P2
    CALL    LOAD_CTX_CUR
    LD      IY, (REM_CALLER_IY)
    LD      A, (REM_ERR_CODE)
    JP      ERROR

; -----------------------------------------------------------------------------
; ENDPR_REM: Retorno desde ENDPRO al encontrar RPROCHK en la pila
; -----------------------------------------------------------------------------
ENDPR_REM:
    CALL    SAVE_CTX_CUR            ; Guardar estado del segmento libreria
    POP     AF                      ; Recuperar segmento del llamador
    CALL    SELECT_SEGMENT_P2
    CALL    LOAD_CTX_CUR            ; Restaurar contexto del llamador
    POP     IY                      ; Restaurar IY tras el nombre o ')' del PROC
    JP      XEQ

; -----------------------------------------------------------------------------
; FNEND_REM: Retorno desde FNEND (=) al encontrar RFNCHK en la pila
; Preserva A'B'C'D'E' (resultado numerico o longitud) y ACCS (resultado string)
; -----------------------------------------------------------------------------
FNEND_REM:
    CALL    SAVE_CTX_CUR            ; Guardar estado del segmento libreria
    POP     AF                      ; Recuperar segmento del llamador
    CALL    SELECT_SEGMENT_P2
    CALL    LOAD_CTX_CUR            ; Restaurar contexto del llamador
    JP      FNEND3                  ; Pop IY, desempaqueta resultado y RET a EXPR


; =============================================================================
; RESTAURACION DE PROGRAMA PRINCIPAL EN ERROR DE LIBRERIA + CAMBIO DE CONTEXTO
; POR TECLAS DE FUNCION (F1=MAIN, F2..F10=LIB 1..9) CON SCREEN 0/1 Y COLORES
; =============================================================================
CTX_RDSLT       EQU 000CH       ; Leer byte de slot (A=slot, HL=addr -> A; deja DI)
CTX_CALSLT      EQU 001CH       ; Llamada inter-slot a ROM BIOS
CTX_CHGCLR      EQU 0062H       ; Aplicar FORCLR/BAKCLR/BDRCLR en VDP
CTX_EXPTBL      EQU 0FCC1H      ; Slot de Main ROM BIOS
CTX_MSXVER      EQU 002DH       ; Byte version MSX en Main ROM (0=MSX1, >=1=MSX2+)
CTX_SCRMOD      EQU 0FCAFH      ; Modo de pantalla actual
CTX_FORCLR      EQU 0F3E9H      ; Color de texto
CTX_BAKCLR      EQU 0F3EAH      ; Color de fondo
CTX_BDRCLR      EQU 0F3EBH      ; Color de borde

; Tabla de 10 pares (FORCLR, BAKCLR/BDRCLR) legibles para F1..F10
CTX_COLOR_TBL:
    DEFB    15, 4               ; F1  (MAIN):  Blanco sobre Azul oscuro
    DEFB    11, 1               ; F2  (LIB 1): Amarillo claro sobre Negro
    DEFB     3, 1               ; F3  (LIB 2): Verde claro sobre Negro
    DEFB     7, 4               ; F4  (LIB 3): Cian sobre Azul oscuro
    DEFB    15, 6               ; F5  (LIB 4): Blanco sobre Rojo oscuro
    DEFB    11, 4               ; F6  (LIB 5): Amarillo claro sobre Azul oscuro
    DEFB     9, 1               ; F7  (LIB 6): Rojo claro sobre Negro
    DEFB    15, 12              ; F8  (LIB 7): Blanco sobre Verde oscuro
    DEFB    13, 1               ; F9  (LIB 8): Magenta sobre Negro
    DEFB    14, 4               ; F10 (LIB 9): Gris sobre Azul oscuro

; -----------------------------------------------------------------------------
; RESTORE_MAIN_ON_ERROR:
; Llamada desde ERROR2 (main.asm) tras imprimir el error y cerrar archivos.
; Si el segmento activo en P2 es una libreria, restaura limpiamente el
; programa principal (MAIN_SEGMENT + contexto + HIMEM), preservando ERR/ERL/ERRTXT.
; -----------------------------------------------------------------------------
RESTORE_MAIN_ON_ERROR:
    CALL    GET_CURRENT_SEGMENT_P2
    LD      HL, MAIN_SEGMENT
    CP      (HL)
    JR      NZ, @RME_CHK_ESC
    ; Ya estamos en MAIN_SEGMENT: limpiar flags de seguridad
    XOR     A
    LD      (IN_INSTALL), A
    LD      (INSTALL_PHASE), A
    LD      (EDIT_CTX_IDX), A
    RET

@RME_CHK_ESC:
    ; Si el usuario esta editando esta libreria (F2..F10) y pulsa ESC (ERR=17),
    ; permanecer en la libreria sin volver al programa principal.
    LD      A, (EDIT_CTX_IDX)
    OR      A
    JR      Z, @RME_DO_RESTORE
    LD      A, (ERR)
    CP      17                  ; Error 17 = "Escape"
    RET     Z

@RME_DO_RESTORE:
    ; 1. Preservar ERR, ERL y ERRTXT para que PRINT ERR, ERL, REPORT$ funcionen en MAIN
    LD      A, (ERR)
    LD      (RME_SAV_ERR), A
    LD      HL, (ERL)
    LD      (RME_SAV_ERL), HL
    LD      HL, (ERRTXT)
    LD      (RME_SAV_TXT), HL

    ; 2. Gestionar estado segun fase de INSTALL
    LD      A, (INSTALL_PHASE)
    CP      1
    JR      NZ, @RME_CHK_PH2
    ; Fallo durante LOAD0 (ej. File not found): desregistrar segmento vacio
    LD      A, (TOTAL_SEGMENTS)
    OR      A
    JR      Z, @RME_SKIP_SAVE
    DEC     A
    LD      (TOTAL_SEGMENTS), A
    JR      @RME_SKIP_SAVE

@RME_CHK_PH2:
    CP      2
    JR      NZ, @RME_SAVE_LIB
    ; Fallo durante ejecucion del init tras LOAD0: restaurar HIMEM real en el contexto
    ; de la libreria antes de guardarla para poder editarla con F2..Fn
    LD      HL, (START_OF_P2 + USER - ACCS + 1)
    LD      (HIMEM), HL

@RME_SAVE_LIB:
    CALL    SAVE_CTX_CUR        ; Guarda estado/ediciones de la libreria en su P2

@RME_SKIP_SAVE:
    XOR     A
    LD      (IN_INSTALL), A
    LD      (INSTALL_PHASE), A
    LD      (EDIT_CTX_IDX), A

    ; 3. Mapear MAIN_SEGMENT y restaurar su contexto completo (PAGE, LOMEM, FREE, HIMEM...)
    LD      A, (MAIN_SEGMENT)
    CALL    SELECT_SEGMENT_P2
    CALL    LOAD_CTX_CUR

    ; 4. Restaurar ERR, ERL, ERRTXT
    LD      A, (RME_SAV_ERR)
    LD      (ERR), A
    LD      HL, (RME_SAV_ERL)
    LD      (ERL), HL
    LD      HL, (RME_SAV_TXT)
    LD      (ERRTXT), HL

    ; 5. Si estamos en modo texto (SCRMOD == 0), restaurar visualmente el color de F1
    LD      A, (CTX_SCRMOD)
    OR      A
    RET     NZ
    XOR     A                   ; Indice 0 = F1 (MAIN)
    JP      APPLY_CTX_COLOR

; -----------------------------------------------------------------------------
; SWITCH_EDIT_CONTEXT:
; Cambia al contexto del programa principal (A=0 -> F1) o libreria n (A=1..9 -> F2..F10).
; Solo debe llamarse desde modo edicion (OSLINE con CURLIN=0 y AUTONO=0).
;   Inputs:  A = indice de contexto (0=F1/MAIN, 1..9=F2..F10/LIB 1..9)
;   Outputs: Carry = 0 si se cambio/selecciono contexto
;            Carry = 1 si no existe la libreria solicitada (no cambia nada)
; Preserva: HL, IX, IY
; -----------------------------------------------------------------------------
SWITCH_EDIT_CONTEXT:
    PUSH    HL
    PUSH    IX
    PUSH    IY
    PUSH    DE
    PUSH    BC

    LD      B, A                ; B = indice solicitado (0..9)
    OR      A
    JR      NZ, @SEC_IS_LIB
    LD      A, (MAIN_SEGMENT)
    LD      C, A                ; C = segmento destino (MAIN)
    JR      @SEC_VALID

@SEC_IS_LIB:
    LD      A, (TOTAL_SEGMENTS)
    CP      B                   ; Carry=1 si TOTAL_SEGMENTS < B (no existe libreria B)
    JR      C, @SEC_NO_LIB
    LD      E, B
    DEC     E                   ; Indice 0-based en RESERVED_SEGMENTS
    LD      D, 0
    LD      HL, RESERVED_SEGMENTS
    ADD     HL, DE
    LD      C, (HL)             ; C = segmento de la libreria destino

@SEC_VALID:
    ; Cancelar AUTO y TRACE por seguridad
    LD      HL, 0
    LD      (AUTONO), HL
    LD      (TRACEN), HL

    ; Cambiar segmento y contexto solo si es distinto al actual en P2
    CALL    GET_CURRENT_SEGMENT_P2
    CP      C
    JR      Z, @SEC_SAME_SEG
    PUSH    BC
    CALL    SAVE_CTX_CUR        ; Guardar contexto saliente
    POP     BC
    LD      A, C
    CALL    SELECT_SEGMENT_P2   ; Seleccionar segmento destino en Pagina 2
    PUSH    BC
    CALL    LOAD_CTX_CUR        ; Cargar contexto entrante
    POP     BC

@SEC_SAME_SEG:
    LD      A, B
    LD      (EDIT_CTX_IDX), A

    ; Seleccionar Screen 0 (MSX1: MODE 0, 40 cols) o Screen 0/80 (MSX2+: MODE 1)
    ; y aplicar color legible especifico para esta tecla F
    PUSH    BC
    CALL    APPLY_CTX_SCREEN
    POP     BC
    LD      A, B
    PUSH    BC
    CALL    APPLY_CTX_COLOR
    POP     BC

    ; Mostrar indicador breve [F1: MAIN] o [F2: LIB 1] ... [F10: LIB 9]
    LD      A, B
    CALL    PRINT_CTX_BANNER

    OR      A                   ; Carry = 0 (exito)
    JR      @SEC_EXIT

@SEC_NO_LIB:
    SCF                         ; Carry = 1 (libreria inexistente, no cambia)

@SEC_EXIT:
    POP     BC
    POP     DE
    POP     IY
    POP     IX
    POP     HL
    RET

; -----------------------------------------------------------------------------
; APPLY_CTX_SCREEN:
; Lee MSXVER (002Dh) desde Main ROM via RDSLT (000Ch):
;   - MSX1 (0):     VDU 22, 0 (MODE 0 -> SCREEN 0, 40 columnas)
;   - MSX2+ (>= 1): VDU 22, 1 (MODE 1 -> SCREEN 0, 80 columnas)
; -----------------------------------------------------------------------------
APPLY_CTX_SCREEN:
    LD      A, (CTX_EXPTBL)
    LD      HL, CTX_MSXVER
    CALL    CTX_RDSLT
    EI                          ; RDSLT deja interrupciones deshabilitadas
    OR      A
    LD      B, 0                ; MSX1 -> MODE 0 (SCREEN 0, 40 cols)
    JR      Z, @ACS_SET
    LD      B, 1                ; MSX2/2+/TR -> MODE 1 (SCREEN 0, 80 cols)
@ACS_SET:
    LD      A, 22               ; VDU 22, mode
    CALL    WRITE_VDU
    LD      A, B
    JP      WRITE_VDU

; -----------------------------------------------------------------------------
; APPLY_CTX_COLOR:
; Aplica el par de colores legible de CTX_COLOR_TBL para el indice A (0..9)
; escribiendo FORCLR/BAKCLR/BDRCLR y llamando a BIOS CHGCLR (0062h) via CALSLT.
; -----------------------------------------------------------------------------
APPLY_CTX_COLOR:
    CP      10
    JR      C, @ACC_OK
    XOR     A
@ACC_OK:
    ADD     A, A                ; * 2 bytes por entrada
    LD      E, A
    LD      D, 0
    LD      HL, CTX_COLOR_TBL
    ADD     HL, DE
    LD      A, (HL)
    LD      (CTX_FORCLR), A
    INC     HL
    LD      A, (HL)
    LD      (CTX_BAKCLR), A
    LD      (CTX_BDRCLR), A
    PUSH    IX
    PUSH    IY
    LD      A, (CTX_SCRMOD)
    LD      IX, CTX_CHGCLR
    LD      IY, (CTX_EXPTBL - 1)
    CALL    CTX_CALSLT
    POP     IY
    POP     IX
    RET

; -----------------------------------------------------------------------------
; PRINT_CTX_BANNER: Imprime "[F1: MAIN]" o "[F2: LIB 1]" .. "[F10: LIB 9]" + CRLF
; Entrada: A = indice (0..9)
; -----------------------------------------------------------------------------
PRINT_CTX_BANNER:
    PUSH    AF
    LD      A, '['
    CALL    OUTCHR
    LD      A, 'F'
    CALL    OUTCHR
    POP     AF
    PUSH    AF
    CP      9
    JR      NZ, @PCB_1DIG
    LD      A, '1'
    CALL    OUTCHR
    LD      A, '0'
    CALL    OUTCHR
    JR      @PCB_MID
@PCB_1DIG:
    ADD     A, '1'
    CALL    OUTCHR
@PCB_MID:
    POP     AF
    OR      A
    JR      NZ, @PCB_LIB
    CALL    TELL
    DEFM    ": MAIN]"
    DEFB    0
    JP      CRLF
@PCB_LIB:
    PUSH    AF
    CALL    TELL
    DEFM    ": LIB "
    DEFB    0
    POP     AF
    ADD     A, '0'
    CALL    OUTCHR
    LD      A, ']'
    CALL    OUTCHR
    JP      CRLF
