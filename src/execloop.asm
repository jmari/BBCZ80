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
    CALL SELECT_SEGMENT_P2  
    CALL COPY_ACTIVE_CONTEXT_TO_P2
    ; --- PARTE 2: Limpieza de Pila y Carga ---  
INIT_CONTEXT:
    CALL INIT_CONTEXT_IN_A_SEGMENT
    CALL LOAD0       ; Carga el archivo desde disco/dispositivo a la dirección PAGE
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
    JP RESTORE_HIMEM   
BACK_TO_P2:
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
BRAKET:	CALL	NXT
	INC	IY
	CP	')'
	JR NZ,BRAKET
  
    JP      XEQ
; =============================================================================
; PASO 1 Y 2: LLAMADA A PROC Y FN REMOTOS SIN PARAMETROS EN PAGINA 2
;             MARCOS DE PILA: RPROCHK (ENDPROC) Y RFNCHK (FNEND / =)
; =============================================================================
TDEF            EQU 0DDH
TFN_TOK         EQU 0A4H
REM_NAME_BUF:   DEFS 32             ; Copia del token (TPROC/TFN) + nombre + CR
REM_CALLER_SEG: DEFB 0              ; Segmento del llamador
REM_CALLER_IY:  DEFW 0              ; Puntero de retorno en el llamador
REM_IS_FN:      DEFB 0              ; 0 = PROC remoto, 1 = FN remota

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
    JP      Z, @REM_NOT_FOUND_FAST

    ; 1. Registrar si es FN (1) o PROC (0) y copiar token + nombre a REM_NAME_BUF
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
    CALL    RANGE                   ; Caracter valido de nombre (incluye $, %, etc.)?
    JR      C, @NAME_DONE
    CP      '('                     ; Detener si hubiera '('
    JR      Z, @NAME_DONE
    LD      (DE), A
    INC     DE
    INC     IY
    JR      @COPY_NAME
@NAME_DONE:
    LD      A, CR
    LD      (DE), A                 ; Terminador para GETDEF

    ; 2. Guardar estado del llamador
    LD      (REM_CALLER_IY), IY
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
    LD      A, (REM_CALLER_SEG)
    CALL    SELECT_SEGMENT_P2
    CALL    LOAD_CTX_CUR
    LD      IY, (REM_CALLER_IY)
@REM_NOT_FOUND_FAST:
    LD      A, 29
    JP      ERROR                   ; "No such FN/PROC"

; 5. Encontrado en el segmento actualmente mapeado en Pagina 2
@FOUND_REMOTE:
    POP     BC                      ; Descartar HL de @SCAN_SEGS
    POP     BC                      ; Descartar contador B de @SCAN_SEGS

    LD      E, (HL)                 ; DE = direccion del cuerpo de DEF PROC / DEF FN
    INC     HL
    LD      D, (HL)

    ; Reemplazar marco local (PROCHK/FNCHK + AF) por marco remoto (RPROCHK/RFNCHK)
    POP     BC                      ; Descartar PROCHK o FNCHK
    POP     AF                      ; Descartar AF de PROC: o FN:

    LD      HL, (REM_CALLER_IY)
    PUSH    HL                      ; [SP+4]: IY de retorno en el llamador
    LD      A, (REM_CALLER_SEG)
    PUSH    AF                      ; [SP+2]: Segmento del llamador
    LD      A, (REM_IS_FN)
    OR      A
    LD      HL, RPROCHK
    JR      Z, @PUSH_REM_CHK
    LD      HL, RFNCHK
@PUSH_REM_CHK:
    PUSH    HL                      ; [SP+0]: Marcador RPROCHK o RFNCHK

    PUSH    DE
    POP     IY                      ; IY = inicio del DEF PROC / DEF FN remoto
    JP      XEQ

; -----------------------------------------------------------------------------
; ENDPR_REM: Retorno desde ENDPRO al encontrar RPROCHK en la pila
; -----------------------------------------------------------------------------
ENDPR_REM:
    CALL    SAVE_CTX_CUR            ; Guardar estado del segmento libreria
    POP     AF                      ; Recuperar segmento del llamador
    CALL    SELECT_SEGMENT_P2
    CALL    LOAD_CTX_CUR            ; Restaurar contexto del llamador
    POP     IY                      ; Restaurar IY tras el nombre del PROC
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
