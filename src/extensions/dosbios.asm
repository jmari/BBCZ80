; ==============================================================================
; dosbios.asm (DOS.LIB) - Extension MSX-DOS 2 / Nextor + Captura de Consola
; Ensamblado objetivo: z88dk-z80asm (ORG 4000h, Pagina 1) para MSX-DOS 2
; Autocontenido (0 EXTERN, 0 PUBLIC, sin mapper.asm, 0 bytes reservados en P3)
;
; DEVICE_ID = 155 (9Bh)  |  Version 1.0 (0100h)
; Regla BDOS: NUNCA pasar punteros de Pagina 1 (4000h..7FFFh) a 0005h.
;             Todas las rutas, FIBs y bloques de disco pasan por 0080h..00FFh.
;
; Funciones EXTBIO (D = 155, E = funcion):
;   E =  0 : FUNC_PRESENCE  -> A=155, BC=0100h, L=seg P1, nombre en 0F8BFh
;   E =  1 : FUNC_OSCLI     -> HL=0080h (cmd ASCIIZ), BC=BDOS0 -> A=0 OK / FFh
;   E =  2 : FUNC_DOS_VER   -> SYS 155,2 TO dos%, nxt%, is_nxt%
;   E =  3 : FUNC_GETENV    -> SYS 155,3,addr% TO err%, len% (0=0080h)
;   E =  4 : FUNC_SETENV    -> SYS 155,4,addr% TO err% ("VAR=VAL" en addr%/0080h)
;   E =  5 : FUNC_FREE      -> SYS 155,5,drv% TO kb_lo%, kb_hi%, err%
;   E =  6 : FUNC_ATTR      -> SYS 155,6,addr%,set%,val% TO err%, attr%
;   E =  7 : FUNC_COPY      -> SYS 155,7,src%,dst% TO err%, lo%, hi%
;   E =  8 : FUNC_DATETIME  -> SYS 155,8 TO year%, md%, hm%, sec%
;   E =  9 : FUNC_DRIVERS   -> SYS 155,9,id% TO found%, ver%, kbuf_cnt%
;   E = 10 : FUNC_EXIT      -> SYS 155,10,code% (_TERM 62h)
;   E = 11 : FUNC_HOOK_INIT -> Interno cmos.asm: HL=&CAP_FLAG, BC=BDOS0
;   E = 12 : FUNC_CAP_CTL   -> SYS 155,12,mode% TO len%, ovf%, cur_mode%
;                              mode: 0=OFF, 1=ON+eco, 2=ON silent, 3=status, 4=rewind
;   E = 13 : FUNC_CAP_LINE  -> SYS 155,13,dst%,max% TO n%, rem% (term CR -> $dst%)
;   E = 14 : FUNC_CAP_READ  -> SYS 155,14,dst%,max% TO n%, rem% (bytes crudos)
;   E = 15 : FUNC_CAP_PUTC  -> Interno cmos.asm::WRCH: A=char -> CAP_BUF (4 KB)
; ==============================================================================

; --- Constantes del sistema MSX / MSX-DOS 2 ---
BDOS            EQU 0005h       ; Punto de entrada BDOS MSX-DOS 2
DMA_BUF         EQU 0080h       ; 0080h..00FFh (128 B en Pagina 0 para BDOS)
DMA_PATH1       EQU 0080h       ; 0080h..00BFh (64 B ruta / nombre env)
DMA_VAL         EQU 00A0h       ; 00A0h..00FFh (96 B valor env para _GENV/_SENV)
DMA_FIB         EQU 00C0h       ; 00C0h..00FFh (64 B FIB exacto para _FFIRST/_FNEXT)
KBUF_CNT        EQU 0F55Ch      ; Contador de drivers instalados en KBUF (0..9)
KFUNC           EQU 0F8BFh      ; Slot 4 de FNKSTR (16 B, sin colision con 150..154)
HOKVLD          EQU 0FB20h      ; Bit 0 = Extended BIOS valida
EXTBIO          EQU 0FFCAh      ; Vector Extended BIOS
GET_P1_OFFSET   EQU 21h         ; Offset GET_P1 en tabla del mapper DOS2

; --- Funciones BDOS MSX-DOS 2 / Nextor ---
DOS_CONOUT      EQU 02h         ; Salida de caracter por consola (E=char)
DOS_ALLOC       EQU 1Bh         ; Informacion de asignacion (E=drv)
DOS_GDATE       EQU 2Ah         ; Obtener fecha RTC (HL=year, D=mon, E=day)
DOS_GTIME       EQU 2Ch         ; Obtener hora RTC (H=hr, L=min, D=sec)
DOS_FFIRST      EQU 40h         ; Buscar primera entrada (DE=path, B=attr, IX=FIB)
DOS_FNEXT       EQU 41h         ; Buscar siguiente entrada (IX=FIB)
DOS_OPEN        EQU 43h         ; Abrir handle (DE=path, A=mode -> B=h)
DOS_CREATE      EQU 44h         ; Crear archivo (DE=path, A=mode, B=attr -> B=h)
DOS_CLOSE       EQU 45h         ; Cerrar handle (B=h)
DOS_READ        EQU 48h         ; Leer handle (B=h, DE=buf, HL=len -> HL=read)
DOS_WRITE       EQU 49h         ; Escribir handle (B=h, DE=buf, HL=len -> HL=wr)
DOS_ATTR        EQU 50h         ; Obtener/cambiar atributos (DE=path, A=0/1, L=attr)
DOS_FLUSH       EQU 5Fh         ; Volcar buffers de disco (B=drv, D=0)
DOS_TERM        EQU 62h         ; Terminar proceso con codigo de error (B=err)
DOS_EXPLAIN     EQU 66h         ; Explicar codigo de error (B=err, DE=buf)
DOS_GENV        EQU 6Bh         ; Leer variable de entorno (HL=name, DE=val, B=sz)
DOS_SENV        EQU 6Ch         ; Fijar variable de entorno (HL=name, DE=val)
DOS_FENV        EQU 6Dh         ; Listar variables (DE=1..N, HL=buf, B=sz)
DOS_DOSVER      EQU 6Fh         ; Version MSX-DOS 2 / Nextor

ERR_EOF         EQU 0C7h        ; .EOF
ERR_NOFIL       EQU 0D7h        ; .NOFIL
CAP_SIZE        EQU 4096        ; Buffer de captura de consola: 4 KB en Pagina 1
CR              EQU 0Dh
LF              EQU 0Ah
BSLASH          EQU 5Ch

    ORG 4000h

; ==============================================================================
; CABECERA EXTBIO ESTANDAR (ORG 4000h, DEVICE_ID = 155 / 9Bh)
; ==============================================================================
START_OF_DEVICE_HANDLER:
                JR      EXEC_DOS_FUNCTION       ; +0  (4000h..4001h)
DEVICE_ID:      DEFB    155                     ; +2  (4002h) ID libre tras 150..154
DEVICE_NAME:    DEFM    "MSX DOS2 Driver", 0    ; +3..+12h (16 bytes exactos)
DEVICE_VERSION: DEFW    0100h                   ; +13h..+14h (Version 1.0)

; ==============================================================================
; DESPACHADOR PRINCIPAL EXTBIO (D = 155, E = 0..15)
; ==============================================================================
EXEC_DOS_FUNCTION:
                PUSH    AF
                LD      A, E
                CP      16
                JR      NC, EDF_UNKNOWN
                ; Despacho por tabla preservando BC, DE, HL, IX, IY ([SP]=AF orig)
                PUSH    HL
                LD      L, A
                LD      H, 0
                ADD     HL, HL
                PUSH    DE
                LD      DE, DOS_FN_TABLE
                ADD     HL, DE
                LD      E, (HL)
                INC     HL
                LD      D, (HL)
                EX      DE, HL
                POP     DE
                EX      (SP), HL
                RET
EDF_UNKNOWN:
                POP     AF
                RET

DOS_FN_TABLE:
                DEFW    FUNC_PRESENCE           ; E =  0
                DEFW    FUNC_OSCLI              ; E =  1
                DEFW    FUNC_DOS_VER            ; E =  2
                DEFW    FUNC_GETENV             ; E =  3
                DEFW    FUNC_SETENV             ; E =  4
                DEFW    FUNC_FREE               ; E =  5
                DEFW    FUNC_ATTR               ; E =  6
                DEFW    FUNC_COPY               ; E =  7
                DEFW    FUNC_DATETIME           ; E =  8
                DEFW    FUNC_DRIVERS            ; E =  9
                DEFW    FUNC_EXIT               ; E = 10
                DEFW    FUNC_HOOK_INIT          ; E = 11
                DEFW    FUNC_CAP_CTL            ; E = 12
                DEFW    FUNC_CAP_LINE           ; E = 13
                DEFW    FUNC_CAP_READ           ; E = 14
                DEFW    FUNC_CAP_PUTC           ; E = 15

; ==============================================================================
; E = 0 : FUNC_PRESENCE -> A=155, BC=0100h, L=seg P1, nombre en KFUNC (0F8BFh)
; ==============================================================================
FUNC_PRESENCE:
                POP     AF
                PUSH    DE
                LD      HL, DEVICE_NAME
                LD      DE, KFUNC
FP_CP:
                LD      A, (HL)
                LDI
                OR      A
                JR      NZ, FP_CP
                CALL    GET_P1_SEG
                LD      L, A
                LD      H, 0
                POP     DE
                LD      A, (DEVICE_ID)
                LD      BC, (DEVICE_VERSION)
                OR      A
                RET

; Devuelve en A el segmento de RAM mapeado en Pagina 1 (sin mapper.asm)
GET_P1_SEG:
                LD      HL, (MAPPER_GET_P1)
                LD      A, H
                OR      L
                JR      NZ, GP1_CALL
                LD      A, (HOKVLD)
                BIT     0, A
                JR      Z, GP1_FAIL
                PUSH    IX
                PUSH    IY
                XOR     A
                LD      HL, 0000h
                LD      DE, 0402h               ; D=4 (Mapper), E=2 (Jump table)
                CALL    EXTBIO
                POP     IY
                POP     IX
                OR      A
                JR      Z, GP1_FAIL
                LD      A, H
                OR      L
                JR      Z, GP1_FAIL
                LD      DE, GET_P1_OFFSET       ; +21h = GET_P1
                ADD     HL, DE
                LD      (MAPPER_GET_P1), HL
GP1_CALL:
                JP      (HL)
GP1_FAIL:
                XOR     A
                RET

; ==============================================================================
; E = 11 : FUNC_HOOK_INIT (Interno cmos.asm::OSINIT)
; Entrada: HL = &CAP_FLAG (en Pagina 0), BC = BDOS0 (en Pagina 0)
; ==============================================================================
FUNC_HOOK_INIT:
                POP     AF
                LD      (CAP_FLAG_PTR), HL
                LD      (BDOS0_PTR), BC
                XOR     A
                CALL    SET_CAP_MODE            ; Asegura captura apagada al iniciar
                RET

; ==============================================================================
; E = 15 : FUNC_CAP_PUTC (Interno cmos.asm::WRCH)
; Entrada: A = caracter (en [SP+1] por PUSH AF inicial)
; Preserva: BC, DE, HL, IX, IY
; ==============================================================================
FUNC_CAP_PUTC:
                POP     AF                      ; A = caracter
                PUSH    HL
                PUSH    DE
                CALL    CAP_APPEND_BYTE
                POP     DE
                POP     HL
                RET

; Anade byte A al buffer CAP_BUF (4 KB en P1). Preserva BC, IX, IY.
CAP_APPEND_BYTE:
                LD      HL, (CAP_LEN)
                LD      DE, CAP_SIZE
                PUSH    AF
                OR      A
                SBC     HL, DE
                JR      NC, CAB_OVF             ; >= 4096 -> overflow
                LD      HL, (CAP_LEN)
                LD      DE, CAP_BUF
                ADD     HL, DE
                POP     AF
                LD      (HL), A
                LD      HL, (CAP_LEN)
                INC     HL
                LD      (CAP_LEN), HL
                RET
CAB_OVF:
                POP     AF
                LD      A, 1
                LD      (CAP_OVF), A
                RET

; Sincroniza CAP_MODE (P1) y *CAP_FLAG_PTR (P0, si esta registrado)
; Entrada: A = modo (0=OFF, 1=TEE, 2=SILENT). Destruye: HL.
SET_CAP_MODE:
                LD      (CAP_MODE), A
                LD      HL, (CAP_FLAG_PTR)
                LD      A, H
                OR      L
                RET     Z
                LD      A, (CAP_MODE)
                LD      (HL), A
                RET

; Devuelve modo de captura efectivo en A (prioriza *CAP_FLAG_PTR en P0)
GET_CAP_MODE:
                LD      HL, (CAP_FLAG_PTR)
                LD      A, H
                OR      L
                JR      Z, GCM_LOCAL
                LD      A, (HL)
                LD      (CAP_MODE), A           ; Sincronizar si ABORT lo puso a 0
                RET
GCM_LOCAL:
                LD      A, (CAP_MODE)
                RET

; ==============================================================================
; E = 12 : FUNC_CAP_CTL -> SYS 155, 12, mode% TO len%, ovf%, cur_mode%
;   mode% = 0: OFF (conserva contenido)
;   mode% = 1: limpia buffer + ON con eco (tee)
;   mode% = 2: limpia buffer + ON silencioso
;   mode% = 3: consultar estado sin cambiar nada
;   mode% = 4: rebobinar cursor de lectura (CAP_RD = 0)
; ==============================================================================
FUNC_CAP_CTL:
                POP     AF
                PUSH    IX
                PUSH    IY
                PUSH    HL                      ; HL = SCRAP
                LD      A, (HL)                 ; A = mode% (byte bajo)
                CP      3
                JR      Z, FCC_RET              ; 3 = solo consulta
                CP      4
                JR      Z, FCC_REWIND           ; 4 = rebobinar cursor lectura
                OR      A
                JR      Z, FCC_SET              ; 0 = OFF sin borrar buffer
                CP      3
                JR      NC, FCC_RET             ; >4 ignorar
                ; mode 1 o 2: limpiar buffer y activar
                PUSH    AF
                CALL    CAP_RESET_BUF
                POP     AF
FCC_SET:
                CALL    SET_CAP_MODE
                JR      FCC_RET
FCC_REWIND:
                LD      HL, 0
                LD      (CAP_RD), HL
FCC_RET:
                POP     HL                      ; HL = SCRAP
                LD      DE, (CAP_LEN)
                LD      (HL), E                 ; ret1 = len%
                INC     HL
                LD      (HL), D
                INC     HL
                LD      A, (CAP_OVF)
                LD      (HL), A                 ; ret2 = ovf%
                INC     HL
                LD      (HL), 0
                INC     HL
                PUSH    HL
                CALL    GET_CAP_MODE
                POP     HL
                LD      (HL), A                 ; ret3 = cur_mode%
                INC     HL
                LD      (HL), 0
                POP     IY
                POP     IX
                XOR     A
                RET

CAP_RESET_BUF:
                LD      HL, 0
                LD      (CAP_LEN), HL
                LD      (CAP_RD), HL
                XOR     A
                LD      (CAP_OVF), A
                RET

; ==============================================================================
; E = 13 : FUNC_CAP_LINE -> SYS 155, 13, dst%, max% TO n%, rem%
; Lee la siguiente linea de CAP_BUF (sin CR/LF) a dst% (0=0080h), terminada en CR
; para leerla directamente con $dst% en BBC BASIC.
; ==============================================================================
FUNC_CAP_LINE:
                POP     AF
                PUSH    IX
                PUSH    IY
                PUSH    HL                      ; [SP] = SCRAP
                CALL    CAP_PARSE_ARGS          ; DE=dst, BC=max (1..255), HL=rem
                LD      A, H
                OR      L
                JR      Z, FCL_EMPTY            ; No quedan bytes
                LD      (TMP_W1), HL            ; TMP_W1 = bytes restantes
                LD      HL, (CAP_RD)
                LD      IX, CAP_BUF
                PUSH    DE
                EX      DE, HL
                ADD     IX, DE                  ; IX = CAP_BUF + CAP_RD
                POP     DE                      ; DE = dst
                LD      HL, 0                   ; HL = chars escritos en linea
FCL_LP:
                ; Quedan bytes por leer en CAP_BUF?
                PUSH    HL
                LD      HL, (TMP_W1)
                LD      A, H
                OR      L
                POP     HL
                JR      Z, FCL_DONE
                LD      A, (IX+0)
                INC     IX
                PUSH    HL
                LD      HL, (CAP_RD)
                INC     HL
                LD      (CAP_RD), HL
                LD      HL, (TMP_W1)
                DEC     HL
                LD      (TMP_W1), HL
                POP     HL
                CP      CR
                JR      Z, FCL_LP               ; Ignorar CR
                CP      LF
                JR      Z, FCL_DONE             ; Fin de linea!
                ; Si aun cabe en max% (BC > 0), almacenar en (DE)
                LD      A, B
                OR      C
                JR      Z, FCL_LP               ; Linea mas larga que max%: descartar resto hasta LF
                LD      A, (IX-1)
                LD      (DE), A
                INC     DE
                INC     HL
                DEC     BC
                JR      FCL_LP
FCL_EMPTY:
                LD      HL, 0
FCL_DONE:
                LD      A, CR
                LD      (DE), A                 ; Terminador CR para $dst% en BBC BASIC
                JR      FCR_WRITE_RET

; ==============================================================================
; E = 14 : FUNC_CAP_READ -> SYS 155, 14, dst%, max% TO n%, rem%
; Lee bloque crudo de hasta max% bytes desde CAP_BUF a dst% (0=0080h).
; ==============================================================================
FUNC_CAP_READ:
                POP     AF
                PUSH    IX
                PUSH    IY
                PUSH    HL                      ; [SP] = SCRAP
                CALL    CAP_PARSE_ARGS          ; DE=dst, BC=max, HL=rem
                LD      A, H
                OR      L
                JR      Z, FCR_ZERO
                ; n = min(rem, max)
                PUSH    HL
                OR      A
                SBC     HL, BC                  ; rem < max?
                POP     HL
                JR      C, FCR_USE_REM
                LD      H, B
                LD      L, C                    ; HL = max
FCR_USE_REM:
                LD      A, H
                OR      L
                JR      Z, FCR_ZERO
                LD      B, H
                LD      C, L                    ; BC = n
                PUSH    BC                      ; Guardar n
                LD      HL, (CAP_RD)
                PUSH    HL
                ADD     HL, BC
                LD      (CAP_RD), HL            ; Avanzar CAP_RD += n
                POP     HL
                PUSH    DE
                LD      DE, CAP_BUF
                ADD     HL, DE                  ; HL = CAP_BUF + CAP_RD_old
                POP     DE                      ; DE = dst
                LDIR
                POP     HL                      ; HL = n
                JR      FCR_WRITE_RET
FCR_ZERO:
                LD      HL, 0
FCR_WRITE_RET:
                ; Guardar n% (HL) y rem% (CAP_LEN - CAP_RD) en SCRAP
                EX      DE, HL                  ; DE = n%
                POP     HL                      ; HL = SCRAP
                LD      (HL), E
                INC     HL
                LD      (HL), D
                INC     HL
                PUSH    HL
                LD      HL, (CAP_LEN)
                LD      DE, (CAP_RD)
                OR      A
                SBC     HL, DE                  ; HL = rem%
                EX      DE, HL
                POP     HL
                LD      (HL), E
                INC     HL
                LD      (HL), D
                POP     IY
                POP     IX
                XOR     A
                RET

; Helper para E=13/14: lee dst% (SCRAP+0), max% (SCRAP+2) -> DE=dst, BC=max, HL=rem
CAP_PARSE_ARGS:
                LD      E, (HL)
                INC     HL
                LD      D, (HL)                 ; DE = dst%
                INC     HL
                LD      C, (HL)
                INC     HL
                LD      B, (HL)                 ; BC = max%
                LD      A, D
                OR      E
                JR      NZ, CPA_DST_OK
                LD      DE, DMA_BUF             ; dst%=0 -> usar 0080h (max 127 B)
                LD      A, B
                OR      A
                JR      NZ, CPA_CLAMP_DMA
                LD      A, C
                CP      128
                JR      C, CPA_DST_OK
CPA_CLAMP_DMA:
                LD      BC, 127
CPA_DST_OK:
                LD      A, B
                OR      C
                JR      NZ, CPA_MAX_OK
                LD      BC, 127                 ; max%=0 -> 127 por defecto
CPA_MAX_OK:
                LD      HL, (CAP_LEN)
                PUSH    DE
                LD      DE, (CAP_RD)
                OR      A
                SBC     HL, DE                  ; HL = rem
                JR      NC, CPA_REM_OK
                LD      HL, 0
CPA_REM_OK:
                POP     DE
                RET

; ==============================================================================
; E = 2 : FUNC_DOS_VER -> SYS 155, 2 TO dos_ver%, nxt_ver%, is_nxt%
; ==============================================================================
FUNC_DOS_VER:
                POP     AF
                PUSH    IX
                PUSH    IY
                PUSH    HL                      ; [SP] = SCRAP
                CALL    QUERY_DOSVER            ; BC=dos_ver, DE=nxt_ver, A=is_nxt
                POP     HL
                LD      (HL), C
                INC     HL
                LD      (HL), B
                INC     HL
                LD      (HL), E
                INC     HL
                LD      (HL), D
                INC     HL
                LD      (HL), A
                INC     HL
                LD      (HL), 0
                POP     IY
                POP     IX
                XOR     A
                RET

; Consulta _DOSVER (6Fh) con firma Nextor -> BC=kernel, DE=sys/nxt, A=1 si Nextor
QUERY_DOSVER:
                LD      BC, 5A00h + DOS_DOSVER
                LD      HL, 1234h
                LD      DE, 0ABCDh
                LD      IX, 0000h
                CALL    BDOS_SAFE_IX
                PUSH    IX
                POP     HL
                LD      A, H                    ; IXh == 1 -> Nextor
                CP      1
                JR      Z, QDV_NXT
                XOR     A
                RET
QDV_NXT:
                LD      A, 1
                RET

; ==============================================================================
; E = 3 : FUNC_GETENV -> SYS 155, 3, addr% TO err%, len%
; Lee nombre ASCIIZ/CR de addr% (0=0080h), devuelve valor en addr% (term CR+NUL)
; ==============================================================================
FUNC_GETENV:
                POP     AF
                PUSH    IX
                PUSH    IY
                PUSH    HL                      ; [SP] = SCRAP
                LD      E, (HL)
                INC     HL
                LD      D, (HL)                 ; DE = addr%
                LD      A, D
                OR      E
                JR      NZ, FGE_ADDR_OK
                LD      DE, DMA_BUF
FGE_ADDR_OK:
                PUSH    DE                      ; [SP] = addr% destino
                ; Copiar nombre desde DE a DMA_PATH1 (0080h, max 31 B, NUL term)
                EX      DE, HL
                LD      DE, DMA_PATH1
                LD      B, 31
                CALL    COPY_STR_TO_P0
                ; Llamar BDOS _GENV (6Bh): HL=0080h, DE=00A0h, B=95
                LD      HL, DMA_PATH1
                LD      DE, DMA_VAL
                LD      B, 95
                LD      C, DOS_GENV
                CALL    BDOS_SAFE
                POP     DE                      ; DE = addr% destino
                OR      A
                JR      NZ, FGE_ERR
                ; Copiar resultado desde DMA_VAL (00A0h) a DE, contar len y poner CR+0
                LD      HL, DMA_VAL
                LD      BC, 0
FGE_CP:
                LD      A, (HL)
                OR      A
                JR      Z, FGE_END
                LD      (DE), A
                INC     HL
                INC     DE
                INC     BC
                JR      FGE_CP
FGE_END:
                LD      A, CR
                LD      (DE), A                 ; Compatible con $addr% en BBC BASIC
                INC     DE
                XOR     A
                LD      (DE), A                 ; Tambien NUL por seguridad
                POP     HL                      ; HL = SCRAP
                LD      (HL), 0                 ; err% = 0
                INC     HL
                LD      (HL), 0
                INC     HL
                LD      (HL), C                 ; len%
                INC     HL
                LD      (HL), B
                POP     IY
                POP     IX
                XOR     A
                RET
FGE_ERR:
                LD      C, A
                LD      A, CR
                LD      (DE), A
                POP     HL
                LD      (HL), C
                INC     HL
                LD      (HL), 0
                INC     HL
                LD      (HL), 0
                INC     HL
                LD      (HL), 0
                POP     IY
                POP     IX
                XOR     A
                RET

; ==============================================================================
; E = 4 : FUNC_SETENV -> SYS 155, 4, addr% TO err%
; Acepta "NOMBRE=VALOR" (o "NOMBRE=" para borrar) en addr% (0=0080h)
; ==============================================================================
FUNC_SETENV:
                POP     AF
                PUSH    IX
                PUSH    IY
                PUSH    HL                      ; [SP] = SCRAP
                LD      E, (HL)
                INC     HL
                LD      D, (HL)
                LD      A, D
                OR      E
                JR      NZ, FSE_ADDR_OK
                LD      DE, DMA_BUF
FSE_ADDR_OK:
                EX      DE, HL
                CALL    DO_SETENV_FROM_HL       ; A = codigo error DOS2
                POP     HL
                LD      (HL), A
                INC     HL
                LD      (HL), 0
                POP     IY
                POP     IX
                XOR     A
                RET

; Parsea "NAME=VALUE" en HL (term CR o NUL), coloca NAME en 0080h y VALUE en 00A0h
; Llama _SENV (6Ch) y devuelve codigo de error en A.
DO_SETENV_FROM_HL:
                ; Copiar primero a CMD_WORK (P1) para no pisar si HL era 0080h!
                LD      DE, CMD_WORK
                LD      B, 126
DSE_CP0:
                LD      A, (HL)
                OR      A
                JR      Z, DSE_CP0_END
                CP      CR
                JR      Z, DSE_CP0_END
                LD      (DE), A
                INC     HL
                INC     DE
                DJNZ    DSE_CP0
DSE_CP0_END:
                XOR     A
                LD      (DE), A
                ; Separar NAME (hasta '=') -> DMA_PATH1 (0080h), VALUE -> DMA_VAL (00A0h)
                LD      HL, CMD_WORK
                LD      DE, DMA_PATH1
                LD      B, 31
DSE_NAME:
                LD      A, (HL)
                OR      A
                JR      Z, DSE_BAD
                CP      '='
                JR      Z, DSE_GOT_EQ
                CALL    UPCASE_A
                LD      (DE), A
                INC     HL
                INC     DE
                DJNZ    DSE_NAME
DSE_SKIP_EQ:
                LD      A, (HL)
                OR      A
                JR      Z, DSE_BAD
                CP      '='
                JR      Z, DSE_GOT_EQ
                INC     HL
                JR      DSE_SKIP_EQ
DSE_GOT_EQ:
                XOR     A
                LD      (DE), A                 ; NUL fin de NAME en 0080h
                INC     HL                      ; Saltar '='
                LD      DE, DMA_VAL
                LD      B, 94
DSE_VAL:
                LD      A, (HL)
                OR      A
                JR      Z, DSE_VAL_END
                LD      (DE), A
                INC     HL
                INC     DE
                DJNZ    DSE_VAL
DSE_VAL_END:
                XOR     A
                LD      (DE), A                 ; NUL fin de VALUE en 00A0h
                LD      HL, DMA_PATH1
                LD      DE, DMA_VAL
                LD      C, DOS_SENV
                JP      BDOS_SAFE
DSE_BAD:
                LD      A, 0DCh                 ; .IPARM
                RET

; ==============================================================================
; E = 5 : FUNC_FREE -> SYS 155, 5, drv% TO free_kb_lo%, free_kb_hi%, err%
; ==============================================================================
FUNC_FREE:
                POP     AF
                PUSH    IX
                PUSH    IY
                PUSH    HL                      ; [SP] = SCRAP
                LD      E, (HL)                 ; E = drv% (0=actual, 1=A, 2=B...)
                CALL    CALC_DRIVE_FREE         ; DE:HL = free KB, A = err (0/FFh)
                LD      B, A
                POP     IX                      ; IX = SCRAP
                LD      (IX+0), L
                LD      (IX+1), H
                LD      (IX+2), E
                LD      (IX+3), D
                LD      (IX+4), B
                LD      (IX+5), 0
                PUSH    IX
                POP     HL
                POP     IY
                POP     IX
                XOR     A
                RET

; Llama _ALLOC (1Bh) para unidad E -> DE:HL = KB libres, TMP_D1 = KB totales, A = err
CALC_DRIVE_FREE:
                LD      C, DOS_ALLOC
                CALL    BDOS_SAFE               ; A=sec/clu (FFh err), BC=B/sec, DE=tot, HL=free
                CP      0FFh
                JR      NZ, CDF_OK
                LD      HL, 0
                LD      DE, 0
                LD      (TMP_D1_LO), HL
                LD      (TMP_D1_HI), DE
                LD      A, 0FFh
                RET
CDF_OK:
                LD      (TMP_B1), A             ; A = sectores/cluster
                LD      (TMP_W1), DE            ; Total clusters
                PUSH    HL                      ; Guardar free clusters
                EX      DE, HL                  ; HL = tot_clusters
                LD      A, (TMP_B1)
                CALL    MUL16X8_DIV2            ; DE:HL = KB totales
                LD      (TMP_D1_LO), HL
                LD      (TMP_D1_HI), DE
                POP     HL                      ; HL = free clusters
                LD      A, (TMP_B1)
                CALL    MUL16X8_DIV2            ; DE:HL = KB libres
                XOR     A                       ; err = 0
                RET

; Multiplica HL (16-bit) * A (8-bit) / 2 -> resultado 32-bit en DE:HL
MUL16X8_DIV2:
                LD      B, 8
                LD      C, A
                EX      DE, HL                  ; DE = multiplicando
                LD      HL, 0                   ; prod_lo = 0
                LD      (TMP_W2), HL            ; prod_hi = 0
M16_LP:
                SLA     L
                RL      H
                PUSH    HL
                LD      HL, (TMP_W2)
                RL      L
                RL      H
                LD      (TMP_W2), HL
                POP     HL
                SLA     C
                JR      NC, M16_NOADD
                ADD     HL, DE
                JR      NC, M16_NOADD
                PUSH    HL
                LD      HL, (TMP_W2)
                INC     HL
                LD      (TMP_W2), HL
                POP     HL
M16_NOADD:
                DJNZ    M16_LP
                LD      DE, (TMP_W2)
                SRL     D
                RR      E
                RR      H
                RR      L
                RET

; ==============================================================================
; E = 6 : FUNC_ATTR -> SYS 155, 6, addr%, set%, val% TO err%, attr%
; ==============================================================================
FUNC_ATTR:
                POP     AF
                PUSH    IX
                PUSH    IY
                PUSH    HL                      ; [SP] = SCRAP
                LD      E, (HL)
                INC     HL
                LD      D, (HL)                 ; DE = addr%
                INC     HL
                LD      A, (HL)                 ; set% (0=get, 1=set)
                LD      (TMP_B1), A
                INC     HL
                INC     HL
                LD      A, (HL)                 ; val%
                LD      (TMP_B2), A
                LD      A, D
                OR      E
                JR      NZ, FAT_ADDR_OK
                LD      DE, DMA_BUF
FAT_ADDR_OK:
                EX      DE, HL
                LD      DE, DMA_PATH1
                LD      B, 62
                CALL    COPY_STR_TO_P0
                LD      A, (TMP_B2)
                LD      L, A                    ; L = val%
                LD      DE, DMA_PATH1
                LD      A, (TMP_B1)
                OR      A
                JR      Z, FAT_GET
                LD      A, 1
FAT_GET:
                LD      C, DOS_ATTR
                CALL    BDOS_SAFE               ; A = err, L = attr
                LD      B, L
                POP     HL                      ; HL = SCRAP
                LD      (HL), A
                INC     HL
                LD      (HL), 0
                INC     HL
                LD      (HL), B
                INC     HL
                LD      (HL), 0
                POP     IY
                POP     IX
                XOR     A
                RET

; ==============================================================================
; E = 7 : FUNC_COPY -> SYS 155, 7, src%, dst% TO err%, bytes_lo%, bytes_hi%
; ==============================================================================
FUNC_COPY:
                POP     AF
                PUSH    IX
                PUSH    IY
                PUSH    HL                      ; [SP] = SCRAP
                LD      E, (HL)
                INC     HL
                LD      D, (HL)                 ; src%
                INC     HL
                LD      C, (HL)
                INC     HL
                LD      B, (HL)                 ; dst%
                LD      A, D
                OR      E
                JR      NZ, FCP_S_OK
                LD      DE, DMA_PATH1
FCP_S_OK:
                LD      A, B
                OR      C
                JR      NZ, FCP_D_OK
                LD      BC, DMA_FIB             ; 00C0h si dst%=0
FCP_D_OK:
                PUSH    BC
                EX      DE, HL
                LD      DE, PATH_P1
                LD      B, 62
                CALL    COPY_STR_TO_P0
                POP     HL
                LD      DE, PATH_P2
                LD      B, 62
                CALL    COPY_STR_TO_P0
                CALL    DO_FILE_COPY            ; A=err, TMP_D1_LO/HI = bytes copiados
                POP     HL                      ; HL = SCRAP
                LD      (HL), A
                INC     HL
                LD      (HL), 0
                INC     HL
                LD      DE, (TMP_D1_LO)
                LD      (HL), E
                INC     HL
                LD      (HL), D
                INC     HL
                LD      DE, (TMP_D1_HI)
                LD      (HL), E
                INC     HL
                LD      (HL), D
                POP     IY
                POP     IX
                XOR     A
                RET

; Copia PATH_P1 -> PATH_P2 en bloques de 128 B por DMA_BUF (0080h..00FFh)
DO_FILE_COPY:
                LD      HL, 0
                LD      (TMP_D1_LO), HL
                LD      (TMP_D1_HI), HL
                LD      HL, PATH_P1
                LD      DE, DMA_PATH1
                LD      B, 62
                CALL    COPY_STR_TO_P0
                LD      DE, DMA_PATH1
                LD      A, 1                    ; R/O
                LD      C, DOS_OPEN
                CALL    BDOS_SAFE
                OR      A
                RET     NZ
                LD      A, B
                LD      (TMP_H1), A             ; Handle origen
                LD      HL, PATH_P2
                LD      DE, DMA_PATH1
                LD      B, 62
                CALL    COPY_STR_TO_P0
                LD      DE, DMA_PATH1
                XOR     A
                LD      B, 0
                LD      C, DOS_CREATE
                CALL    BDOS_SAFE
                OR      A
                JR      NZ, DFC_ERR_SRC
                LD      A, B
                LD      (TMP_H2), A             ; Handle destino
DFC_LP:
                LD      A, (TMP_H1)
                LD      B, A
                LD      DE, DMA_BUF
                LD      HL, 128
                LD      C, DOS_READ
                CALL    BDOS_SAFE
                CP      ERR_EOF
                JR      Z, DFC_EOF
                OR      A
                JR      NZ, DFC_ERR_BOTH
                LD      A, H
                OR      L
                JR      Z, DFC_EOF
                PUSH    HL
                EX      DE, HL
                LD      HL, (TMP_D1_LO)
                ADD     HL, DE
                LD      (TMP_D1_LO), HL
                JR      NC, DFC_NOC
                LD      HL, (TMP_D1_HI)
                INC     HL
                LD      (TMP_D1_HI), HL
DFC_NOC:
                POP     HL
                LD      A, (TMP_H2)
                LD      B, A
                LD      DE, DMA_BUF
                LD      C, DOS_WRITE
                CALL    BDOS_SAFE
                OR      A
                JR      Z, DFC_LP
                JR      DFC_ERR_BOTH
DFC_EOF:
                LD      A, (TMP_H2)
                LD      B, A
                LD      C, DOS_CLOSE
                CALL    BDOS_SAFE
                LD      A, (TMP_H1)
                LD      B, A
                LD      C, DOS_CLOSE
                CALL    BDOS_SAFE
                LD      B, 0
                LD      D, 0
                LD      C, DOS_FLUSH
                CALL    BDOS_SAFE
                XOR     A
                RET
DFC_ERR_BOTH:
                PUSH    AF
                LD      A, (TMP_H2)
                LD      B, A
                LD      C, DOS_CLOSE
                CALL    BDOS_SAFE
                POP     AF
DFC_ERR_SRC:
                PUSH    AF
                LD      A, (TMP_H1)
                LD      B, A
                LD      C, DOS_CLOSE
                CALL    BDOS_SAFE
                POP     AF
                RET

; ==============================================================================
; E = 8 : FUNC_DATETIME -> SYS 155, 8 TO year%, md%, hm%, sec%
;   md% = month*256 + day  |  hm% = hour*256 + min  |  sec% = second
; ==============================================================================
FUNC_DATETIME:
                POP     AF
                PUSH    IX
                PUSH    IY
                PUSH    HL                      ; [SP] = SCRAP
                LD      C, DOS_GDATE
                CALL    BDOS_SAFE               ; HL=year, D=mon, E=day
                POP     IX
                LD      (IX+0), L
                LD      (IX+1), H
                LD      (IX+2), E               ; lo = day
                LD      (IX+3), D               ; hi = month
                PUSH    IX
                LD      C, DOS_GTIME
                CALL    BDOS_SAFE               ; H=hr, L=min, D=sec
                POP     IX
                LD      (IX+4), L               ; lo = min
                LD      (IX+5), H               ; hi = hour
                LD      (IX+6), D               ; sec
                LD      (IX+7), 0
                PUSH    IX
                POP     HL
                POP     IY
                POP     IX
                XOR     A
                RET

; ==============================================================================
; E = 9 : FUNC_DRIVERS -> SYS 155, 9, id% TO found%, ver%, kbuf_cnt%
; ==============================================================================
FUNC_DRIVERS:
                POP     AF
                PUSH    IX
                PUSH    IY
                PUSH    HL                      ; [SP] = SCRAP
                LD      A, (HL)                 ; A = id%
                CALL    PROBE_DRIVER_ID         ; Carry=0 si encontrado (BC=ver)
                POP     HL
                LD      A, 0
                JR      C, FDR_NO
                INC     A
                JR      FDR_ST
FDR_NO:
                LD      BC, 0
FDR_ST:
                LD      (HL), A                 ; found% (0/1)
                INC     HL
                LD      (HL), 0
                INC     HL
                LD      (HL), C                 ; ver%
                INC     HL
                LD      (HL), B
                INC     HL
                LD      A, (KBUF_CNT)
                LD      (HL), A                 ; kbuf_cnt%
                INC     HL
                LD      (HL), 0
                POP     IY
                POP     IX
                XOR     A
                RET

; Sondea un DEVICE_ID en A sin reentrar si A == 155 (propio DOS.LIB)
PROBE_DRIVER_ID:
                LD      D, A
                LD      A, (DEVICE_ID)
                CP      D
                JR      NZ, PDI_EXT
                LD      BC, (DEVICE_VERSION)
                OR      A                       ; Carry = 0 (somos nosotros)
                RET
PDI_EXT:
                LD      A, (HOKVLD)
                BIT     0, A
                JR      Z, PDI_NONE
                PUSH    DE
                LD      E, 0                    ; E = 0 (FUNC_PRESENCE)
                LD      BC, 0FFFFh              ; Centinela
                LD      A, 0FFh
                CALL    EXTBIO
                POP     DE
                CP      D
                JR      NZ, PDI_NONE
                LD      A, B
                AND     C
                CP      0FFh
                JR      Z, PDI_NONE
                OR      A                       ; Carry = 0
                RET
PDI_NONE:
                SCF
                RET

; ==============================================================================
; E = 10 : FUNC_EXIT -> SYS 155, 10, code% (_TERM 62h)
; ==============================================================================
FUNC_EXIT:
                POP     AF
                LD      B, (HL)                 ; B = codigo de salida (ERRORLEVEL)
                LD      C, DOS_TERM
                JP      BDOS                    ; No retorna

; ==============================================================================
; E = 1 : FUNC_OSCLI (Invocado por cmos.asm::OSCLI_EXT)
; Entrada: HL = 0080h (linea de comando ASCIIZ), BC = BDOS0
; Salida:  A = 0 si reconocido y ejecutado; A = 0FFh si comando desconocido
; ==============================================================================
FUNC_OSCLI:
                POP     AF
                PUSH    IX
                PUSH    IY
                LD      (BDOS0_PTR), BC
                ; Copiar linea desde 0080h a CMD_LINE (P1) para dejar 0080h libre a BDOS
                LD      DE, CMD_LINE
                LD      B, 126
FOC_CP:
                LD      A, (HL)
                LD      (DE), A
                OR      A
                JR      Z, FOC_CP_END
                INC     HL
                INC     DE
                DJNZ    FOC_CP
                XOR     A
                LD      (DE), A
FOC_CP_END:
                LD      HL, CMD_LINE
                CALL    SKIP_SP_P1
                OR      A
                JR      Z, FOC_HANDLED
                EX      DE, HL                  ; DE = inicio del verbo en CMD_LINE
                LD      HL, DOS_CMDS
FOC_SCAN:
                LD      A, (HL)
                CP      0FFh
                JR      Z, FOC_UNKNOWN
                PUSH    DE
FOC_CMP:
                LD      A, (DE)
                CALL    UPCASE_A
                LD      B, (HL)
                RES     7, B
                CP      B
                JR      NZ, FOC_NEXT
                INC     DE
                BIT     7, (HL)
                INC     HL
                JR      Z, FOC_CMP
                LD      A, (DE)
                OR      A
                JR      Z, FOC_MATCH
                CP      ' '
                JR      Z, FOC_MATCH
                POP     DE
                INC     HL
                INC     HL
                JR      FOC_SCAN
FOC_NEXT:
                POP     DE
FOC_SKP:
                BIT     7, (HL)
                INC     HL
                JR      Z, FOC_SKP
                INC     HL
                INC     HL
                JR      FOC_SCAN
FOC_MATCH:
                POP     AF                      ; Descartar DE guardado
                LD      A, (HL)
                INC     HL
                LD      H, (HL)
                LD      L, A                    ; HL = handler
                EX      DE, HL                  ; DE = handler, HL = argumentos en CMD_LINE
                CALL    SKIP_SP_P1
                LD      BC, FOC_HANDLED
                PUSH    BC
                PUSH    DE
                RET
FOC_HANDLED:
                POP     IY
                POP     IX
                XOR     A                       ; A = 0 -> ejecutado
                RET
FOC_UNKNOWN:
                POP     IY
                POP     IX
                LD      A, 0FFh                 ; A = FFh -> Bad command en cmos.asm
                RET

; Tabla de comandos '*' extendidos en DOS.LIB (ultimo char con bit 7 = 1)
DOS_CMDS:
                DEFM    "ATTRI"
                DEFB    'B'+80h
                DEFW    CMD_ATTRIB
                DEFM    "CA"
                DEFB    'P'+80h
                DEFW    CMD_CAP
                DEFM    "COP"
                DEFB    'Y'+80h
                DEFW    CMD_COPY
                DEFM    "DAT"
                DEFB    'E'+80h
                DEFW    CMD_DATE
                DEFM    "DRIVER"
                DEFB    'S'+80h
                DEFW    CMD_DRIVERS
                DEFM    "FRE"
                DEFB    'E'+80h
                DEFW    CMD_FREE
                DEFM    "L"
                DEFB    'S'+80h
                DEFW    CMD_LS
                DEFM    "ME"
                DEFB    'M'+80h
                DEFW    CMD_MEM
                DEFM    "SE"
                DEFB    'T'+80h
                DEFW    CMD_SET
                DEFM    "TIM"
                DEFB    'E'+80h
                DEFW    CMD_TIME
                DEFM    "VE"
                DEFB    'R'+80h
                DEFW    CMD_VER
                DEFB    0FFh

; ==============================================================================
; COMANDO *LS [ruta|patron] - Listado largo MSX-DOS 2 (40 cols)
; Formato: NOMBRE.EXT   <DIR> / 12345678 RHS DD/MM/AA HH:MM
; ==============================================================================
CMD_LS:
                LD      DE, DMA_PATH1
                LD      B, 60
                CALL    EXTRACT_TOKEN_P0
                LD      HL, DMA_PATH1
                LD      A, (HL)
                OR      A
                JR      NZ, CLS_NONEMPTY
                CALL    SET_STAR_DOT_STAR
                LD      A, 1
                LD      (TMP_B1), A
                JR      CLS_SEARCH
CLS_NONEMPTY:
                XOR     A
                LD      (TMP_B1), A
                LD      C, 0
CLS_SCAN:
                LD      A, (HL)
                OR      A
                JR      Z, CLS_SC_END
                LD      C, A
                CP      '*'
                JR      Z, CLS_ISW
                CP      '?'
                JR      NZ, CLS_SCN
CLS_ISW:
                LD      A, 1
                LD      (TMP_B1), A
CLS_SCN:
                INC     HL
                JR      CLS_SCAN
CLS_SC_END:
                LD      A, C
                CP      BSLASH
                JR      Z, CLS_APP
                CP      ':'
                JR      NZ, CLS_SEARCH
CLS_APP:
                CALL    SET_STAR_DOT_STAR
                LD      A, 1
                LD      (TMP_B1), A
CLS_SEARCH:
                LD      DE, DMA_PATH1
                LD      B, 16h                  ; Normal + Hidden + System + Dir
                LD      IX, DMA_FIB             ; 00C0h (Pagina 0)
                LD      C, DOS_FFIRST
                CALL    BDOS_SAFE_IX
                CP      ERR_NOFIL
                RET     Z
                OR      A
                JP      NZ, PRINT_DOS_ERR
                LD      A, (TMP_B1)
                OR      A
                JR      NZ, CLS_LP
                LD      A, (DMA_FIB + 14)
                BIT     4, A
                JR      Z, CLS_LP
                LD      HL, DMA_PATH1
CLS_F0:
                LD      A, (HL)
                OR      A
                JR      Z, CLS_ADDSL
                INC     HL
                JR      CLS_F0
CLS_ADDSL:
                LD      (HL), BSLASH
                INC     HL
                CALL    SET_STAR_DOT_STAR
                LD      A, 1
                LD      (TMP_B1), A
                JR      CLS_SEARCH
CLS_LP:
                LD      HL, DMA_FIB + 1
                LD      B, 12
CLS_PRN:
                LD      A, (HL)
                OR      A
                JR      Z, CLS_PAD
                CALL    DOS_PUTC
                INC     HL
                DJNZ    CLS_PRN
                JR      CLS_SZ
CLS_PAD:
                LD      A, ' '
                CALL    DOS_PUTC
                DJNZ    CLS_PAD
CLS_SZ:
                LD      A, ' '
                CALL    DOS_PUTC
                LD      A, (DMA_FIB + 14)
                BIT     4, A
                JR      Z, CLS_ISFILE
                LD      HL, STR_DIR_COL
                CALL    DOS_PRZ
                JR      CLS_ATTR
CLS_ISFILE:
                LD      HL, (DMA_FIB + 21)      ; Size LSW
                LD      DE, (DMA_FIB + 23)      ; Size MSW
                LD      B, 8
                CALL    PRINT_U32_PAD
CLS_ATTR:
                LD      A, ' '
                CALL    DOS_PUTC
                LD      A, (DMA_FIB + 14)
                LD      C, A
                LD      A, '-'
                BIT     0, C
                JR      Z, CLS_A1
                LD      A, 'R'
CLS_A1:
                CALL    DOS_PUTC
                LD      A, '-'
                BIT     1, C
                JR      Z, CLS_A2
                LD      A, 'H'
CLS_A2:
                CALL    DOS_PUTC
                LD      A, '-'
                BIT     2, C
                JR      Z, CLS_A3
                LD      A, 'S'
CLS_A3:
                CALL    DOS_PUTC
                LD      A, ' '
                CALL    DOS_PUTC
                ; Fecha DD/MM/AA (FIB+17..18: YYYYYYYMMMMDDDDD)
                LD      HL, (DMA_FIB + 17)
                LD      A, L
                AND     1Fh
                CALL    PRINT_2D
                LD      A, '/'
                CALL    DOS_PUTC
                LD      A, H
                RRA
                LD      A, L
                RRA
                RRA
                RRA
                RRA
                RRA
                AND     0Fh
                CALL    PRINT_2D
                LD      A, '/'
                CALL    DOS_PUTC
                LD      A, H
                SRL     A
                ADD     A, 80
CLS_YMOD:
                CP      100
                JR      C, CLS_YOK
                SUB     100
                JR      CLS_YMOD
CLS_YOK:
                CALL    PRINT_2D
                LD      A, ' '
                CALL    DOS_PUTC
                ; Hora HH:MM (FIB+15..16: HHHHHMMMMMMSSSSS)
                LD      HL, (DMA_FIB + 15)
                LD      A, H
                RRA
                RRA
                RRA
                AND     1Fh
                CALL    PRINT_2D
                LD      A, ':'
                CALL    DOS_PUTC
                ADD     HL, HL
                ADD     HL, HL
                ADD     HL, HL
                LD      A, H
                AND     3Fh
                CALL    PRINT_2D
                CALL    DOS_CRLF
                LD      IX, DMA_FIB
                LD      C, DOS_FNEXT
                CALL    BDOS_SAFE_IX
                OR      A
                JP      Z, CLS_LP
                RET

SET_STAR_DOT_STAR:
                LD      (HL), '*'
                INC     HL
                LD      (HL), '.'
                INC     HL
                LD      (HL), '*'
                INC     HL
                LD      (HL), 0
                RET

; ==============================================================================
; COMANDO *COPY orig dest
; ==============================================================================
CMD_COPY:
                LD      DE, PATH_P1
                LD      B, 62
                CALL    EXTRACT_TOKEN_P0
                LD      A, (PATH_P1)
                OR      A
                JR      Z, CC_USAGE
                CALL    SKIP_SP_P1
                LD      DE, PATH_P2
                LD      B, 62
                CALL    EXTRACT_TOKEN_P0
                LD      A, (PATH_P2)
                OR      A
                JR      Z, CC_USAGE
                CALL    DO_FILE_COPY
                OR      A
                JP      NZ, PRINT_DOS_ERR
                LD      HL, (TMP_D1_LO)
                LD      DE, (TMP_D1_HI)
                LD      B, 0
                CALL    PRINT_U32_PAD
                LD      HL, STR_COPIED
                JP      DOS_PRZ_NL
CC_USAGE:
                LD      HL, STR_COPY_USE
                JP      DOS_PRZ_NL

; ==============================================================================
; COMANDO *FREE [unidad:]
; ==============================================================================
CMD_FREE:
                LD      E, 0
                LD      A, (HL)
                OR      A
                JR      Z, CFR_GO
                CALL    UPCASE_A
                SUB     'A'
                CP      8
                JR      NC, CFR_GO
                INC     A
                LD      E, A
CFR_GO:
                CALL    CALC_DRIVE_FREE
                OR      A
                JP      NZ, PRINT_DOS_ERR
                PUSH    DE
                PUSH    HL
                LD      HL, STR_FREE
                CALL    DOS_PRZ
                POP     HL
                POP     DE
                LD      B, 0
                CALL    PRINT_U32_PAD
                LD      HL, STR_KB_OF
                CALL    DOS_PRZ
                LD      HL, (TMP_D1_LO)
                LD      DE, (TMP_D1_HI)
                LD      B, 0
                CALL    PRINT_U32_PAD
                LD      HL, STR_KB
                JP      DOS_PRZ_NL

; ==============================================================================
; COMANDO *SET [var[=val]]
; ==============================================================================
CMD_SET:
                LD      A, (HL)
                OR      A
                JR      Z, CSET_LIST
                PUSH    HL
CSET_CHK:
                LD      A, (HL)
                OR      A
                JR      Z, CSET_SHOW
                CP      '='
                JR      Z, CSET_ASSIGN
                INC     HL
                JR      CSET_CHK
CSET_ASSIGN:
                POP     HL
                CALL    DO_SETENV_FROM_HL
                OR      A
                JP      NZ, PRINT_DOS_ERR
                RET
CSET_SHOW:
                POP     HL
                LD      DE, DMA_PATH1
                LD      B, 31
                CALL    EXTRACT_TOKEN_P0
                CALL    PRINT_ONE_ENV
                RET
CSET_LIST:
                LD      DE, 1
CSET_LP:
                PUSH    DE
                LD      HL, DMA_PATH1
                LD      B, 32
                LD      C, DOS_FENV
                CALL    BDOS_SAFE
                POP     DE
                OR      A
                RET     NZ
                LD      A, (DMA_PATH1)
                OR      A
                RET     Z
                PUSH    DE
                CALL    PRINT_ONE_ENV
                POP     DE
                INC     DE
                JR      CSET_LP

PRINT_ONE_ENV:
                LD      HL, DMA_PATH1
                LD      DE, DMA_VAL
                LD      B, 95
                LD      C, DOS_GENV
                CALL    BDOS_SAFE
                OR      A
                RET     NZ
                LD      HL, DMA_PATH1
                CALL    DOS_PRZ
                LD      A, '='
                CALL    DOS_PUTC
                LD      HL, DMA_VAL
                JP      DOS_PRZ_NL

; ==============================================================================
; COMANDO *ATTRIB [+R|-R|+H|-H|+S|-S] ruta
; ==============================================================================
CMD_ATTRIB:
                XOR     A
                LD      (TMP_B1), A
                LD      (TMP_B2), A
                LD      (TMP_H1), A
CAT_OPT:
                CALL    SKIP_SP_P1
                LD      A, (HL)
                OR      A
                JP      Z, CAT_USAGE
                CP      '+'
                JR      Z, CAT_PLUS
                CP      '-'
                JR      NZ, CAT_PATH
                INC     HL
                CALL    CAT_FLAG_BIT
                JP      Z, CAT_USAGE
                LD      B, A
                LD      A, (TMP_B2)
                OR      B
                LD      (TMP_B2), A
                LD      A, 1
                LD      (TMP_H1), A
                JR      CAT_OPT
CAT_PLUS:
                INC     HL
                CALL    CAT_FLAG_BIT
                JP      Z, CAT_USAGE
                LD      B, A
                LD      A, (TMP_B1)
                OR      B
                LD      (TMP_B1), A
                LD      A, 1
                LD      (TMP_H1), A
                JR      CAT_OPT
CAT_PATH:
                LD      DE, DMA_PATH1
                LD      B, 62
                CALL    EXTRACT_TOKEN_P0
                LD      A, (DMA_PATH1)
                OR      A
                JR      Z, CAT_USAGE
                LD      DE, DMA_PATH1
                XOR     A
                LD      C, DOS_ATTR
                CALL    BDOS_SAFE
                OR      A
                JP      NZ, PRINT_DOS_ERR
                LD      A, (TMP_H1)
                OR      A
                JR      Z, CAT_SHOW
                LD      A, (TMP_B2)
                CPL
                AND     L
                LD      B, A
                LD      A, (TMP_B1)
                OR      B
                LD      L, A
                LD      DE, DMA_PATH1
                LD      A, 1
                LD      C, DOS_ATTR
                CALL    BDOS_SAFE
                OR      A
                JP      NZ, PRINT_DOS_ERR
CAT_SHOW:
                LD      C, L
                LD      A, '-'
                BIT     0, C
                JR      Z, CAS1
                LD      A, 'R'
CAS1:           CALL    DOS_PUTC
                LD      A, '-'
                BIT     1, C
                JR      Z, CAS2
                LD      A, 'H'
CAS2:           CALL    DOS_PUTC
                LD      A, '-'
                BIT     2, C
                JR      Z, CAS3
                LD      A, 'S'
CAS3:           CALL    DOS_PUTC
                LD      A, ' '
                CALL    DOS_PUTC
                LD      HL, DMA_PATH1
                JP      DOS_PRZ_NL
CAT_USAGE:
                LD      HL, STR_ATTR_USE
                JP      DOS_PRZ_NL

CAT_FLAG_BIT:
                LD      A, (HL)
                CALL    UPCASE_A
                INC     HL
                CP      'R'
                LD      B, 01h
                JR      Z, CFB_OK
                CP      'H'
                LD      B, 02h
                JR      Z, CFB_OK
                CP      'S'
                LD      B, 04h
                JR      Z, CFB_OK
                XOR     A
                RET
CFB_OK:
                LD      A, B
                OR      A
                RET

; ==============================================================================
; COMANDOS *DATE, *TIME, *VER
; ==============================================================================
CMD_DATE:
                LD      C, DOS_GDATE
                CALL    BDOS_SAFE
                PUSH    HL
                PUSH    DE
                LD      A, E
                CALL    PRINT_2D
                LD      A, '/'
                CALL    DOS_PUTC
                POP     DE
                LD      A, D
                CALL    PRINT_2D
                LD      A, '/'
                CALL    DOS_PUTC
                POP     HL
                LD      DE, 0
                LD      B, 0
                CALL    PRINT_U32_PAD
                JP      DOS_CRLF

CMD_TIME:
                LD      C, DOS_GTIME
                CALL    BDOS_SAFE
                PUSH    DE
                PUSH    HL
                LD      A, H
                CALL    PRINT_2D
                LD      A, ':'
                CALL    DOS_PUTC
                POP     HL
                LD      A, L
                CALL    PRINT_2D
                LD      A, ':'
                CALL    DOS_PUTC
                POP     DE
                LD      A, D
                CALL    PRINT_2D
                JP      DOS_CRLF

CMD_VER:
                CALL    QUERY_DOSVER
                PUSH    AF
                PUSH    DE
                PUSH    BC
                LD      HL, STR_DOSVER
                CALL    DOS_PRZ
                POP     BC
                CALL    PRINT_BCD_VER
                POP     DE
                POP     AF
                OR      A
                JR      Z, CV_END
                PUSH    DE
                LD      HL, STR_NEXTOR
                CALL    DOS_PRZ
                POP     BC
                CALL    PRINT_BCD_VER
                LD      A, ')'
                CALL    DOS_PUTC
CV_END:
                JP      DOS_CRLF

PRINT_BCD_VER:
                LD      A, B
                CALL    PRINT_HEX_BYTE_TRIM
                LD      A, '.'
                CALL    DOS_PUTC
                LD      A, C
                CALL    PRINT_HEX_2D
                RET

; ==============================================================================
; COMANDO *MEM (Suma todos los mappers via EXTBIO D=4, E=1)
; ==============================================================================
CMD_MEM:
                LD      A, (HOKVLD)
                BIT     0, A
                RET     Z
                PUSH    IX
                PUSH    IY
                XOR     A
                LD      HL, 0
                LD      DE, 0401h               ; D=4 (Mapper), E=1 (Var table en P3)
                CALL    EXTBIO
                POP     IY
                POP     IX
                LD      DE, 0
                LD      (TMP_W1), DE
                LD      (TMP_W2), DE
CM_LP:
                LD      A, (HL)
                OR      A
                JR      Z, CM_PRINT
                INC     HL
                LD      E, (HL)
                LD      D, 0
                PUSH    HL
                LD      HL, (TMP_W1)
                ADD     HL, DE
                LD      (TMP_W1), HL
                POP     HL
                INC     HL
                LD      E, (HL)
                LD      D, 0
                PUSH    HL
                LD      HL, (TMP_W2)
                ADD     HL, DE
                LD      (TMP_W2), HL
                POP     HL
                LD      DE, 6
                ADD     HL, DE
                JR      CM_LP
CM_PRINT:
                LD      HL, STR_MEM
                CALL    DOS_PRZ
                LD      HL, (TMP_W2)
                CALL    MUL16_16
                LD      B, 0
                CALL    PRINT_U32_PAD
                LD      HL, STR_KB_OF
                CALL    DOS_PRZ
                LD      HL, (TMP_W1)
                CALL    MUL16_16
                LD      B, 0
                CALL    PRINT_U32_PAD
                LD      HL, STR_KB
                JP      DOS_PRZ_NL

MUL16_16:
                LD      DE, 0
                LD      B, 4
M1616_LP:
                ADD     HL, HL
                RL      E
                RL      D
                DJNZ    M1616_LP
                RET

; ==============================================================================
; COMANDO *DRIVERS (Sondea IDs 150..158 y muestra contador KBUF en 0F55Ch)
; ==============================================================================
CMD_DRIVERS:
                LD      HL, STR_DRV_HDR
                CALL    DOS_PRZ
                LD      A, (KBUF_CNT)
                LD      L, A
                LD      H, 0
                LD      DE, 0
                LD      B, 0
                CALL    PRINT_U32_PAD
                LD      HL, STR_OF9
                CALL    DOS_PRZ_NL
                LD      A, 150
CDR_LP:
                PUSH    AF
                CALL    PROBE_DRIVER_ID
                JR      C, CDR_NEXT
                POP     AF
                PUSH    AF
                PUSH    BC
                LD      HL, STR_ID
                CALL    DOS_PRZ
                POP     BC
                POP     AF
                PUSH    AF
                PUSH    BC
                LD      L, A
                LD      H, 0
                LD      DE, 0
                LD      B, 0
                CALL    PRINT_U32_PAD
                LD      HL, STR_V
                CALL    DOS_PRZ
                POP     BC
                LD      A, B
                CALL    PRINT_HEX_BYTE_TRIM
                LD      A, '.'
                CALL    DOS_PUTC
                LD      A, C
                CALL    PRINT_HEX_2D
                CALL    DOS_CRLF
CDR_NEXT:
                POP     AF
                INC     A
                CP      159
                JR      C, CDR_LP
                RET

; ==============================================================================
; COMANDO *CAP [ON|SILENT|OFF|SHOW|CLEAR]
; ==============================================================================
CMD_CAP:
                LD      A, (HL)
                OR      A
                JR      Z, CCAP_STATUS
                CALL    UPCASE_A
                CP      'O'
                JR      Z, CCAP_O
                CP      'S'
                JR      Z, CCAP_S
                CP      'C'
                JR      Z, CCAP_CLR
                JR      CCAP_STATUS
CCAP_O:
                INC     HL
                LD      A, (HL)
                CALL    UPCASE_A
                CP      'N'
                JR      NZ, CCAP_OFF
                CALL    CAP_RESET_BUF
                LD      A, 1
                CALL    SET_CAP_MODE
                RET
CCAP_OFF:
                XOR     A
                CALL    SET_CAP_MODE
                RET
CCAP_S:
                INC     HL
                LD      A, (HL)
                CALL    UPCASE_A
                CP      'I'
                JR      Z, CCAP_SILENT
                ; SHOW: mostrar contenido capturado sin re-capturarlo
                CALL    GET_CAP_MODE
                PUSH    AF
                XOR     A
                CALL    SET_CAP_MODE
                LD      HL, (CAP_LEN)
                LD      A, H
                OR      L
                JR      Z, CCAP_SH_END
                LD      B, H
                LD      C, L
                LD      HL, CAP_BUF
CCAP_SH_LP:
                LD      A, (HL)
                CALL    DOS_PUTC_RAW
                INC     HL
                DEC     BC
                LD      A, B
                OR      C
                JR      NZ, CCAP_SH_LP
CCAP_SH_END:
                POP     AF
                JP      SET_CAP_MODE
CCAP_SILENT:
                CALL    CAP_RESET_BUF
                LD      A, 2
                CALL    SET_CAP_MODE
                RET
CCAP_CLR:
                JP      CAP_RESET_BUF
CCAP_STATUS:
                LD      HL, STR_CAP
                CALL    DOS_PRZ
                CALL    GET_CAP_MODE
                ADD     A, '0'
                CALL    DOS_PUTC
                LD      A, ' '
                CALL    DOS_PUTC
                LD      HL, (CAP_LEN)
                LD      DE, 0
                LD      B, 0
                CALL    PRINT_U32_PAD
                LD      HL, STR_OF4K
                JP      DOS_PRZ_NL

; ==============================================================================
; UTILIDADES DE SALIDA, CAPTURA, CONVERSION NUMERICA Y BDOS SEGURA
; ==============================================================================
DOS_PUTC:
                PUSH    AF
                PUSH    BC
                PUSH    DE
                PUSH    HL
                LD      B, A
                CALL    GET_CAP_MODE
                OR      A
                JR      Z, DP_ECHO
                LD      C, A
                LD      A, B
                CALL    CAP_APPEND_BYTE
                LD      A, C
                CP      2
                JR      Z, DP_DONE
DP_ECHO:
                LD      A, B
                CALL    DOS_PUTC_RAW
DP_DONE:
                POP     HL
                POP     DE
                POP     BC
                POP     AF
                RET

DOS_PUTC_RAW:
                PUSH    AF
                PUSH    BC
                PUSH    DE
                PUSH    HL
                LD      E, A
                LD      HL, (BDOS0_PTR)
                LD      A, H
                OR      L
                JR      Z, DPR_BDOS
                LD      A, DOS_CONOUT
                CALL    CALL_HL_SAFE
                JR      DPR_RET
DPR_BDOS:
                LD      C, DOS_CONOUT
                CALL    BDOS_SAFE
DPR_RET:
                POP     HL
                POP     DE
                POP     BC
                POP     AF
                RET

CALL_HL_SAFE:
                PUSH    IX
                PUSH    IY
                CALL    JP_HL_IND
                POP     IY
                POP     IX
                RET
JP_HL_IND:
                JP      (HL)

DOS_CRLF:
                LD      A, CR
                CALL    DOS_PUTC
                LD      A, LF
                JP      DOS_PUTC

DOS_PRZ_NL:
                CALL    DOS_PRZ
                JR      DOS_CRLF

DOS_PRZ:
                LD      A, (HL)
                OR      A
                RET     Z
                CALL    DOS_PUTC
                INC     HL
                JR      DOS_PRZ

PRINT_DOS_ERR:
                LD      B, A
                LD      DE, DMA_PATH1
                LD      C, DOS_EXPLAIN
                CALL    BDOS_SAFE
                LD      HL, DMA_PATH1
                JP      DOS_PRZ_NL

PRINT_2D:
                LD      B, '0'
P2D_LP:
                CP      10
                JR      C, P2D_OUT
                SUB     10
                INC     B
                JR      P2D_LP
P2D_OUT:
                PUSH    AF
                LD      A, B
                CALL    DOS_PUTC
                POP     AF
                ADD     A, '0'
                JP      DOS_PUTC

PRINT_HEX_BYTE_TRIM:
                CP      10h
                JR      C, PHBT_LO
PRINT_HEX_2D:
                PUSH    AF
                RRCA
                RRCA
                RRCA
                RRCA
                CALL    PRINT_HEX_NIB
                POP     AF
PHBT_LO:
                JP      PRINT_HEX_NIB
PRINT_HEX_NIB:
                AND     0Fh
                ADD     A, '0'
                CP      '9' + 1
                JR      C, PHN_OUT
                ADD     A, 7
PHN_OUT:
                JP      DOS_PUTC

PRINT_U32_PAD:
                LD      (TMP_D2_LO), HL
                LD      (TMP_D2_HI), DE
                LD      A, B
                LD      (TMP_PAD), A
                LD      HL, NUM_BUF + 10
                LD      (HL), 0
                LD      C, 0
PU32_LP:
                PUSH    HL
                PUSH    BC
                CALL    DIV32_BY_10
                POP     BC
                POP     HL
                DEC     HL
                ADD     A, '0'
                LD      (HL), A
                INC     C
                LD      DE, (TMP_D2_LO)
                LD      A, D
                OR      E
                LD      DE, (TMP_D2_HI)
                OR      D
                OR      E
                JR      NZ, PU32_LP
                LD      A, (TMP_PAD)
                SUB     C
                JR      C, PU32_PR
                JR      Z, PU32_PR
                LD      B, A
PU32_SP:
                LD      A, ' '
                CALL    DOS_PUTC
                DJNZ    PU32_SP
PU32_PR:
                JP      DOS_PRZ

DIV32_BY_10:
                LD      B, 32
                XOR     A
D32_LP:
                LD      HL, TMP_D2_LO
                SLA     (HL)
                INC     HL
                RL      (HL)
                INC     HL
                RL      (HL)
                INC     HL
                RL      (HL)
                RLA
                CP      10
                JR      C, D32_N0
                SUB     10
                LD      HL, TMP_D2_LO
                SET     0, (HL)
D32_N0:
                DJNZ    D32_LP
                RET

COPY_STR_TO_P0:
                LD      A, (HL)
                OR      A
                JR      Z, CSTP_END
                CP      CR
                JR      Z, CSTP_END
                LD      (DE), A
                INC     HL
                INC     DE
                DJNZ    COPY_STR_TO_P0
CSTP_END:
                XOR     A
                LD      (DE), A
                RET

EXTRACT_TOKEN_P0:
                CALL    SKIP_SP_P1
                LD      C, 0
                LD      A, (HL)
                CP      '"'
                JR      NZ, ET_LP
                INC     HL
                LD      C, 1
ET_LP:
                LD      A, (HL)
                OR      A
                JR      Z, ET_END
                LD      A, C
                OR      A
                LD      A, (HL)
                JR      NZ, ET_Q
                CP      ' '
                JR      Z, ET_END
                JR      ET_PUT
ET_Q:
                CP      '"'
                JR      NZ, ET_PUT
                INC     HL
                JR      ET_END
ET_PUT:
                INC     HL
                CALL    UPCASE_A
                CP      '/'
                JR      NZ, ET_ST
                LD      A, BSLASH
ET_ST:
                LD      (DE), A
                INC     DE
                DJNZ    ET_LP
ET_END:
                XOR     A
                LD      (DE), A
                RET

SKIP_SP_P1:
                LD      A, (HL)
                CP      ' '
                RET     NZ
                INC     HL
                JR      SKIP_SP_P1

UPCASE_A:
                CP      'a'
                RET     C
                CP      'z' + 1
                RET     NC
                AND     5Fh
                RET

BDOS_SAFE:
                PUSH    IX
                CALL    BDOS_SAFE_IX
                POP     IX
                RET
BDOS_SAFE_IX:
                PUSH    IY
                EX      AF, AF'
                PUSH    AF
                EX      AF, AF'
                EXX
                PUSH    BC
                PUSH    DE
                PUSH    HL
                EXX
                CALL    BDOS
                EXX
                POP     HL
                POP     DE
                POP     BC
                EXX
                EX      AF, AF'
                POP     AF
                EX      AF, AF'
                POP     IY
                RET

; ==============================================================================
; CADENAS CONSTANTES Y RAM EN PAGINA 1 (0 bytes en Pagina 3)
; ==============================================================================
STR_DIR_COL:    DEFM    "   <DIR>", 0
STR_COPIED:     DEFM    " bytes copied", 0
STR_COPY_USE:   DEFM    "Usage: *COPY src dst", 0
STR_ATTR_USE:   DEFM    "Usage: *ATTRIB [+R|-R|+H|-H|+S|-S] file", 0
STR_FREE:       DEFM    "Free: ", 0
STR_MEM:        DEFM    "Mapper: ", 0
STR_KB_OF:      DEFM    " KB / ", 0
STR_KB:         DEFM    " KB", 0
STR_DOSVER:     DEFM    "MSX-DOS ", 0
STR_NEXTOR:     DEFM    " (Nextor ", 0
STR_DRV_HDR:    DEFM    "KBUF slots: ", 0
STR_OF9:        DEFM    "/9", 0
STR_ID:         DEFM    "ID ", 0
STR_V:          DEFM    " v", 0
STR_CAP:        DEFM    "CAP mode=", 0
STR_OF4K:       DEFM    "/4096 B", 0

MAPPER_GET_P1:  DEFW    0
CAP_FLAG_PTR:   DEFW    0               ; Puntero a CAP_FLAG en cmos.asm (P0)
BDOS0_PTR:      DEFW    0               ; Puntero a BDOS0 en msx.asm (P0)
CAP_MODE:       DEFB    0               ; 0=OFF, 1=TEE, 2=SILENT
CAP_OVF:        DEFB    0               ; 1 si se lleno el buffer de 4 KB
CAP_LEN:        DEFW    0               ; Bytes capturados (0..4096)
CAP_RD:         DEFW    0               ; Cursor de lectura (0..CAP_LEN)

TMP_B1:         DEFB    0
TMP_B2:         DEFB    0
TMP_H1:         DEFB    0
TMP_H2:         DEFB    0
TMP_PAD:        DEFB    0
TMP_W1:         DEFW    0
TMP_W2:         DEFW    0
TMP_D1_LO:      DEFW    0
TMP_D1_HI:      DEFW    0
TMP_D2_LO:      DEFW    0
TMP_D2_HI:      DEFW    0

NUM_BUF:        DEFS    12, 0
CMD_LINE:       DEFS    128, 0
CMD_WORK:       DEFS    128, 0
PATH_P1:        DEFS    64, 0
PATH_P2:        DEFS    64, 0
CAP_BUF:        DEFS    CAP_SIZE, 0     ; 4096 B buffer captura consola en P1

END_OF_DEVICE_HANDLER:
