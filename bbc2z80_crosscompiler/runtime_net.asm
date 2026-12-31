; ==============================================================================
; runtime_net.asm - Soporte TCP/IP y UDP UNAPI (InterNestor Lite 2.0 / GR8NET /
;                   MSXPi / ROM) para bbc2z80.py v0.5 (MSX-DOS 2 / Nextor)
; UBICACION OBLIGATORIA: Pagina 0 (0100h-3FFFh), incluido justo tras runtime.asm
; y BUF_* para que todos los buffers permanezcan visibles cuando el RAM Helper
; o CALSLT conmuta la Pagina 1 hacia la pila TCP/IP UNAPI.
; ==============================================================================

; --- Constantes del sistema MSX / UNAPI ---
UNAPI_ARG           EQU 0F847h      ; Buffer ARG en Pagina 3 para nombre spec
UNAPI_DEV           EQU 22h         ; Device ID UNAPI en EXTBIO (D=22h, E=22h)
NEWKEY_ROW7         EQU 0FBECh      ; Fila 7 teclado MSX en Pagina 3 (bit 2 = ESC)

; --- Funciones TCP/IP UNAPI 1.0 (valor en registro A) ---
TCPIP_DNS_Q         EQU 6           ; Iniciar consulta DNS (HL=host, B=flags)
TCPIP_DNS_S         EQU 7           ; Estado consulta DNS (B=flags -> B=st, HL:DE=IP)
TCPIP_UDP_OPEN      EQU 8           ; Abrir UDP (HL=puerto local, B=flags -> B=conn)
TCPIP_UDP_CLOSE     EQU 9           ; Cerrar UDP (B=conn)
TCPIP_UDP_STATE     EQU 10          ; Estado UDP (B=conn -> B=dgrams, HL=port, DE=sz)
TCPIP_UDP_SEND      EQU 11          ; Enviar UDP (B=conn, HL=buf, DE=params8)
TCPIP_UDP_RCV       EQU 12          ; Recibir UDP (B=conn, HL=buf, DE=max -> BC=read)
TCPIP_TCP_OPEN      EQU 13          ; Abrir TCP (HL=params -> B=conn)
TCPIP_TCP_CLOSE     EQU 14          ; Cerrar TCP (B=conn)
TCPIP_TCP_ABORT     EQU 15          ; Abortar TCP (B=conn)
TCPIP_TCP_STATE     EQU 16          ; Estado TCP (B=conn, HL=0 -> B=st, HL=rx_avail)
TCPIP_TCP_SEND      EQU 17          ; Enviar TCP (B=conn, DE=buf, HL=len, C=flags)
TCPIP_TCP_RCV       EQU 18          ; Recibir TCP (B=conn, DE=buf, HL=max -> BC=read)
TCPIP_WAIT          EQU 29          ; Polling / espera 1 tick (1/50 o 1/60 s)

; --- Codigos de error y estado TCP/IP UNAPI 1.0 ---
NET_ERR_OK          EQU 0
NET_ERR_NO_DATA     EQU 3           ; Sin datagramas pendientes
NET_ERR_BUFFER      EQU 13          ; Buffer de envio lleno (reintentar)
TCP_ST_CLOSED       EQU 0
TCP_ST_SYNSENT      EQU 2
TCP_ST_SYNRCVD      EQU 3
TCP_ST_ESTAB        EQU 4
TCP_ST_CLSWAIT      EQU 7

; --- Protocolos internos y configuracion de sockets ---
PROTO_FREE          EQU 0
PROTO_TCP           EQU 1
PROTO_UDP           EQU 2

NET_MAX_SOCK        EQU 2           ; Maximo sockets simultaneos (handles 128..129)
NET_RX_SIZE         EQU 128         ; Bytes de buffer RX por socket
NET_TX_SIZE         EQU 64          ; Bytes de buffer TX por socket
NET_SLOT_SZ         EQU 16          ; Tamano de entrada en NET_SOCK_TBL
NET_UDP_TICKS       EQU 100         ; Timeout RX UDP (~2s a 50/60 Hz)

NET_CR              EQU 0Dh
NET_LF              EQU 0Ah

; ==============================================================================
; PUENTE DESDE runtime_io.asm (canales virtuales 80h..81h <-> disco 1..7)
; ==============================================================================

; RT_NET_TRY_OPEN: HL = ruta ASCIIZ ->
;   Carry = 0: no es TCP:/UDP: (HL restaurado -> seguir a disco MSX-DOS 2)
;   Carry = 1: era TCP:/UDP: -> HL = 0080h|slot (OK) o 0000h (fallo)
RT_NET_TRY_OPEN:
    PUSH    HL                      ; Guardar ruta ASCIIZ original
    LD      DE, NET_CRPATH
    LD      B, 63
RT_NTO_CP:
    LD      A, (HL)
    OR      A
    JR      Z, RT_NTO_END
    LD      (DE), A
    INC     HL
    INC     DE
    DJNZ    RT_NTO_CP
RT_NTO_END:
    LD      A, NET_CR
    LD      (DE), A
    LD      HL, NET_CRPATH
    CALL    NET_OPEN                ; C=0 no red; C=1 NZ -> B=80h|slot; C=1 Z -> fallo
    JR      C, RT_NTO_WASNET
    POP     HL                      ; Restaurar ruta original para disco
    OR      A                       ; Carry = 0
    RET
RT_NTO_WASNET:
    POP     DE                      ; Descartar ruta original
    JR      Z, RT_NTO_FAIL
    LD      L, B
    LD      H, 0
    SCF
    RET
RT_NTO_FAIL:
    LD      HL, 0
    SCF
    RET

; RT_NET_BGET: HL = canal (80h|slot) -> HL = byte (0..255) o 0 en EOF
RT_NET_BGET:
    LD      B, L
    CALL    NET_BGET
    LD      L, A
    LD      H, 0
    RET

; RT_NET_BGET_RAW: B = canal (80h|slot) -> A = byte, Carry = 1 si EOF
RT_NET_BGET_RAW:
    JP      NET_BGET

; RT_NET_BPUT: DE = canal (80h|slot), HL = byte (L)
RT_NET_BPUT:
    LD      B, E
    LD      A, L
    JP      NET_BPUT

; RT_NET_BPUT_STR: DE = canal (80h|slot), HL = str ASCIIZ, A = 1 anade LF / 0 sin LF
RT_NET_BPUT_STR:
    LD      (RT_IO_LF), A
    LD      A, E
    LD      (RT_IO_H), A
RT_NBPS_LP:
    LD      A, (HL)
    OR      A
    JR      Z, RT_NBPS_LF
    PUSH    HL
    LD      C, A
    LD      A, (RT_IO_H)
    LD      B, A
    LD      A, C
    CALL    NET_BPUT
    POP     HL
    INC     HL
    JR      RT_NBPS_LP
RT_NBPS_LF:
    LD      A, (RT_IO_LF)
    OR      A
    RET     Z
    LD      A, (RT_IO_H)
    LD      B, A
    LD      A, NET_LF
    JP      NET_BPUT

; RT_NET_EOF: HL = canal (80h|slot) -> HL = FFFFh (TRUE) si EOF/cerrado, 0000h si abierto
RT_NET_EOF:
    LD      B, L
    CALL    NET_STAT
    LD      HL, 0FFFFh
    RET     Z
    INC     HL
    RET

; RT_NET_EXT: HL = canal (80h|slot) -> HL = bytes RX disponibles (sondeo no bloqueante)
RT_NET_EXT:
    LD      B, L
    JP      NET_EXT

; RT_NET_CLOSE: HL = canal (80h|slot) -> cierra socket concreto
RT_NET_CLOSE:
    LD      B, L
    JP      NET_SHUT

; RT_NET_SHUT_ALL: cierra todos los sockets activos (llamado desde CLOSE#0 y RT_EXIT)
RT_NET_SHUT_ALL:
    LD      B, 80h
RT_NSA_LP:
    PUSH    BC
    CALL    NET_SHUT
    POP     BC
    INC     B
    LD      A, B
    CP      80h + NET_MAX_SOCK
    JR      C, RT_NSA_LP
    RET

; ==============================================================================
; NUCLEO UNAPI TCP/IP + UDP (equivalente a ../src/net.asm, autonomo sin LTRAP)
; ==============================================================================

NET_CALL_UNAPI:
    PUSH    IX
    PUSH    IY
    EX      AF, AF'
    PUSH    AF
    EX      AF, AF'
    EXX
    PUSH    BC
    PUSH    DE
    PUSH    HL
    EXX

    LD      IX, (NET_UNAPI_ADDR)
    LD      IY, (NET_UNAPI_SEG)     ; IYl = segmento, IYh = slot
    CALL    NET_JP_HELPER

    EXX
    POP     HL
    POP     DE
    POP     BC
    EXX
    EX      AF, AF'
    POP     AF
    EX      AF, AF'
    POP     IY
    POP     IX
    RET

NET_JP_HELPER:
    JP      0000h                   ; Parcheado por NET_INIT_UNAPI

NET_INIT_UNAPI:
    LD      A, (NET_UNAPI_RDY)
    OR      A
    RET     NZ

    PUSH    IX
    PUSH    IY
    EX      AF, AF'
    PUSH    AF
    EX      AF, AF'
    EXX
    PUSH    BC
    PUSH    DE
    PUSH    HL
    EXX

    ; 1. Copiar "TCP/IP\0" en ARG (0F847h)
    LD      HL, NET_L_UNAPI_SPEC
    LD      DE, UNAPI_ARG
    LD      BC, 7
    LDIR

    ; 2. Contar implementaciones TCP/IP disponibles (D=22h, E=22h, A=0, B=0)
    XOR     A
    LD      B, A
    LD      D, UNAPI_DEV
    LD      E, UNAPI_DEV
    CALL    EXTBIO_HOOK
    LD      A, B
    OR      A
    JR      Z, NET_L_NI_FAIL

    ; 3. Obtener slot (A), segmento (B) y punto de entrada (HL) de impl #1
    LD      A, 1
    LD      D, UNAPI_DEV
    LD      E, UNAPI_DEV
    CALL    EXTBIO_HOOK
    LD      (NET_UNAPI_SLOT), A
    LD      A, B
    LD      (NET_UNAPI_SEG), A
    LD      (NET_UNAPI_ADDR), HL

    ; 4. Si punto de entrada >= C000h (Pagina 3), no requiere puente
    LD      A, H
    CP      0C0h
    JR      NC, NET_L_NI_PATCH

    ; 4b. Si segmento == FFh (ROM), usar CALSLT (001Ch) directamente
    LD      A, (NET_UNAPI_SEG)
    CP      0FFh
    JR      NZ, NET_L_NI_RAMH
    LD      HL, 001Ch
    JR      NET_L_NI_PATCH

    ; 5. Obtener tabla de saltos del RAM Helper en Pagina 3 (A=FFh, HL=0)
NET_L_NI_RAMH:
    LD      A, 0FFh
    LD      HL, 0
    LD      D, UNAPI_DEV
    LD      E, UNAPI_DEV
    CALL    EXTBIO_HOOK
    LD      A, H
    OR      L
    JR      Z, NET_L_NI_FAIL

NET_L_NI_PATCH:
    LD      (NET_JP_HELPER + 1), HL
    LD      A, 1
    LD      (NET_UNAPI_RDY), A
    OR      A                       ; Carry = 0 (OK)
    JR      NET_L_NI_EXIT

NET_L_NI_FAIL:
    SCF                             ; Carry = 1 (error)

NET_L_NI_EXIT:
    EXX
    POP     HL
    POP     DE
    POP     BC
    EXX
    EX      AF, AF'
    POP     AF
    EX      AF, AF'
    POP     IY
    POP     IX
    RET

NET_L_UNAPI_SPEC:
    DEFM    "TCP/IP", 0

; NET_OPEN: HL = ruta terminada en CR (0Dh) -> C=0 no red; C=1 NZ B=80h|slot; C=1 Z fallo
NET_OPEN:
    PUSH    HL
NET_L_NO_SKP:
    LD      A, (HL)
    CP      ' '
    JR      NZ, NET_L_NO_CHKQ
    INC     HL
    JR      NET_L_NO_SKP
NET_L_NO_CHKQ:
    CP      '"'
    JR      NZ, NET_L_NO_PFX
    INC     HL

NET_L_NO_PFX:
    LD      A, (HL)
    CALL    NET_UPP
    CP      'T'
    JR      Z, NET_L_NO_TCP
    CP      'U'
    JR      Z, NET_L_NO_UDP
    JP      NET_L_NO_NOTNET

NET_L_NO_TCP:
    INC     HL
    LD      A, (HL)
    CALL    NET_UPP
    CP      'C'
    JP      NZ, NET_L_NO_NOTNET
    INC     HL
    LD      A, (HL)
    CALL    NET_UPP
    CP      'P'
    JP      NZ, NET_L_NO_NOTNET
    INC     HL
    LD      A, (HL)
    CP      ':'
    JP      NZ, NET_L_NO_NOTNET
    LD      A, PROTO_TCP
    JR      NET_L_NO_PFXOK

NET_L_NO_UDP:
    INC     HL
    LD      A, (HL)
    CALL    NET_UPP
    CP      'D'
    JP      NZ, NET_L_NO_NOTNET
    INC     HL
    LD      A, (HL)
    CALL    NET_UPP
    CP      'P'
    JP      NZ, NET_L_NO_NOTNET
    INC     HL
    LD      A, (HL)
    CP      ':'
    JP      NZ, NET_L_NO_NOTNET
    LD      A, PROTO_UDP

NET_L_NO_PFXOK:
    LD      (NET_TMP_PROTO), A
    INC     HL                      ; HL apunta a "host:puerto"
    POP     AF                      ; Descartar HL original

    LD      A, 0FFh
    LD      (NET_DBG_OPEN), A
    LD      (NET_DBG_TX), A
    LD      (NET_DBG_RX), A

    PUSH    HL
    CALL    NET_INIT_UNAPI
    POP     HL
    JP      C, NET_L_NO_FAIL

    PUSH    HL
    CALL    NET_ALLOC_SLOT
    POP     HL
    JP      C, NET_L_NO_FAIL
    LD      (NET_CUR_SLOT), A

    ; Extraer hostname en NET_HOSTBUF
    LD      DE, NET_HOSTBUF
    LD      B, 0
NET_L_NO_CPH:
    LD      A, (HL)
    CP      ':'
    JR      Z, NET_L_NO_HEND
    CP      NET_CR
    JP      Z, NET_L_NO_FAIL
    CP      '"'
    JP      Z, NET_L_NO_FAIL
    CP      ' '
    JP      Z, NET_L_NO_FAIL
    LD      (DE), A
    INC     DE
    INC     HL
    INC     B
    LD      A, B
    CP      63
    JR      C, NET_L_NO_CPH
    JP      NET_L_NO_FAIL

NET_L_NO_HEND:
    XOR     A
    LD      (DE), A
    LD      A, B
    OR      A
    JP      Z, NET_L_NO_FAIL
    INC     HL                      ; Saltar ':'

    ; Parsear puerto decimal (1..65535) en DE
    LD      DE, 0
    LD      B, 0
NET_L_NO_PLP:
    LD      A, (HL)
    CP      '0'
    JR      C, NET_L_NO_PEND
    CP      '9' + 1
    JR      NC, NET_L_NO_PEND
    SUB     '0'
    PUSH    HL
    LD      H, D
    LD      L, E
    ADD     HL, HL
    ADD     HL, HL
    ADD     HL, DE
    ADD     HL, HL
    LD      E, A
    LD      D, 0
    ADD     HL, DE
    EX      DE, HL
    POP     HL
    INC     HL
    INC     B
    JR      NET_L_NO_PLP

NET_L_NO_PEND:
    LD      A, B
    OR      A
    JP      Z, NET_L_NO_FAIL
    LD      A, D
    OR      E
    JP      Z, NET_L_NO_FAIL
    LD      (NET_PAR + 4), DE

    ; IPv4 literal sin DNS, o resolver via TCPIP_DNS_Q/S
    CALL    NET_PARSE_IP
    JP      NC, NET_L_NO_DNSDN

    LD      HL, NET_HOSTBUF
    LD      B, 0
    LD      A, TCPIP_DNS_Q
    CALL    NET_CALL_UNAPI
    OR      A
    JP      NZ, NET_L_NO_FAIL
    LD      A, B
    CP      2
    JR      Z, NET_L_NO_DNSSV

NET_L_NO_DNSWT:
    CALL    NET_CHK_ESC
    JP      C, NET_L_NO_FAIL
    LD      A, TCPIP_WAIT
    CALL    NET_CALL_UNAPI
    LD      B, 0
    LD      A, TCPIP_DNS_S
    CALL    NET_CALL_UNAPI
    OR      A
    JP      NZ, NET_L_NO_FAIL
    LD      A, B
    CP      1
    JR      Z, NET_L_NO_DNSWT
    CP      2
    JP      NZ, NET_L_NO_FAIL

NET_L_NO_DNSSV:
    LD      (NET_PAR + 0), HL
    LD      (NET_PAR + 2), DE

NET_L_NO_DNSDN:
    LD      A, (NET_TMP_PROTO)
    CP      PROTO_UDP
    JR      Z, NET_L_NO_OUDP

    ; Apertura TCP
    LD      HL, 0FFFFh
    LD      (NET_PAR + 6), HL
    LD      HL, 0
    LD      (NET_PAR + 8), HL
    XOR     A
    LD      (NET_PAR + 10), A

    LD      HL, NET_PAR
    LD      A, TCPIP_TCP_OPEN
    CALL    NET_CALL_UNAPI
    LD      (NET_DBG_OPEN), A
    OR      A
    JP      NZ, NET_L_NO_FAIL
    LD      A, B
    LD      (NET_TMP_CONN), A

NET_L_NO_CWT:
    CALL    NET_CHK_ESC
    JR      C, NET_L_NO_CABT
    LD      A, TCPIP_WAIT
    CALL    NET_CALL_UNAPI
    LD      A, (NET_TMP_CONN)
    LD      B, A
    LD      HL, 0
    LD      A, TCPIP_TCP_STATE
    CALL    NET_CALL_UNAPI
    OR      A
    JR      NZ, NET_L_NO_CABT
    LD      A, B
    CP      TCP_ST_ESTAB
    JR      Z, NET_L_NO_COK
    CP      TCP_ST_SYNSENT
    JR      Z, NET_L_NO_CWT
    CP      TCP_ST_SYNRCVD
    JR      Z, NET_L_NO_CWT

NET_L_NO_CABT:
    LD      A, (NET_TMP_CONN)
    LD      B, A
    LD      A, TCPIP_TCP_ABORT
    CALL    NET_CALL_UNAPI
    JR      NET_L_NO_FAIL

    ; Apertura UDP
NET_L_NO_OUDP:
    LD      HL, 0FFFFh
    LD      B, 0
    LD      A, TCPIP_UDP_OPEN
    CALL    NET_CALL_UNAPI
    LD      (NET_DBG_OPEN), A
    OR      A
    JR      NZ, NET_L_NO_FAIL
    LD      A, B
    LD      (NET_TMP_CONN), A

NET_L_NO_COK:
    CALL    NET_SLOT_PTR
    LD      A, (NET_TMP_CONN)
    LD      (HL), A                 ; +0: conn_id
    INC     HL
    XOR     A
    LD      (HL), A                 ; +1: rx_pos
    INC     HL
    LD      (HL), A                 ; +2: rx_len
    INC     HL
    LD      (HL), A                 ; +3: tx_len
    INC     HL
    LD      A, (NET_TMP_PROTO)
    LD      (HL), A                 ; +4: proto
    INC     HL                      ; +5..+10: IP + puerto remoto
    EX      DE, HL
    LD      HL, NET_PAR
    LD      BC, 6
    LDIR

    LD      A, (NET_CUR_SLOT)
    OR      80h
    LD      B, A
    SCF
    RET

NET_L_NO_NOTNET:
    POP     HL
    OR      A
    RET

NET_L_NO_FAIL:
    XOR     A
    SCF
    RET

; NET_BGET: B = 80h|slot -> A = byte (0 si EOF), Carry = 0 OK / Carry = 1 EOF
NET_BGET:
    CALL    NET_PREP_HANDLE
    JR      Z, NET_L_BG_EOF
    CALL    NET_MAYBE_FLUSH_TX

    INC     HL
    LD      E, (HL)                 ; rx_pos
    INC     HL
    LD      D, (HL)                 ; rx_len
    LD      A, E
    CP      D
    JR      C, NET_L_BG_BUF

    INC     HL
    INC     HL                      ; proto (+4)
    LD      A, (HL)
    CP      PROTO_UDP
    JR      Z, NET_L_BG_UDPS

NET_L_BG_POLL:
    CALL    NET_CHK_ESC
    JR      C, NET_L_BG_EOF
    CALL    NET_RX_TRY
    OR      A
    JR      NZ, NET_L_BG_EOF
    LD      A, B
    OR      C
    JR      NZ, NET_L_BG_BUF
    CALL    NET_TCP_OPEN_CHK
    JR      NZ, NET_L_BG_POLL
    JR      NET_L_BG_EOF

NET_L_BG_UDPS:
    LD      HL, NET_UDP_TICKS
    LD      (NET_TMP_TMO), HL

NET_L_BG_UDPP:
    CALL    NET_CHK_ESC
    JR      C, NET_L_BG_EOF
    CALL    NET_RX_TRY
    CP      NET_ERR_NO_DATA
    JR      Z, NET_L_BG_UDPW
    OR      A
    JR      NZ, NET_L_BG_EOF
    LD      A, B
    OR      C
    JR      NZ, NET_L_BG_BUF

NET_L_BG_UDPW:
    LD      HL, (NET_TMP_TMO)
    DEC     HL
    LD      (NET_TMP_TMO), HL
    LD      A, H
    OR      L
    JR      NZ, NET_L_BG_UDPP
    JR      NET_L_BG_EOF

NET_L_BG_BUF:
    CALL    NET_SLOT_PTR
    INC     HL
    LD      C, (HL)
    INC     (HL)
    CALL    NET_RXBUF_PTR
    LD      L, C
    LD      H, 0
    ADD     HL, DE
    LD      A, (HL)
    OR      A
    RET

NET_L_BG_EOF:
    XOR     A
    SCF
    RET

; NET_EXT: B = 80h|slot -> HL = bytes disponibles en RX (sondeo no bloqueante)
NET_EXT:
    CALL    NET_PREP_HANDLE
    JR      Z, NET_L_EX_Z
    CALL    NET_MAYBE_FLUSH_TX

    INC     HL
    LD      E, (HL)
    INC     HL
    LD      A, (HL)
    SUB     E
    JR      NZ, NET_L_EX_RA

    CALL    NET_RX_TRY
    OR      A
    JR      NZ, NET_L_EX_Z
    LD      A, B
    OR      C
    JR      Z, NET_L_EX_Z
    LD      A, C

NET_L_EX_RA:
    LD      L, A
    LD      H, 0
    RET

NET_L_EX_Z:
    LD      HL, 0
    RET

; NET_BPUT: B = 80h|slot, A = byte
NET_BPUT:
    LD      (NET_TMP_BYTE), A
    CALL    NET_PREP_HANDLE
    RET     Z
    LD      B, A
    INC     HL
    INC     HL
    INC     HL                      ; tx_len (+3)
    LD      C, (HL)
    INC     (HL)

    CALL    NET_TXBUF_PTR
    LD      L, C
    LD      H, 0
    ADD     HL, DE
    LD      A, (NET_TMP_BYTE)
    LD      (HL), A

    LD      A, C
    INC     A
    CP      NET_TX_SIZE
    JR      NC, NET_L_BP_FL

    LD      A, B
    CP      PROTO_UDP
    JR      Z, NET_L_BP_OK
    LD      A, (NET_TMP_BYTE)
    CP      NET_LF
    JR      NZ, NET_L_BP_OK

NET_L_BP_FL:
    CALL    NET_FLUSH_TX
NET_L_BP_OK:
    XOR     A
    RET

; NET_SHUT: B = 80h|slot
NET_SHUT:
    CALL    NET_PREP_HANDLE
    RET     Z
    CALL    NET_FLUSH_TX
    CALL    NET_SLOT_PTR
    LD      B, (HL)
    LD      DE, 4
    ADD     HL, DE
    LD      A, (HL)
    LD      (HL), PROTO_FREE
    CP      PROTO_UDP
    LD      A, TCPIP_TCP_CLOSE
    JR      NZ, NET_L_SH_DO
    LD      A, TCPIP_UDP_CLOSE
NET_L_SH_DO:
    JP      NET_CALL_UNAPI

; NET_STAT: B = 80h|slot -> A=0 (Z) si EOF/cerrado, A=1 (NZ) si abierto/datos
NET_STAT:
    CALL    NET_PREP_HANDLE
    RET     Z
    INC     HL
    LD      E, (HL)
    INC     HL
    LD      A, E
    CP      (HL)
    JR      C, NET_L_ST_OPN
    INC     HL
    INC     HL
    LD      A, (HL)
    CP      PROTO_UDP
    JR      Z, NET_L_ST_OPN
    LD      A, TCPIP_WAIT
    CALL    NET_CALL_UNAPI
    JP      NET_TCP_OPEN_CHK
NET_L_ST_OPN:
    LD      A, 1
    OR      A
    RET

; --- Auxiliares internos ---
NET_PREP_HANDLE:
    LD      A, B
    AND     7Fh
    CP      NET_MAX_SOCK
    JR      C, NET_L_PH_OK
    XOR     A
    RET
NET_L_PH_OK:
    LD      (NET_CUR_SLOT), A
    CALL    NET_SLOT_PTR
    PUSH    HL
    LD      DE, 4
    ADD     HL, DE
    LD      A, (HL)
    POP     HL
    OR      A
    RET

NET_MAYBE_FLUSH_TX:
    PUSH    HL
    INC     HL
    INC     HL
    INC     HL
    LD      A, (HL)
    POP     HL
    OR      A
    RET     Z
    CALL    NET_FLUSH_TX
    JP      NET_SLOT_PTR

NET_RX_TRY:
    LD      A, TCPIP_WAIT
    CALL    NET_CALL_UNAPI
    CALL    NET_SLOT_PTR
    LD      B, (HL)
    LD      DE, 4
    ADD     HL, DE
    LD      A, (HL)
    PUSH    AF
    CALL    NET_RXBUF_PTR
    POP     AF
    CP      PROTO_UDP
    JR      Z, NET_L_RT_UDP
    LD      HL, NET_RX_SIZE
    LD      A, TCPIP_TCP_RCV
    JR      NET_L_RT_DO
NET_L_RT_UDP:
    EX      DE, HL
    LD      DE, NET_RX_SIZE
    LD      A, TCPIP_UDP_RCV
NET_L_RT_DO:
    CALL    NET_CALL_UNAPI
    LD      (NET_DBG_RX), A
    OR      A
    RET     NZ
    LD      A, B
    OR      C
    RET     Z
    PUSH    BC
    CALL    NET_SLOT_PTR
    INC     HL
    LD      (HL), 0
    INC     HL
    POP     BC
    LD      (HL), C
    XOR     A
    RET

NET_TCP_OPEN_CHK:
    CALL    NET_SLOT_PTR
    LD      B, (HL)
    LD      HL, 0
    LD      A, TCPIP_TCP_STATE
    CALL    NET_CALL_UNAPI
    OR      A
    JR      NZ, NET_L_TOC_C
    LD      A, H
    OR      L
    JR      NZ, NET_L_TOC_O
    LD      A, B
    CP      TCP_ST_ESTAB
    JR      Z, NET_L_TOC_O
    CP      TCP_ST_SYNSENT
    JR      Z, NET_L_TOC_O
    CP      TCP_ST_SYNRCVD
    JR      Z, NET_L_TOC_O
NET_L_TOC_C:
    XOR     A
    RET
NET_L_TOC_O:
    LD      A, 1
    OR      A
    RET

NET_FLUSH_TX:
    CALL    NET_SLOT_PTR
    LD      A, (HL)
    LD      (NET_TMP_CONN), A
    INC     HL
    INC     HL
    INC     HL
    LD      E, (HL)
    INC     HL
    LD      A, (HL)
    OR      A
    RET     Z
    LD      A, E
    OR      A
    RET     Z
    LD      (NET_TMP_LEN), A
    DEC     HL
    LD      (HL), 0
    INC     HL
    LD      A, (HL)
    CP      PROTO_UDP
    JR      Z, NET_L_FT_UDP

NET_L_FT_RET:
    CALL    NET_CHK_ESC
    RET     C
    LD      A, TCPIP_WAIT
    CALL    NET_CALL_UNAPI
    CALL    NET_TXBUF_PTR
    LD      A, (NET_TMP_LEN)
    LD      L, A
    LD      H, 0
    LD      A, (NET_TMP_CONN)
    LD      B, A
    LD      C, 1
    LD      A, TCPIP_TCP_SEND
    CALL    NET_CALL_UNAPI
    LD      (NET_DBG_TX), A
    CP      NET_ERR_BUFFER
    JR      Z, NET_L_FT_RET
    RET

NET_L_FT_UDP:
    LD      DE, 7
    ADD     HL, DE
    LD      A, (NET_TMP_LEN)
    LD      (HL), A
    INC     HL
    LD      (HL), 0

NET_L_FT_URET:
    CALL    NET_CHK_ESC
    RET     C
    LD      A, TCPIP_WAIT
    CALL    NET_CALL_UNAPI
    CALL    NET_TXBUF_PTR
    PUSH    DE
    CALL    NET_SLOT_PTR
    LD      BC, 5
    ADD     HL, BC
    EX      DE, HL
    POP     HL
    LD      A, (NET_TMP_CONN)
    LD      B, A
    LD      A, TCPIP_UDP_SEND
    CALL    NET_CALL_UNAPI
    LD      (NET_DBG_TX), A
    CP      NET_ERR_BUFFER
    JR      Z, NET_L_FT_URET
    RET

NET_PARSE_IP:
    LD      HL, NET_HOSTBUF
    LD      DE, NET_PAR
    LD      B, 4
NET_L_PI_OCT:
    LD      C, 0
    LD      A, (HL)
    CP      '0'
    JR      C, NET_L_PI_FL
    CP      '9' + 1
    JR      NC, NET_L_PI_FL
NET_L_PI_DIG:
    LD      A, (HL)
    CP      '0'
    JR      C, NET_L_PI_SEP
    CP      '9' + 1
    JR      NC, NET_L_PI_SEP
    SUB     '0'
    PUSH    BC
    LD      B, A
    LD      A, C
    CP      26
    JR      NC, NET_L_PI_OVF
    ADD     A, A
    LD      C, A
    ADD     A, A
    ADD     A, A
    ADD     A, C
    ADD     A, B
    JR      C, NET_L_PI_OVF
    POP     BC
    LD      C, A
    INC     HL
    JR      NET_L_PI_DIG
NET_L_PI_OVF:
    POP     BC
    SCF
    RET
NET_L_PI_SEP:
    LD      A, C
    LD      (DE), A
    INC     DE
    DEC     B
    JR      Z, NET_L_PI_LST
    LD      A, (HL)
    CP      '.'
    JR      NZ, NET_L_PI_FL
    INC     HL
    JR      NET_L_PI_OCT
NET_L_PI_LST:
    LD      A, (HL)
    OR      A
    RET     Z
NET_L_PI_FL:
    SCF
    RET

; NET_CHK_ESC: comprueba tecla ESC directamente en NEWKEY_ROW7 (0FBECh, bit 2 = 0)
NET_CHK_ESC:
    LD      A, (NEWKEY_ROW7)
    BIT     2, A
    JR      Z, NET_L_CE_ESC
    OR      A
    RET
NET_L_CE_ESC:
    SCF
    RET

NET_ALLOC_SLOT:
    LD      HL, NET_SOCK_TBL + 4
    LD      B, 0
NET_L_AS_LP:
    LD      A, (HL)
    OR      A
    JR      Z, NET_L_AS_OK
    LD      DE, NET_SLOT_SZ
    ADD     HL, DE
    INC     B
    LD      A, B
    CP      NET_MAX_SOCK
    JR      C, NET_L_AS_LP
    SCF
    RET
NET_L_AS_OK:
    LD      A, B
    OR      A
    RET

NET_SLOT_PTR:
    LD      A, (NET_CUR_SLOT)
    ADD     A, A
    ADD     A, A
    ADD     A, A
    ADD     A, A
    LD      E, A
    LD      D, 0
    LD      HL, NET_SOCK_TBL
    ADD     HL, DE
    RET

NET_RXBUF_PTR:
    LD      A, (NET_CUR_SLOT)
    SRL     A
    LD      H, A
    LD      A, 0
    RRA
    LD      L, A
    LD      DE, NET_RX_POOL
    ADD     HL, DE
    EX      DE, HL
    RET

NET_TXBUF_PTR:
    LD      A, (NET_CUR_SLOT)
    RRCA
    RRCA
    LD      L, A
    LD      H, 0
    LD      DE, NET_TX_POOL
    ADD     HL, DE
    EX      DE, HL
    RET

NET_UPP:
    CP      'a'
    RET     C
    CP      'z' + 1
    RET     NC
    AND     5Fh
    RET

; --- Variables y buffers de red (en Pagina 0) ---
NET_UNAPI_RDY:      DEFB 0
NET_UNAPI_SEG:      DEFB 0
NET_UNAPI_SLOT:     DEFB 0
NET_UNAPI_ADDR:     DEFW 0

NET_CUR_SLOT:       DEFB 0
NET_TMP_CONN:       DEFB 0
NET_TMP_PROTO:      DEFB 0
NET_TMP_BYTE:       DEFB 0
NET_TMP_LEN:        DEFB 0
NET_TMP_TMO:        DEFW 0

NET_PAR:            DEFS 12, 0
NET_HOSTBUF:        DEFS 64, 0
NET_CRPATH:         DEFS 66, 0

NET_SOCK_TBL:       DEFS NET_MAX_SOCK * NET_SLOT_SZ, 0
NET_RX_POOL:        DEFS NET_MAX_SOCK * NET_RX_SIZE, 0
NET_TX_POOL:        DEFS NET_MAX_SOCK * NET_TX_SIZE, 0

NET_DBG_OPEN:       DEFB 0FFh
NET_DBG_TX:         DEFB 0FFh
NET_DBG_RX:         DEFB 0FFh
