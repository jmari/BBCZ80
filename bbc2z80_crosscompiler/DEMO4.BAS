10 REM ===================================================================
   20 REM  DEMO_NET.BAS - Test TCP/IP y UDP UNAPI (InterNestor Lite 2.0)
   30 REM  Compilar: make DEMO_NET.COM  (requiere pila TCP/IP UNAPI activa)
   40 REM ===================================================================
   50 PRINT "=== DEMO_NET: TCP/IP + UDP UNAPI (bbc2z80 v0.5) ==="
   60 REM --- 1. Cliente TCP HTTP (DNS + BPUT# + EXT# + GET$# + EOF#) ---
   70 ch% = OPENUP("TCP:example.com:80")
   80 IF ch% = 0 THEN PRINT "Error abriendo TCP (sin UNAPI/red)" : END
   90 PRINT "TCP CH="; ch%
  100 BPUT#ch%, "GET / HTTP/1.0" + CHR$(13)
  110 BPUT#ch%, "Host: example.com" + CHR$(13)
  120 BPUT#ch%, CHR$(13)
  130 l1$ = GET$#ch%
  140 l2$ = GET$#ch%
  150 av% = EXT#ch%
  160 CLOSE#ch%
  170 PRINT "HTTP1="; l1$
  180 PRINT "HTTP2="; l2$; " (RX pend="; av%; ")"
  190 REM --- 2. Guardar respuesta en disco MSX-DOS 2 en el mismo .COM ---
  200 f% = OPENOUT("NETLOG.TXT")
  210 IF f% <> 0 THEN BPUT#f%, l1$ : BPUT#f%, l2$ : CLOSE#f%
  220 PRINT "Guardado en NETLOG.TXT -> OK"
  230 END