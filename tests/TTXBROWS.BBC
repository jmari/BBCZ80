10 REM =============================================================
   20 REM TTXNAV.BAS - Navegador Teletexto/Viewdata para BBC BASIC MSX
   30 REM Requiere: TTX.LIB v1.04 (EXTBIO ID 154) + net.asm (INL/UNAPI)
   40 REM =============================================================
   50 TTX% = 154
   60 SYS TTX%, 0 TO id%, ver%
   70 IF id% <> TTX% THEN PRINT "Error: carga antes LD TTX.LIB" : END
   80 :
   90 DIM ROWBUF% 40, SAV0% 40, PAGEBUF% 1024, HIST$(8)
  100 MD% = &87 : CS% = 0 : REV% = 0 : SOCK% = 0 : INVIEW% = 0
  110 HTOP% = 0 : CAPN% = 0 : BARVIS% = 1 : HAS_SAV0% = 0
  120 URL$ = "vtx://glasstty.com:6502" : CURURL$ = ""
  130 UPOS% = LEN(URL$) : USCR% = 0 : STATCH$ = " "
  140 :
  150 PROCinit_screen
  160 PROChome
  170 IF FNedit_url THEN PROCnavigate(URL$, TRUE)
  180 :
  190 REM --- Bucle principal del navegador ---
  200 REPEAT
  210   IF MD% = &88 THEN SYS TTX%, 13, 255 TO ph%
  220   IF SOCK% <> 0 AND INVIEW% THEN PROCpoll_viewdata
  230   K% = INKEY(0)
  240   IF K% <> -1 THEN PROCkey_main(K%)
  250 UNTIL K% = 24
  260 :
  270 PROCclose_sock
  280 SYS TTX%, 3, 0
  290 MODE 0
  300 END
  310 :
  320 REM =============================================================
  330 REM INICIALIZACION DE PANTALLA (MODE &87 / MODE &88)
  340 REM =============================================================
  350 DEF PROCinit_screen
  360   IF MD% = &87 THEN MODE &87 ELSE MODE &88
  370   SYS TTX%, 11, 0, 0
  380   PROCapply_cfg
  390 ENDPROC
  400 :
  410 DEF PROCapply_cfg
  420   REM bit1=ES, bit2=Viewdata ESC, bit3=Telnet IAC (bit0=0 burst flush)
  430   LOCAL fl%
  440   fl% = (CS% * 2) + 4 + 8
  450   SYS TTX%, 16, fl% TO old%
  460   SYS TTX%, 12, REV%
  470 ENDPROC
  480 :
  490 REM =============================================================
  500 REM BARRA SUPERIOR DE URL (FILA 0) Y ESTADO (FILA 24)
  510 REM =============================================================
  520 DEF PROCdraw_urlbar(edit%)
  530   LOCAL s$, vis$, c_lbl%, c_txt%, lbl$
  540   IF UPOS% < USCR% THEN USCR% = UPOS%
  550   IF UPOS% > USCR% + 31 THEN USCR% = UPOS% - 31
  560   IF USCR% < 0 THEN USCR% = 0
  570   vis$ = MID$(URL$, USCR% + 1, 32)
  580   IF LEN(vis$) < 32 THEN vis$ = vis$ + STRING$(32 - LEN(vis$), " ")
  590   IF edit% THEN
  600     c_lbl% = 135 : lbl$ = "GO>" : c_txt% = 135
  610   ELSE
  620     c_lbl% = 134 : lbl$ = "URL" : c_txt% = 131
  630   ENDIF
  640   s$ = CHR$(132)+CHR$(157)+CHR$(c_lbl%)+lbl$+CHR$(c_txt%)+vis$+STATCH$
  650   PROCput_row(0, s$)
  660   IF edit% THEN
  670     SYS TTX%, 9, 7 + (UPOS% - USCR%), 0
  680     SYS TTX%, 11, 1, 1
  690   ELSE
  700     SYS TTX%, 11, 0, 0
  710   ENDIF
  720 ENDPROC
  730 :
  740 DEF PROCdraw_status(m$)
  750   LOCAL s$, st$, md$, cs$
  760   IF m$ <> "" THEN
  770     s$ = CHR$(132)+CHR$(157)+CHR$(131)+LEFT$(m$, 37)
  780   ELSE
  790     IF MD% = &87 THEN md$ = "87" ELSE md$ = "88"
  800     IF CS% = 0 THEN cs$ = "UK" ELSE cs$ = "ES"
  810     st$ = "^L:URL ^V:"+md$+" ^E:"+cs$+" ^R:RV ^S:SV ^B:BK ^X"
  820     s$ = CHR$(132)+CHR$(157)+CHR$(135)+st$
  830   ENDIF
  840   PROCput_row(24, s$)
  850 ENDPROC
  860 :
  870 DEF PROCput_row(r%, s$)
  880   LOCAL i%, l%
  890   l% = LEN(s$) : IF l% > 40 THEN l% = 40
  900   FOR i% = 0 TO l% - 1 : ROWBUF%?i% = ASC(MID$(s$, i% + 1, 1)) : NEXT
  910   IF l% < 40 THEN FOR i% = l% TO 39 : ROWBUF%?i% = 32 : NEXT
  920   SYS TTX%, 7, r%, ROWBUF%
  930   SYS TTX%, 4
  940 ENDPROC
  950 :
  960 DEF PROCsave_row0
  970   LOCAL i%, v%
  980   FOR i% = 0 TO 39 : SYS TTX%, 6, i%, 0 TO v% : SAV0%?i% = v% : NEXT
  990   HAS_SAV0% = 1
 1000 ENDPROC
 1010 :
 1020 DEF PROCrestore_row0
 1030   IF HAS_SAV0% = 0 THEN ENDPROC
 1040   SYS TTX%, 7, 0, SAV0%
 1050   SYS TTX%, 4
 1060   HAS_SAV0% = 0
 1070 ENDPROC
 1080 :
 1090 REM =============================================================
 1100 REM EDITOR DE URL EN LA FILA SUPERIOR
 1110 REM =============================================================
 1120 DEF FNedit_url
 1130   LOCAL k%, done%, ok%, old$
 1140   old$ = URL$
 1150   IF INVIEW% OR BARVIS% = 0 THEN PROCsave_row0
 1160   UPOS% = LEN(URL$)
 1170   PROCdraw_urlbar(TRUE)
 1180   PROCdraw_status("ENTER:Ir  ESC:Cancelar  ^U:Borrar URL")
 1190   done% = FALSE : ok% = FALSE
 1200   REPEAT
 1210     IF MD% = &88 THEN SYS TTX%, 13, 255 TO ph%
 1220     k% = INKEY(0)
 1230     IF k% = 13 THEN done% = TRUE : ok% = TRUE
 1240     IF k% = 27 THEN done% = TRUE : ok% = FALSE : URL$ = old$
 1250     IF k% = 21 THEN URL$ = "" : UPOS% = 0 : USCR% = 0 : PROCdraw_urlbar(TRUE)
 1260     IF (k% = 8 OR k% = 127) AND UPOS% > 0 THEN
 1270       URL$ = LEFT$(URL$, UPOS% - 1) + MID$(URL$, UPOS% + 1)
 1280       UPOS% = UPOS% - 1 : PROCdraw_urlbar(TRUE)
 1290     ENDIF
 1300     IF (k% = 29 OR k% = 136) AND UPOS% > 0 THEN
 1310       UPOS% = UPOS% - 1 : PROCdraw_urlbar(TRUE)
 1320     ENDIF
 1330     IF (k% = 28 OR k% = 137) AND UPOS% < LEN(URL$) THEN
 1340       UPOS% = UPOS% + 1 : PROCdraw_urlbar(TRUE)
 1350     ENDIF
 1360     IF k% = 11 THEN UPOS% = 0 : PROCdraw_urlbar(TRUE)
 1370     IF k% >= 32 AND k% <= 126 AND LEN(URL$) < 80 THEN
 1380       URL$ = LEFT$(URL$, UPOS%) + CHR$(k%) + MID$(URL$, UPOS% + 1)
 1390       UPOS% = UPOS% + 1 : PROCdraw_urlbar(TRUE)
 1400     ENDIF
 1410   UNTIL done%
 1420   SYS TTX%, 11, 0, 0
 1430   IF NOT ok% AND (INVIEW% OR BARVIS% = 0) THEN PROCrestore_row0 ELSE PROCdraw_urlbar(FALSE)
 1440   PROCdraw_status("")
 1450   = ok%
 1460 :
 1470 REM =============================================================
 1480 REM PORTADA / MARCADORES RAPIDOS
 1490 REM =============================================================
 1500 DEF PROChome
 1510   PROCclose_sock
 1520   INVIEW% = 0 : BARVIS% = 1 : HAS_SAV0% = 0 : STATCH$ = " "
 1530   SYS TTX%, 8
 1540   PROCdraw_urlbar(FALSE)
 1550   PROCput_row(2, CHR$(132)+CHR$(157)+CHR$(141)+CHR$(131)+"   MSX TELETEXT BROWSER  v1.2    ")
 1560   PROCput_row(4, CHR$(148)+STRING$(39, CHR$(172)))
 1570   PROCput_row(6, CHR$(134)+"Marcadores rapidos (pulsa 1..4):")
 1580   PROCput_row(8, CHR$(131)+" [1] "+CHR$(135)+"Telstar  "+CHR$(130)+"vtx://glasstty.com:6502")
 1590   PROCput_row(9, CHR$(131)+" [2] "+CHR$(135)+"NXtel    "+CHR$(130)+"vtx://nx.nxtel.org:23280")
 1600   PROCput_row(10, CHR$(131)+" [3] "+CHR$(135)+"HTTP TTX "+CHR$(130)+"http://192.168.1.50/100.ttx")
 1610   PROCput_row(11, CHR$(131)+" [4] "+CHR$(135)+"Disco    "+CHR$(130)+"file://DEMO.TTX")
 1620   PROCput_row(13, CHR$(134)+"Esquemas soportados en la barra URL:")
 1630   PROCput_row(15, CHR$(135)+" vtx://host:puerto  "+CHR$(134)+"Viewdata/Prestel")
 1640   PROCput_row(16, CHR$(135)+" http://host/p.ttx  "+CHR$(134)+"Frame .TTX 1000B")
 1650   PROCput_row(17, CHR$(135)+" udp://host:p/pag   "+CHR$(134)+"Peticion UDP")
 1660   PROCput_row(18, CHR$(135)+" file://nombre.ttx  "+CHR$(134)+"Archivo DOS2")
 1670   PROCput_row(20, CHR$(133)+"^L"+CHR$(135)+" Barra URL   "+CHR$(133)+"^V"+CHR$(135)+" MODE &87/&88")
 1680   PROCput_row(21, CHR$(133)+"^R"+CHR$(135)+" Reveal      "+CHR$(133)+"^E"+CHR$(135)+" Charset UK/ES")
 1690   PROCput_row(22, CHR$(133)+"^S"+CHR$(135)+" Guardar TTX "+CHR$(133)+"^B"+CHR$(135)+" Atras  "+CHR$(133)+"^G"+CHR$(135)+" Home")
 1700   PROCdraw_status("")
 1710 ENDPROC
 1720 :
 1730 REM =============================================================
 1740 REM TECLADO PRINCIPAL Y ATAJOS DE NAVEGADOR
 1750 REM =============================================================
 1760 DEF PROCkey_main(k%)
 1770   IF k% = 12 OR k% = 9 THEN
 1780     IF FNedit_url THEN PROCnavigate(URL$, TRUE)
 1790     ENDPROC
 1800   ENDIF
 1810   IF k% = 22 THEN
 1820     IF MD% = &87 THEN MD% = &88 ELSE MD% = &87
 1830     PROCswitch_mode : ENDPROC
 1840   ENDIF
 1850   IF k% = 18 THEN
 1860     REV% = 1 - REV% : SYS TTX%, 12, REV%
 1870     PROCdraw_status("") : ENDPROC
 1880   ENDIF
 1890   IF k% = 5 THEN
 1900     CS% = 1 - CS% : PROCapply_cfg : SYS TTX%, 4
 1910     PROCdraw_status("") : ENDPROC
 1920   ENDIF
 1930   IF k% = 19 THEN PROCsave_cap : ENDPROC
 1940   IF k% = 2 THEN PROCgo_back : ENDPROC
 1950   IF k% = 7 THEN PROChome : ENDPROC
 1960   IF k% = 21 AND NOT INVIEW% THEN
 1970     IF BARVIS% THEN BARVIS% = 0 : PROCrestore_row0 ELSE BARVIS% = 1 : PROCsave_row0 : PROCdraw_urlbar(FALSE)
 1980     ENDPROC
 1990   ENDIF
 2000   IF NOT INVIEW% AND CURURL$ = "" THEN
 2010     IF k% = 49 THEN URL$ = "vtx://glasstty.com:6502" : PROCnavigate(URL$, TRUE) : ENDPROC
 2020     IF k% = 50 THEN URL$ = "vtx://nx.nxtel.org:23280" : PROCnavigate(URL$, TRUE) : ENDPROC
 2030     IF k% = 51 THEN URL$ = "http://192.168.1.50/100.ttx" : PROCnavigate(URL$, TRUE) : ENDPROC
 2040     IF k% = 52 THEN URL$ = "file://DEMO.TTX" : PROCnavigate(URL$, TRUE) : ENDPROC
 2050   ENDIF
 2060   IF INVIEW% AND SOCK% <> 0 THEN
 2070     IF k% = 13 THEN BPUT#SOCK%, 95 : ENDPROC
 2080     IF k% = 35 THEN BPUT#SOCK%, 95 : ENDPROC
 2090     IF k% >= 32 AND k% <= 126 THEN BPUT#SOCK%, k%
 2100   ENDIF
 2110 ENDPROC
 2120 :
 2130 DEF PROCswitch_mode
 2140   LOCAL i%, r%, c%, v%
 2150   i% = 0
 2160   FOR r% = 0 TO 24
 2170     FOR c% = 0 TO 39
 2180       SYS TTX%, 6, c%, r% TO v% : PAGEBUF%?i% = v% : i% = i% + 1
 2190     NEXT
 2200   NEXT
 2210   PROCinit_screen
 2220   SYS TTX%, 17, PAGEBUF%, 1000
 2230   SYS TTX%, 4
 2240   PROCdraw_status("")
 2250 ENDPROC
 2260 :
 2270 REM =============================================================
 2280 REM ROUTER DE NAVEGACION POR ESQUEMA DE URL
 2290 REM =============================================================
 2300 DEF PROCnavigate(u$, push%)
 2310   LOCAL up$
 2320   u$ = FNtrim$(u$)
 2330   IF u$ = "" THEN ENDPROC
 2340   IF push% AND CURURL$ <> "" AND CURURL$ <> u$ THEN PROCpush_hist(CURURL$)
 2350   URL$ = u$ : CURURL$ = u$
 2360   up$ = FNupper$(u$)
 2370   IF up$ = "HOME" THEN CURURL$ = "" : PROChome : ENDPROC
 2380   IF LEFT$(up$, 6) = "VTX://" THEN PROCopen_vtx(MID$(u$, 7)) : ENDPROC
 2390   IF LEFT$(up$, 6) = "TCP://" THEN PROCopen_vtx(MID$(u$, 7)) : ENDPROC
 2400   IF LEFT$(up$, 7) = "HTTP://" THEN PROCopen_http(MID$(u$, 8)) : ENDPROC
 2410   IF LEFT$(up$, 6) = "UDP://" THEN PROCopen_udp(MID$(u$, 7)) : ENDPROC
 2420   IF LEFT$(up$, 7) = "FILE://" THEN PROCopen_file(MID$(u$, 8)) : ENDPROC
 2430   IF RIGHT$(up$, 4) = ".TTX" OR RIGHT$(up$, 3) = ".M7" THEN
 2440     PROCopen_file(u$) : ENDPROC
 2450   ENDIF
 2460   PROCopen_vtx(u$)
 2470 ENDPROC
 2480 :
 2490 REM =============================================================
 2500 REM 1) CLIENTE VIEWDATA / PRESTEL (TCP)
 2510 REM =============================================================
 2520 DEF PROCopen_vtx(addr$)
 2530   LOCAL h$, p$
 2540   PROCclose_sock
 2550   PROCsplit_hp(addr$, "6502", h$, p$)
 2560   STATCH$ = "*" : PROCdraw_urlbar(FALSE)
 2570   PROCdraw_status("Conectando TCP:" + h$ + ":" + p$ + "...")
 2580   SOCK% = OPENUP("TCP:" + h$ + ":" + p$)
 2590   IF SOCK% = 0 THEN
 2600     STATCH$ = "!" : PROCdraw_urlbar(FALSE)
 2610     PROCdraw_status("Error: sin conexion TCP") : ENDPROC
 2620   ENDIF
 2630   INVIEW% = 1 : BARVIS% = 0 : HAS_SAV0% = 0 : STATCH$ = ">"
 2640   SYS TTX%, 8
 2650   PROCapply_cfg
 2660   PROCdraw_status("Conectado (" + h$ + ")  ^L:URL")
 2670 ENDPROC
 2680 :
 2690 DEF PROCpoll_viewdata
 2700   LOCAL n%, b%
 2710   n% = 0
 2720   WHILE n% < 64 AND EXT#SOCK% > 0
 2730     b% = BGET#SOCK%
 2740     IF b% >= 0 THEN SYS TTX%, 1, b% : n% = n% + 1 ELSE n% = 64
 2750   ENDWHILE
 2760   IF n% > 0 THEN SYS TTX%, 4
 2770 ENDPROC
 2780 :
 2790 REM =============================================================
 2800 REM 2) CARGA HTTP/1.0 DE PAGINAS .TTX (1000 BYTES)
 2810 REM =============================================================
 2820 DEF PROCopen_http(rest$)
 2830   LOCAL sl%, hp$, h$, p$, path$, req$, i%, b%, st%, cnt%, to%
 2840   PROCclose_sock : INVIEW% = 0
 2850   sl% = INSTR(rest$, "/")
 2860   IF sl% = 0 THEN hp$ = rest$ : path$ = "/" ELSE hp$ = LEFT$(rest$, sl%-1) : path$ = MID$(rest$, sl%)
 2870   PROCsplit_hp(hp$, "80", h$, p$)
 2880   STATCH$ = "*" : PROCdraw_urlbar(FALSE)
 2890   PROCdraw_status("HTTP GET " + h$ + path$)
 2900   SOCK% = OPENUP("TCP:" + h$ + ":" + p$)
 2910   IF SOCK% = 0 THEN
 2920     STATCH$ = "!" : PROCdraw_urlbar(FALSE)
 2930     PROCdraw_status("Error al conectar HTTP") : ENDPROC
 2940   ENDIF
 2950   req$ = "GET "+path$+" HTTP/1.0"+CHR$(13)+CHR$(10)
 2960   req$ = req$+"Host: "+h$+CHR$(13)+CHR$(10)
 2970   req$ = req$+"Connection: close"+CHR$(13)+CHR$(10)+CHR$(13)+CHR$(10)
 2980   FOR i% = 1 TO LEN(req$) : BPUT#SOCK%, ASC(MID$(req$, i%, 1)) : NEXT
 2990   st% = 0 : cnt% = 0 : to% = 0
 3000   FOR i% = 0 TO 999 : PAGEBUF%?i% = 32 : NEXT
 3010   REPEAT
 3020     IF EXT#SOCK% > 0 THEN
 3030       b% = BGET#SOCK% : to% = 0
 3040       IF st% < 4 THEN
 3050         IF b% = 13 AND (st% = 0 OR st% = 2) THEN st% = st% + 1 ELSE IF b% = 10 THEN st% = st% + 1 - (st% = 0 OR st% = 2) ELSE st% = 0
 3060       ELSE
 3070         IF cnt% < 1000 THEN PAGEBUF%?cnt% = b% : cnt% = cnt% + 1
 3080       ENDIF
 3090     ELSE
 3100       to% = to% + 1
 3110     ENDIF
 3120   UNTIL cnt% >= 1000 OR to% > 400 OR INKEY(0) = 27
 3130   PROCclose_sock
 3140   SYS TTX%, 17, PAGEBUF%, 1000
 3150   SYS TTX%, 4
 3160   PROCsave_row0 : BARVIS% = 1 : STATCH$ = " "
 3170   PROCdraw_urlbar(FALSE)
 3180   PROCdraw_status("HTTP OK (" + STR$(cnt%) + " B)  ^U:Ver fila 0")
 3190 ENDPROC
 3200 :
 3210 REM =============================================================
 3220 REM 3) CARGA UDP DE PAGINA .TTX (1000 BYTES)
 3230 REM =============================================================
 3240 DEF PROCopen_udp(rest$)
 3250   LOCAL sl%, hp$, h$, p$, q$, i%, cnt%, b%, to%
 3260   PROCclose_sock : INVIEW% = 0
 3270   sl% = INSTR(rest$, "/")
 3280   IF sl% = 0 THEN hp$ = rest$ : q$ = "100" ELSE hp$ = LEFT$(rest$, sl%-1) : q$ = MID$(rest$, sl%+1)
 3290   PROCsplit_hp(hp$, "5050", h$, p$)
 3300   STATCH$ = "*" : PROCdraw_urlbar(FALSE)
 3310   PROCdraw_status("UDP " + h$ + ":" + p$ + " -> " + q$)
 3320   SOCK% = OPENUP("UDP:" + h$ + ":" + p$)
 3330   IF SOCK% = 0 THEN
 3340     STATCH$ = "!" : PROCdraw_urlbar(FALSE)
 3350     PROCdraw_status("Error al abrir UDP") : ENDPROC
 3360   ENDIF
 3370   q$ = q$ + CHR$(13)
 3380   FOR i% = 1 TO LEN(q$) : BPUT#SOCK%, ASC(MID$(q$, i%, 1)) : NEXT
 3390   FOR i% = 0 TO 999 : PAGEBUF%?i% = 32 : NEXT
 3400   cnt% = 0 : to% = 0
 3410   REPEAT
 3420     IF EXT#SOCK% > 0 THEN
 3430       b% = BGET#SOCK% : to% = 0
 3440       IF cnt% < 1000 THEN PAGEBUF%?cnt% = b% : cnt% = cnt% + 1
 3450     ELSE
 3460       to% = to% + 1
 3470     ENDIF
 3480   UNTIL cnt% >= 1000 OR to% > 250 OR INKEY(0) = 27
 3490   PROCclose_sock
 3500   SYS TTX%, 17, PAGEBUF%, 1000
 3510   SYS TTX%, 4
 3520   PROCsave_row0 : BARVIS% = 1 : STATCH$ = " "
 3530   PROCdraw_urlbar(FALSE)
 3540   PROCdraw_status("UDP OK (" + STR$(cnt%) + " B)  ^U:Ver fila 0")
 3550 ENDPROC
 3560 :
 3570 REM =============================================================
 3580 REM 4) ARCHIVO LOCAL .TTX / .M7 Y CAPTURA A DISCO (DMA_BUF &80)
 3590 REM =============================================================
 3600 DEF PROCopen_file(fn$)
 3610   LOCAL err%, cnt%
 3620   PROCclose_sock : INVIEW% = 0
 3630   $&80 = fn$
 3640   SYS TTX%, 14, 0, 0 TO err%, cnt%
 3650   IF err% <> 0 THEN
 3660     STATCH$ = "!" : PROCdraw_urlbar(FALSE)
 3670     PROCdraw_status("Error disco " + STR$(err%) + ": " + fn$) : ENDPROC
 3680   ENDIF
 3690   PROCsave_row0 : BARVIS% = 1 : STATCH$ = " "
 3700   PROCdraw_urlbar(FALSE)
 3710   PROCdraw_status("Cargado " + fn$ + " (" + STR$(cnt%) + " B)")
 3720 ENDPROC
 3730 :
 3740 DEF PROCsave_cap
 3750   LOCAL fn$, err%, cnt%
 3760   CAPN% = CAPN% + 1
 3770   fn$ = "CAP" + RIGHT$("000" + STR$(CAPN%), 3) + ".TTX"
 3780   IF BARVIS% AND HAS_SAV0% THEN PROCrestore_row0
 3790   $&80 = fn$
 3800   SYS TTX%, 15, 0 TO err%, cnt%
 3810   IF BARVIS% THEN PROCsave_row0 : PROCdraw_urlbar(FALSE)
 3820   IF err% = 0 THEN PROCdraw_status("Guardado: " + fn$) ELSE PROCdraw_status("Error guardar: " + STR$(err%))
 3830 ENDPROC
 3840 :
 3850 REM =============================================================
 3860 REM HISTORIAL Y UTILIDADES DE CADENAS
 3870 REM =============================================================
 3880 DEF PROCpush_hist(u$)
 3890   LOCAL i%
 3900   IF HTOP% = 8 THEN FOR i% = 1 TO 7 : HIST$(i%) = HIST$(i%+1) : NEXT : HTOP% = 7
 3910   HTOP% = HTOP% + 1 : HIST$(HTOP%) = u$
 3920 ENDPROC
 3930 :
 3940 DEF PROCgo_back
 3950   LOCAL u$
 3960   IF HTOP% = 0 THEN PROChome : ENDPROC
 3970   u$ = HIST$(HTOP%) : HTOP% = HTOP% - 1
 3980   PROCnavigate(u$, FALSE)
 3990 ENDPROC
 4000 :
 4010 DEF PROCclose_sock
 4020   IF SOCK% <> 0 THEN CLOSE#SOCK% : SOCK% = 0
 4030 ENDPROC
 4040 :
 4050 DEF PROCsplit_hp(s$, def_p$, RETURN h$, RETURN p$)
 4060   LOCAL c%
 4070   c% = INSTR(s$, ":")
 4080   IF c% = 0 THEN h$ = s$ : p$ = def_p$ ELSE h$ = LEFT$(s$, c%-1) : p$ = MID$(s$, c%+1)
 4090 ENDPROC
 4100 :
 4110 DEF FNtrim$(s$)
 4120   WHILE LEFT$(s$, 1) = " " : s$ = MID$(s$, 2) : ENDWHILE
 4130   WHILE RIGHT$(s$, 1) = " " : s$ = LEFT$(s$, LEN(s$)-1) : ENDWHILE
 4140   = s$
 4150 :
 4160 DEF FNupper$(s$)
 4170   LOCAL i%, c%, r$
 4180   r$ = ""
 4190   FOR i% = 1 TO LEN(s$)
 4200     c% = ASC(MID$(s$, i%, 1))
 4210     IF c% >= 97 AND c% <= 122 THEN c% = c% - 32
 4220     r$ = r$ + CHR$(c%)
 4230   NEXT
 4240   = r$