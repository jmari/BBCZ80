10 REM ===================================================================
   20 REM  DEMO_GRX.BAS - Test de comandos graficos bbc2z80 v0.3 + GRX.LIB
   30 REM  Requisitos: LD GRX.LIB   |   Compilar: make DEMO_GRX.COM
   40 REM ===================================================================
   50 MODE 5
   60 OFF
   70 REM --- 1. Paleta RGB MSX2 (0..7) + CLG con color de fondo BG ---
   80 COLOUR 4, 0, 1, 4
   90 GCOL 0, 128 + 4
  100 CLG
  110 REM --- 2. Marco exterior con RECTANGLE (hueco) y lineas ---
  120 GCOL 0, 15
  130 RECTANGLE 20, 20, 1239, 980
  140 LINE 20, 20, 1259, 1000
  150 LINE 20, 1000, 1259, 20
  160 REM --- 3. Rectangulo relleno, circulos y elipses ---
  170 GCOL 0, 1
  180 RECTANGLE FILL 80, 740, 240, 180
  190 GCOL 0, 11
  200 CIRCLE FILL 640, 512, 180
  210 GCOL 0, 8
  220 CIRCLE 640, 512, 220
  230 GCOL 0, 10
  240 ELLIPSE FILL 1000, 512, 150, 90
  250 GCOL 0, 15
  260 ELLIPSE 1000, 512, 180, 120
  270 REM --- 4. MOVE / DRAW / BY / PLOT / triangulo relleno (PLOT 85) ---
  280 GCOL 0, 14
  290 MOVE 140, 120
  300 MOVE 320, 120
  310 PLOT 85, 230, 320
  320 GCOL 0, 15
  330 MOVE 140, 120 : DRAW BY 180, 0 : DRAW BY -90, 200 : DRAW 140, 120
  340 PLOT 230, 180 : PLOT BY 20, 0
  350 REM --- 5. Copia de bloque VRAM (RECTANGLE ... TO) ---
  360 RECTANGLE 80, 740, 240, 180 TO 920, 740
  370 REM --- 6. ORIGIN temporal + dibujo centrado + restaurar ORIGIN 0,0 ---
  380 ORIGIN 640, 512
  390 GCOL 0, 4
  400 CIRCLE 0, 0, 100
  410 ORIGIN 0, 0
  420 REM --- 7. Comprobar POINT(x,y) sobre el circulo amarillo (color 11) ---
  430 c1% = POINT(640, 512)
  440 c2% = POINT(200, 820)
  450 REM --- 8. Texto en cursor grafico (VDU 5) y texto con TAB(x,y) (VDU 4) ---
  460 GCOL 0, 15
  470 VDU 5
  480 MOVE 420, 950
  490 PRINT "BBC2Z80 v0.3 GRX"
  500 VDU 4
  510 COLOUR 15
  520 PRINT TAB(2, 22); "PT1="; c1%; " PT2="; c2%; " [ESP=Salir]";
  530 REM --- 9. Esperar tecla Espacio o ESC ---
  540 REPEAT
  550   WAIT 1
  560 UNTIL INKEY(-99) OR INKEY(-113)
  570 VDU 20
  580 MODE 0 : ON : END