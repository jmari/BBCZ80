   10 VDU 22, 4
   20 VDU 23, 1, 0; 0; 0; 0; : REM Ocultar cursor hardware
   30 REM --- 1. Definir colores y patrones iniciales ---
   40 REM Tile 226: Roca del acantilado
   50 VDU 23, 226, &7E, &FF, &DB, &FF, &BD, &FF, &E7, &7E
   60 VDU 23, 30,  &E1, &E1, &61, &61, &E1, &61, &61, &11
   70 REM Tile 224: Agua cayendo (solo definimos color una vez)
   80 VDU 23, 224, 0, 0, 0, 0, 0, 0, 0, 0
   90 VDU 23, 30,  &F5, &75, &F4, &74, &F5, &75, &74, &F4
  100 REM Tile 225: Espuma en la base de la cascada
  110 VDU 23, 225, &55, &AA, &FF, &7E, &FF, &DB, &FF, &FF
  120 VDU 23, 30,  &F4, &F5, &F7, &F7, &75, &74, &54, &54
  130 REM Tile 227: Superficie del lago
  140 VDU 23, 227, &00, &66, &00, &00, &00, &99, &00, &00
  150 VDU 23, 30,  &74, &74, &54, &54, &54, &74, &54, &54
  160 REM --- 2. Patron base de 8 filas para la cascada (rotara hacia abajo) ---

  170 DIM W%(7)
  180 W%(0)=&49 : W%(1)=&49 : W%(2)=&08 : W%(3)=&92
  190 W%(4)=&92 : W%(5)=&10 : W%(6)=&24 : W%(7)=&24
  200 REM --- 3. Dibujar el escenario UNA SOLA VEZ ---
  210 PRINT TAB(5, 1); "EFECTO CASCADA CON TILES"
  220 FOR Y = 3 TO 17
  230   PRINT TAB(9, Y); CHR$(226);CHR$(226);
  240   FOR X = 11 TO 18 : PRINT CHR$(224); : NEXT X
  250   PRINT CHR$(226);CHR$(226);
  260 NEXT Y
  270 PRINT TAB(9, 18); CHR$(226);CHR$(226);
  280 FOR X = 11 TO 18 : PRINT CHR$(225); : NEXT X
  290 PRINT CHR$(226);CHR$(226);
  300 FOR Y = 19 TO 21
  310   PRINT TAB(7, Y);
  320   FOR X = 7 TO 22 : PRINT CHR$(227); : NEXT X
  330 NEXT Y
  340 REM --- 4. Bucle de animacion (solo actualiza patrones en VRAM) ---
  350 F = 0 : S = 0
  360 REPEAT
  370   VDU 23, 224, W%(F), W%((F+1)AND 7), W%((F+2)AND 7), W%((F+3)AND 7), W%((
F+4)AND 7), W%((F+5)AND 7), W%((F+6)AND 7), W%((F+7)AND 7)
  380   IF S = 0 THEN VDU 23, 225, &55, &AA, &FF, &7E, &FF, &DB, &FF, &FF ELSE V
DU 23, 225, &AA, &55, &7E, &FF, &DB, &FF, &FF, &7E
  390   F = (F + 7) AND 7
  400   S = 1 - S
  410   FOR D = 1 TO 35 : NEXT D
  420 UNTIL INKEY(0) <> -1
  430 VDU 23, 1, 1; 0; 0; 0; : REM Restaurar cursor
