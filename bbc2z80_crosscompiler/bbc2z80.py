#!/usr/bin/env python3
"""
bbc2z80.py v0.7 - Cross-compilador de BBC BASIC (MSX2 / MSX-DOS 2) a z88dk-z80asm
=================================================================================
Compila programas BBC BASIC (.BAS) a ensamblador Z80 (z88dk-z80asm -> .COM):
  - Enteros 16 bits con signo (%): Z80 nativo rapido + constant folding + peephole
  - Coma flotante 40 bits (sin sufijo): enlace directo a math.asm (FPP R.T. Russell)
      SIN, COS, TAN, ASN, ACS, ATN, SQR, EXP, LN, LOG, DEG, RAD, INT, ABS, SGN,
      PI, /, ^, comparaciones, PRINT, STR$, VAL, DATA/READ, FOR y PROC/FN
  - Cadenas ($): buffers estaticos de STR_SIZE bytes (defecto 80) + pool temporal
      +, = <> < <= > >=, LEN, ASC, VAL, CHR$, STR$, STR$~, LEFT$, RIGHT$, MID$,
      INSTR, STRING$, $addr%, PRINT, DATA/READ, PROC/FN y LOCAL
  - Arrays 1D y 2D tipados: DIM a%(N), mat%(R,C), f(N), s$(N) + buffers DIM b% N
  - Control de flujo completo:
      IF/THEN/ELSE (en linea y bloque IF..ELSE..ENDIF),
      CASE..OF / WHEN v1,v2 / OTHERWISE / ENDCASE (enteros, floats y strings),
      FOR/NEXT (entero y float), REPEAT/UNTIL, WHILE/ENDWHILE,
      GOTO, GOSUB/RETURN, DEF PROC/ENDPROC, DEF FN (=expr), LOCAL
  - INSTALL "lib.bas" estatico con eliminacion de codigo muerto
  - Drivers MSX-DOS 2 via EXTBIO directo (GRX=150, SOUND=151, PPI=152, AGX=153, TTX=154)
  - Bloques inline [ OPT ... ] adaptados a z88dk-z80asm

Uso:
  python3 bbc2z80.py entrada.bas|entrada.bbc [-o salida.asm] [--fast-div] [--keep-all] [--net] [--ttx] [--str-size 80]
  python3 bbc2z80.py entrada.bbc --detokenize [-o salida.bas]
"""

from __future__ import annotations
import argparse
import math
import os
import re
from dataclasses import dataclass, field
from typing import Dict, List, Optional, Set, Tuple, Union

MSX_INKEY_TBL = [
    0x30, 0x31, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF,
    0x26, 0x03, 0x04, 0x05, 0x38, 0x08, 0xFF, 0x0A, 0x0B, 0x44, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF,
    0xFF, 0x2C, 0x1A, 0x29, 0x07, 0x1E, 0x09, 0x00, 0x0C, 0x46, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF,
    0x01, 0x02, 0x19, 0x27, 0x06, 0x2A, 0x24, 0x25, 0x0D, 0x45, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF,
    0x33, 0x16, 0x2D, 0x1B, 0x2E, 0x1F, 0x20, 0x11, 0x10, 0x3F, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF,
    0x32, 0x28, 0x18, 0x1C, 0x1D, 0x23, 0x21, 0x0F, 0x0E, 0x3D, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF,
    0x3B, 0x2F, 0x40, 0x2B, 0x17, 0x22, 0x12, 0x13, 0x14, 0x41, 0x42, 0x43, 0xFF, 0xFF, 0xFF, 0xFF,
    0x3A, 0x35, 0x36, 0x37, 0x39, 0xFF, 0xFF, 0xFF, 0x0C, 0x47, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF,
]


# Tabla exacta de tokens BBC BASIC (Z80) v5.0 extraida de main.asm (KEYWDS)
BBC_TOKENS: Dict[int, str] = {
    0x01: "CIRCLE",   0x02: "ELLIPSE",  0x03: "FILL",     0x04: "MOUSE",
    0x05: "ORIGIN",   0x06: "QUIT",     0x07: "RECTANGLE",0x08: "SWAP",
    0x09: "SYS",      0x0A: "TINT",     0x0B: "WAIT",     0x0C: "INSTALL",
    0x0E: "PUT",      0x0F: "BY",       0x10: "EXIT",
    0x80: "AND",      0x81: "DIV",      0x82: "EOR",      0x83: "MOD",
    0x84: "OR",       0x85: "ERROR",    0x86: "LINE",     0x87: "OFF",
    0x88: "STEP",     0x89: "SPC",      0x8A: "TAB(",     0x8B: "ELSE",
    0x8C: "THEN",     0x8E: "OPENIN",   0x8F: "PTR",      0x90: "PAGE",
    0x91: "TIME",     0x92: "LOMEM",    0x93: "HIMEM",    0x94: "ABS",
    0x95: "ACS",      0x96: "ADVAL",    0x97: "ASC",      0x98: "ASN",
    0x99: "ATN",      0x9A: "BGET",     0x9B: "COS",      0x9C: "COUNT",
    0x9D: "DEG",      0x9E: "ERL",      0x9F: "ERR",      0xA0: "EVAL",
    0xA1: "EXP",      0xA2: "EXT",      0xA3: "FALSE",    0xA4: "FN",
    0xA5: "GET",      0xA6: "INKEY",    0xA7: "INSTR(",   0xA8: "INT",
    0xA9: "LEN",      0xAA: "LN",       0xAB: "LOG",      0xAC: "NOT",
    0xAD: "OPENUP",   0xAE: "OPENOUT",  0xAF: "PI",       0xB0: "POINT(",
    0xB1: "POS",      0xB2: "RAD",      0xB3: "RND",      0xB4: "SGN",
    0xB5: "SIN",      0xB6: "SQR",      0xB7: "TAN",      0xB8: "TO",
    0xB9: "TRUE",     0xBA: "USR",      0xBB: "VAL",      0xBC: "VPOS",
    0xBD: "CHR$",     0xBE: "GET$",     0xBF: "INKEY$",   0xC0: "LEFT$(",
    0xC1: "MID$(",    0xC2: "RIGHT$(",  0xC3: "STR$",     0xC4: "STRING$(",
    0xC5: "EOF",      0xC6: "SUM",      0xC7: "WHILE",    0xC8: "CASE",
    0xC9: "WHEN",     0xCA: "OF",       0xCB: "ENDCASE",  0xCC: "OTHERWISE",
    0xCD: "ENDIF",    0xCE: "ENDWHILE", 0xCF: "PTR",      0xD0: "PAGE",
    0xD1: "TIME",     0xD2: "LOMEM",    0xD3: "HIMEM",    0xD4: "SOUND",
    0xD5: "BPUT",     0xD6: "CALL",     0xD7: "CHAIN",    0xD8: "CLEAR",
    0xD9: "CLOSE",    0xDA: "CLG",      0xDB: "CLS",      0xDC: "DATA",
    0xDD: "DEF",      0xDE: "DIM",      0xDF: "DRAW",     0xE0: "END",
    0xE1: "ENDPROC",  0xE2: "ENVELOPE", 0xE3: "FOR",      0xE4: "GOSUB",
    0xE5: "GOTO",     0xE6: "GCOL",     0xE7: "IF",       0xE8: "INPUT",
    0xE9: "LET",      0xEA: "LOCAL",    0xEB: "MODE",     0xEC: "MOVE",
    0xED: "NEXT",     0xEE: "ON",       0xEF: "VDU",      0xF0: "PLOT",
    0xF1: "PRINT",    0xF2: "PROC",     0xF3: "READ",     0xF4: "REM",
    0xF5: "REPEAT",   0xF6: "REPORT",   0xF7: "RESTORE",  0xF8: "RETURN",
    0xF9: "RUN",      0xFA: "STOP",     0xFB: "COLOUR",   0xFC: "TRACE",
    0xFD: "UNTIL",    0xFE: "WIDTH",    0xFF: "OSCLI",
}


def decode_tlino(b1: int, b2: int, b3: int) -> int:
    """Decodifica numero de linea empaquetado tras token TLINO (8Dh) de main.asm."""
    x = b1 ^ 0x54
    lo = (b2 & 0x3F) | ((x << 2) & 0xC0)
    hi = (b3 & 0x3F) | ((x << 4) & 0xC0)
    return lo | (hi << 8)


def is_tokenized_bbc(raw: bytes) -> bool:
    """Detecta de forma fiable si un bloque binario es un .BBC / .LIB tokenizado."""
    n = len(raw)
    if n == 0:
        return False
    if raw[0] == 0:
        return n <= 3
    pos = 0
    lines_seen = 0
    while pos < n:
        ln = raw[pos]
        if ln == 0:
            return lines_seen > 0
        if ln < 4 or pos + ln > n or raw[pos + ln - 1] != 0x0D:
            return False
        pos += ln
        lines_seen += 1
    return False


def detokenize_bbc(raw: bytes) -> str:
    """Convierte un programa o libreria BBC BASIC v5.0 (.BBC/.LIB) a texto ASCII."""
    out_lines: List[str] = []
    pos = 0
    n = len(raw)
    while pos < n:
        ln = raw[pos]
        if ln == 0:
            break
        if ln < 4 or pos + ln > n:
            raise ValueError(f"Archivo BBC tokenizado corrupto en offset 0x{pos:X}")
        lnum = raw[pos + 1] | (raw[pos + 2] << 8)
        payload = raw[pos + 3 : pos + ln - 1]
        pos += ln

        parts: List[str] = []
        in_quote = False
        raw_rest = False
        i = 0
        m = len(payload)
        while i < m:
            b = payload[i]
            i += 1
            if raw_rest:
                parts.append(chr(b))
                continue
            if in_quote:
                if b == 0x22:
                    in_quote = False
                parts.append(chr(b))
                continue
            if b == 0x22:
                in_quote = True
                parts.append('"')
                continue
            if b == 0x8D and i + 2 < m:
                target_ln = decode_tlino(payload[i], payload[i + 1], payload[i + 2])
                i += 3
                if parts and parts[-1] and parts[-1][-1].isalnum():
                    parts.append(" ")
                parts.append(str(target_ln))
                continue
            if b in BBC_TOKENS:
                kw = BBC_TOKENS[b]
                # Insertar espacio previo si viene pegado a identificador/numero (ej. 1TO -> 1 TO)
                if parts and parts[-1] and (parts[-1][-1].isalnum() or parts[-1][-1] in "%_") and kw[0].isalpha():
                    parts.append(" ")
                parts.append(kw)
                if b in (0xF4, 0xDC):  # REM o DATA: resto de linea literal
                    raw_rest = True
                    if i < m and payload[i] != 0x20:
                        parts.append(" ")
                elif kw[-1].isalnum() and kw not in ("PROC", "FN"):
                    # Si el siguiente byte es letra/digito/otro token/TLINO, separar con espacio
                    if i < m:
                        nb = payload[i]
                        if nb == 0x8D or nb in BBC_TOKENS or chr(nb).isalnum() or nb == ord("_"):
                            parts.append(" ")
                continue
            ch = chr(b)
            # Comando '*' al inicio de sentencia: resto de linea literal
            if ch == "*" and (not parts or "".join(parts).strip().endswith(":")):
                raw_rest = True
            parts.append(ch)
        out_lines.append(f"{lnum:5d} {''.join(parts)}")
    return "\n".join(out_lines) + ("\n" if out_lines else "")

FPP_UNARY_OPS = {
    "ABS": 16, "ACS": 17, "ASN": 18, "ATN": 19, "COS": 20, "DEG": 21,
    "EXP": 22, "INT": 23, "LN": 24, "LOG": 25, "RAD": 27, "SGN": 28,
    "SIN": 29, "SQR": 30, "TAN": 31,
}
FPP_BIN_OPS = {"*": 10, "+": 11, "-": 13, "^": 14, "/": 15}
FPP_CMP_OPS = {"<=": 5, "<>": 6, ">=": 7, "<": 8, "=": 9, ">": 12}


def z80_hex16(v: int) -> str:
    v &= 0xFFFF
    if v < 10:
        return str(v)
    s = f"{v:04X}h"
    return "0" + s if s[0] in "ABCDEF" else s


def z80_hex8(v: int) -> str:
    v &= 0xFF
    if v < 10:
        return str(v)
    s = f"{v:02X}h"
    return "0" + s if s[0] in "ABCDEF" else s


def s16(v: int) -> int:
    v &= 0xFFFF
    return v - 0x10000 if v >= 0x8000 else v


def var_type(name: str) -> str:
    if name.endswith("%"):
        return "INT"
    if name.endswith("$"):
        return "STR"
    return "FLT"


def safe_sym(name: str) -> str:
    return re.sub(r"[^A-Za-z0-9_]", "_", name.replace("%", "_i").replace("$", "_s"))


def encode_bbc_float(val: float) -> Tuple[int, int, int, int, int]:
    if val == 0.0:
        return (0, 0, 0, 0, 0)
    neg = val < 0.0
    m, e = math.frexp(abs(val))
    mant = int(round(m * (1 << 32)))
    if mant >= (1 << 32):
        mant >>= 1
        e += 1
    exp = e + 127
    if exp <= 0:
        return (0, 0, 0, 0, 0)
    if exp > 255:
        raise OverflowError(f"Constante float fuera de rango 40 bits: {val}")
    mant &= 0x7FFFFFFF
    if neg:
        mant |= 0x80000000
    return (mant & 0xFF, (mant >> 8) & 0xFF, (mant >> 16) & 0xFF, (mant >> 24) & 0xFF, exp & 0xFF)


def convert_bbc_asm_line(line: str) -> str:
    code = line
    cmt = ""
    if ";" in line:
        code, cmt = line.split(";", 1)
        cmt = ";" + cmt
    code = re.sub(r"&([0-9A-Fa-f]+)", lambda m: f"0{m.group(1).upper()}h", code)
    code = re.sub(r"(^|\s|:)\.([A-Za-z_][A-Za-z0-9_]*)\b", lambda m: f"{m.group(1)}INL_{m.group(2)}:", code)
    return (code.strip() + ("  " + cmt.strip() if cmt else "")).strip()


def resolve_inkey_const(n: int) -> Optional[Tuple[int, int]]:
    if n >= 0 or n < -216:
        return None
    if -128 <= n <= -1:
        code = MSX_INKEY_TBL[(~n) & 0xFF]
        if code == 0xFF:
            return None
    else:
        code = 0x7F - (n & 0xFF)
        if code < 0 or code >= 88:
            return None
    return (0xFBE5 + ((code >> 3) & 0x0F), 1 << (code & 0x07))


MULTI_OPS = {"<>", "<=", ">=", "<<", ">>"}
SINGLE_OPS = set("+-*/^=<>(),:?!;$~[]|#")
KEYWORDS = {
    "IF", "THEN", "ELSE", "ENDIF", "CASE", "OF", "WHEN", "OTHERWISE", "ENDCASE",
    "FOR", "TO", "STEP", "NEXT", "REPEAT", "UNTIL", "WHILE", "ENDWHILE",
    "GOTO", "GOSUB", "RETURN", "DEF", "PROC", "ENDPROC", "FN", "LOCAL",
    "DIM", "SYS", "SOUND", "ENVELOPE", "MODE", "CLS", "CLG", "OFF", "ON", "PRINT",
    "GCOL", "COLOUR", "COLOR", "ORIGIN", "VDU", "PLOT", "MOVE", "DRAW", "LINE",
    "CIRCLE", "ELLIPSE", "RECTANGLE", "FILL", "BY", "WAIT", "TAB", "POINT",
    "OPENIN", "OPENOUT", "OPENUP", "CLOSE", "BGET", "BPUT", "EOF", "EXT", "PTR", "GET$",
    "DATA", "READ", "RESTORE", "CALL", "END", "REM", "INSTALL",
    "AND", "OR", "EOR", "NOT", "DIV", "MOD", "TRUE", "FALSE", "OPT",
    "ABS", "SGN", "INT", "SQR", "SIN", "COS", "TAN", "ASN", "ACS", "ATN",
    "EXP", "LN", "LOG", "DEG", "RAD", "PI", "ADVAL", "INKEY",
    "LEN", "ASC", "VAL", "INSTR", "CHR$", "STR$", "LEFT$", "RIGHT$", "MID$", "STRING$",
}


@dataclass
class Tok:
    kind: str
    val: object


def tokenize_expr_line(src: str, line_no: int) -> List[Tok]:
    toks: List[Tok] = []
    i = 0
    n = len(src)
    while i < n:
        ch = src[i]
        if ch in " \t":
            i += 1
            continue
        if ch == '"':
            i += 1
            buf = []
            while i < n:
                if src[i] == '"':
                    if i + 1 < n and src[i + 1] == '"':
                        buf.append('"')
                        i += 2
                    else:
                        i += 1
                        break
                else:
                    buf.append(src[i])
                    i += 1
            toks.append(Tok("STR", "".join(buf)))
            continue
        if ch == "&":
            j = i + 1
            while j < n and src[j] in "0123456789ABCDEFabcdef":
                j += 1
            if j == i + 1:
                raise SyntaxError(f"Linea {line_no}: literal hexadecimal vacio")
            toks.append(Tok("NUM", int(src[i + 1 : j], 16)))
            i = j
            continue
        if ch == "%":
            j = i + 1
            while j < n and src[j] in "01":
                j += 1
            if j == i + 1:
                raise SyntaxError(f"Linea {line_no}: literal binario vacio")
            toks.append(Tok("NUM", int(src[i + 1 : j], 2)))
            i = j
            continue
        if ch.isdigit() or (ch == "." and i + 1 < n and src[i + 1].isdigit()):
            j = i
            is_flt = False
            while j < n and src[j].isdigit():
                j += 1
            if j < n and src[j] == ".":
                is_flt = True
                j += 1
                while j < n and src[j].isdigit():
                    j += 1
            if j < n and src[j] in "Ee":
                k = j + 1
                if k < n and src[k] in "+-":
                    k += 1
                if k < n and src[k].isdigit():
                    is_flt = True
                    j = k
                    while j < n and src[j].isdigit():
                        j += 1
            raw = src[i:j]
            toks.append(Tok("FLT", float(raw)) if is_flt else Tok("NUM", int(raw)))
            i = j
            continue
        if ch.isalpha() or ch == "_":
            j = i
            while j < n and (src[j].isalnum() or src[j] == "_"):
                j += 1
            word = src[i:j]
            up = word.upper()
            if up == "REM":
                toks.append(Tok("KW", "REM"))
                toks.append(Tok("STR", src[j:].strip()))
                return toks
            suf = ""
            if j < n and src[j] in "%$":
                suf = src[j]
                j += 1
            full_word = word + suf
            full_up = up + suf
            if full_up in KEYWORDS:
                toks.append(Tok("KW", full_up))
                i = j
                continue
            if up.startswith("PROC") and len(up) > 4:
                toks.append(Tok("KW", "PROC"))
                toks.append(Tok("ID", full_word[4:]))
                i = j
                continue
            if up.startswith("FN") and len(up) > 2:
                toks.append(Tok("KW", "FN"))
                toks.append(Tok("ID", full_word[2:]))
                i = j
                continue
            if not suf and up in KEYWORDS:
                toks.append(Tok("KW", up))
            else:
                toks.append(Tok("ID", full_word))
            i = j
            continue
        if i + 1 < n and src[i : i + 2] in MULTI_OPS:
            toks.append(Tok("OP", src[i : i + 2]))
            i += 2
            continue
        if ch in SINGLE_OPS:
            toks.append(Tok("OP", ch))
            i += 1
            continue
        raise SyntaxError(f"Linea {line_no}: caracter inesperado '{ch}'")
    return toks


class Expr:
    pass


@dataclass
class Num(Expr):
    val: int

@dataclass
class Flt(Expr):
    val: float

@dataclass
class StrLit(Expr):
    val: str

@dataclass
class Var(Expr):
    name: str

@dataclass
class ArrRef(Expr):
    name: str
    indices: List[Expr]

@dataclass
class Unary(Expr):
    op: str
    expr: Expr

@dataclass
class Bin(Expr):
    op: str
    left: Expr
    right: Expr

@dataclass
class CallFn(Expr):
    name: str
    args: List[Expr]

@dataclass
class Builtin(Expr):
    name: str
    args: List[Expr]
    hex_flag: bool = False


def fold_expr(e: Expr) -> Expr:
    if isinstance(e, Unary):
        inner = fold_expr(e.expr)
        if isinstance(inner, Num):
            v = s16(inner.val)
            if e.op == "-": return Num(s16(-v))
            if e.op == "NOT": return Num(s16(~v))
        if isinstance(inner, Flt) and e.op == "-":
            return Flt(-inner.val)
        return Unary(e.op, inner)
    if isinstance(e, Bin):
        l = fold_expr(e.left)
        r = fold_expr(e.right)
        op = e.op
        if isinstance(l, StrLit) and isinstance(r, StrLit):
            if op == "+": return StrLit(l.val + r.val)
            if op == "=": return Num(-1 if l.val == r.val else 0)
            if op == "<>": return Num(-1 if l.val != r.val else 0)
            if op == "<": return Num(-1 if l.val < r.val else 0)
            if op == "<=": return Num(-1 if l.val <= r.val else 0)
            if op == ">": return Num(-1 if l.val > r.val else 0)
            if op == ">=": return Num(-1 if l.val >= r.val else 0)
        if isinstance(l, Num) and isinstance(r, Num):
            a, b = s16(l.val), s16(r.val)
            if op == "+": return Num(s16(a + b))
            if op == "-": return Num(s16(a - b))
            if op == "*": return Num(s16(a * b))
            if op == "/": return Flt(float(a) / float(b)) if b != 0 else Flt(0.0)
            if op == "^": return Flt(float(a) ** float(b))
            if op == "DIV": return Num(0 if b == 0 else s16(int(a / b)))
            if op == "MOD":
                if b == 0: return Num(0)
                q = int(a / b)
                return Num(s16(a - q * b))
            if op == "<<": return Num(s16(a << (b & 15)))
            if op == ">>": return Num(s16(a >> (b & 15)))
            if op == "AND": return Num(s16(a & b))
            if op == "OR": return Num(s16(a | b))
            if op == "EOR": return Num(s16(a ^ b))
            if op == "=": return Num(-1 if a == b else 0)
            if op == "<>": return Num(-1 if a != b else 0)
            if op == "<": return Num(-1 if a < b else 0)
            if op == "<=": return Num(-1 if a <= b else 0)
            if op == ">": return Num(-1 if a > b else 0)
            if op == ">=": return Num(-1 if a >= b else 0)
        if isinstance(l, (Num, Flt)) and isinstance(r, (Num, Flt)) and (isinstance(l, Flt) or isinstance(r, Flt)):
            a, b = float(l.val), float(r.val)
            if op == "+": return Flt(a + b)
            if op == "-": return Flt(a - b)
            if op == "*": return Flt(a * b)
            if op == "/": return Flt(a / b) if b != 0.0 else Flt(0.0)
            if op == "^": return Flt(a ** b)
            if op == "=": return Num(-1 if a == b else 0)
            if op == "<>": return Num(-1 if a != b else 0)
            if op == "<": return Num(-1 if a < b else 0)
            if op == "<=": return Num(-1 if a <= b else 0)
            if op == ">": return Num(-1 if a > b else 0)
            if op == ">=": return Num(-1 if a >= b else 0)
        return Bin(op, l, r)
    if isinstance(e, Builtin):
        fargs = [fold_expr(a) for a in e.args]
        if len(fargs) == 1:
            a0 = fargs[0]
            if isinstance(a0, Num):
                v = s16(a0.val)
                if e.name == "ABS": return Num(s16(abs(v)))
                if e.name == "SGN": return Num(0 if v == 0 else (1 if v > 0 else -1))
                if e.name == "INT": return Num(v)
            if isinstance(a0, Flt):
                if e.name == "ABS": return Flt(abs(a0.val))
                if e.name == "SGN": return Num(0 if a0.val == 0.0 else (1 if a0.val > 0.0 else -1))
                if e.name == "INT": return Num(s16(math.floor(a0.val)))
            if isinstance(a0, StrLit):
                if e.name == "LEN": return Num(len(a0.val))
                if e.name == "ASC": return Num(ord(a0.val[0]) if a0.val else 0)
        return Builtin(e.name, fargs, e.hex_flag)
    if isinstance(e, CallFn):
        return CallFn(e.name, [fold_expr(a) for a in e.args])
    if isinstance(e, ArrRef):
        return ArrRef(e.name, [fold_expr(a) for a in e.indices])
    return e


UNARY_BUILTINS = {
    "ABS", "SGN", "INT", "SQR", "SIN", "COS", "TAN", "ASN", "ACS", "ATN",
    "EXP", "LN", "LOG", "DEG", "RAD", "ADVAL", "INKEY", "LEN", "ASC", "VAL", "CHR$",
    "OPENIN", "OPENOUT", "OPENUP",
}
MULTI_BUILTINS = {"LEFT$", "RIGHT$", "MID$", "INSTR", "STRING$", "POINT"}


class Parser:
    def __init__(self, toks: List[Tok], line_no: int):
        self.toks = toks
        self.pos = 0
        self.line_no = line_no

    def peek(self, off: int = 0) -> Optional[Tok]:
        i = self.pos + off
        return self.toks[i] if 0 <= i < len(self.toks) else None

    def eat(self, kind: Optional[str] = None, val: Optional[object] = None) -> Tok:
        t = self.peek()
        if t is None:
            raise SyntaxError(f"Linea {self.line_no}: fin inesperado (se esperaba {kind} {val})")
        if kind and t.kind != kind:
            raise SyntaxError(f"Linea {self.line_no}: se esperaba {kind}, se encontro {t}")
        if val is not None and t.val != val:
            raise SyntaxError(f"Linea {self.line_no}: se esperaba '{val}', se encontro '{t.val}'")
        self.pos += 1
        return t

    def match(self, kind: str, val: Optional[object] = None) -> bool:
        t = self.peek()
        if t and t.kind == kind and (val is None or t.val == val):
            self.pos += 1
            return True
        return False

    def parse_expr(self) -> Expr:
        return fold_expr(self.parse_or())

    def parse_or(self) -> Expr:
        e = self.parse_and()
        while True:
            t = self.peek()
            if t and t.kind == "KW" and t.val in ("OR", "EOR"):
                self.pos += 1
                e = Bin(t.val, e, self.parse_and())
            else:
                return e

    def parse_and(self) -> Expr:
        e = self.parse_cmp()
        while self.match("KW", "AND"):
            e = Bin("AND", e, self.parse_cmp())
        return e

    def parse_cmp(self) -> Expr:
        e = self.parse_add()
        t = self.peek()
        if t and t.kind == "OP" and t.val in ("=", "<>", "<", "<=", ">", ">="):
            self.pos += 1
            e = Bin(t.val, e, self.parse_add())
        return e

    def parse_add(self) -> Expr:
        e = self.parse_mul()
        while True:
            t = self.peek()
            if t and t.kind == "OP" and t.val in ("+", "-"):
                self.pos += 1
                e = Bin(t.val, e, self.parse_mul())
            else:
                return e

    def parse_mul(self) -> Expr:
        e = self.parse_pow()
        while True:
            t = self.peek()
            if t and ((t.kind == "OP" and t.val in ("*", "/", "<<", ">>")) or (t.kind == "KW" and t.val in ("DIV", "MOD"))):
                self.pos += 1
                e = Bin(t.val, e, self.parse_pow())
            else:
                return e

    def parse_pow(self) -> Expr:
        e = self.parse_unary()
        if self.match("OP", "^"):
            e = Bin("^", e, self.parse_pow())
        return e

    def parse_unary(self) -> Expr:
        t = self.peek()
        if t and t.kind == "OP" and t.val == "-":
            self.pos += 1
            return Unary("-", self.parse_unary())
        if t and t.kind == "OP" and t.val == "+":
            self.pos += 1
            return self.parse_unary()
        if t and t.kind == "KW" and t.val == "NOT":
            self.pos += 1
            return Unary("NOT", self.parse_unary())
        if t and t.kind == "OP" and t.val in ("?", "!", "$"):
            self.pos += 1
            return Unary(t.val, self.parse_unary())
        return self.parse_indir()

    def parse_indir(self) -> Expr:
        e = self.parse_primary()
        while True:
            t = self.peek()
            if t and t.kind == "OP" and t.val in ("?", "!"):
                self.pos += 1
                e = Bin(t.val, e, self.parse_primary())
            else:
                return e

    def parse_primary(self) -> Expr:
        t = self.peek()
        if t is None:
            raise SyntaxError(f"Linea {self.line_no}: se esperaba expresion")
        if t.kind == "NUM":
            self.pos += 1
            return Num(s16(int(t.val)))
        if t.kind == "FLT":
            self.pos += 1
            return Flt(float(t.val))
        if t.kind == "STR":
            self.pos += 1
            return StrLit(str(t.val))
        if t.kind == "KW" and t.val == "TRUE":
            self.pos += 1
            return Num(-1)
        if t.kind == "KW" and t.val == "FALSE":
            self.pos += 1
            return Num(0)
        if t.kind == "KW" and t.val == "PI":
            self.pos += 1
            return Builtin("PI", [])
        if t.kind == "KW" and t.val == "MODE":
            self.pos += 1
            return Builtin("MODE", [])
        if t.kind == "KW" and t.val == "STR$":
            self.pos += 1
            hx = self.match("OP", "~")
            if self.match("OP", "("):
                if not hx and self.match("OP", "~"):
                    hx = True
                arg = self.parse_expr()
                self.eat("OP", ")")
            else:
                arg = self.parse_unary()
            return Builtin("STR$", [arg], hex_flag=hx)
        if t.kind == "KW" and t.val in UNARY_BUILTINS:
            bname = str(t.val)
            self.pos += 1
            if self.match("OP", "("):
                arg = self.parse_expr()
                self.eat("OP", ")")
            else:
                arg = self.parse_unary()
            return Builtin(bname, [arg])
        if t.kind == "KW" and t.val in MULTI_BUILTINS:
            bname = str(t.val)
            self.pos += 1
            self.eat("OP", "(")
            args: List[Expr] = []
            while True:
                args.append(self.parse_expr())
                if not self.match("OP", ","):
                    break
            self.eat("OP", ")")
            return Builtin(bname, args)
        if t.kind == "KW" and t.val in ("BGET", "EOF", "EXT", "PTR", "GET$"):
            bname = str(t.val)
            self.pos += 1
            self.eat("OP", "#")
            ch_e = self.parse_primary()
            return Builtin(bname + "#", [ch_e])
        if t.kind == "KW" and t.val == "FN":
            self.pos += 1
            fn_name = str(self.eat("ID").val)
            args = []
            if self.match("OP", "("):
                if not self.match("OP", ")"):
                    while True:
                        args.append(self.parse_expr())
                        if not self.match("OP", ","):
                            break
                    self.eat("OP", ")")
            return CallFn(fn_name, args)
        if t.kind == "ID":
            name = str(t.val)
            self.pos += 1
            if self.match("OP", "("):
                indices: List[Expr] = []
                while True:
                    indices.append(self.parse_expr())
                    if not self.match("OP", ","):
                        break
                self.eat("OP", ")")
                return ArrRef(name, indices)
            return Var(name)
        if t.kind == "OP" and t.val == "(":
            self.pos += 1
            e = self.parse_expr()
            self.eat("OP", ")")
            return e
        raise SyntaxError(f"Linea {self.line_no}: token inesperado en expresion: {t}")


@dataclass
class ProcInfo:
    name: str
    is_fn: bool
    ret_type: str
    params: List[str]
    param_returns: List[bool] = field(default_factory=list)
    locals: List[Tuple[str, str]] = field(default_factory=list)
    called: bool = False


@dataclass
class ArrayInfo:
    name: str
    typ: str
    dims: List[int]
    sym: str


@dataclass
class CaseCtx:
    typ: str
    var_sym: str
    lbl_end: str
    next_when_lbl: Optional[str] = None
    in_branch: bool = False


@dataclass
class IfBlockCtx:
    lbl_else: str
    lbl_end: str
    has_else: bool = False


class BBCCompiler:
    def __init__(self, fast_div: bool = False, keep_all: bool = False, str_size: int = 80, force_net: bool = False, force_ttx: bool = False):
        self.fast_div = fast_div
        self.keep_all = keep_all
        self.str_size = str_size
        self.force_net = force_net
        self.force_ttx = force_ttx

        self.out: List[str] = []
        self.int_vars: Set[str] = set()
        self.flt_vars: Set[str] = set()
        self.str_vars: Set[str] = set()
        self.dims: Dict[str, int] = {}
        self.arrays: Dict[str, ArrayInfo] = {}
        self.strings: Dict[str, str] = {}
        self.floats: Dict[Tuple[int, int, int, int, int], str] = {}
        self.str_counter = 0
        self.flt_counter = 0
        self.lbl_counter = 0

        self.for_stack: List[tuple] = []
        self.rep_stack: List[str] = []
        self.whl_stack: List[Tuple[str, str]] = []
        self.case_stack: List[CaseCtx] = []
        self.if_stack: List[IfBlockCtx] = []
        self.cur_proc: Optional[ProcInfo] = None

        self.lines: List[Tuple[int, str]] = []
        self.procs: Dict[str, ProcInfo] = {}
        self.data_entries: List[Tuple[int, List[Tuple[str, object]]]] = []
        self.restore_targets: Set[int] = set()
        self.line_targets: Set[int] = set()

        self.req_grx = False
        self.need_grx_rt = False
        self.req_sound = False
        self.req_ppi = False
        self.req_agx = False
        self.req_ttx = force_ttx
        self.req_str = False
        self.req_float = False
        self.req_io = force_net
        self.req_net = force_net
        self.req_gets_file = False
        self.in_asm = False

    def new_lbl(self, prefix: str = "L") -> str:
        self.lbl_counter += 1
        return f"_{prefix}_{self.lbl_counter}"

    def add_str(self, s: str) -> str:
        if s not in self.strings:
            self.str_counter += 1
            self.strings[s] = f"STR_{self.str_counter}"
        return self.strings[s]

    def add_flt(self, val: float) -> str:
        self.req_float = True
        key = encode_bbc_float(val)
        if key not in self.floats:
            self.flt_counter += 1
            self.floats[key] = f"FLT_{self.flt_counter}"
        return self.floats[key]

    def var_sym(self, name: str) -> str:
        t = var_type(name)
        if t == "INT":
            self.int_vars.add(name)
            return f"V_{safe_sym(name)}"
        if t == "STR":
            self.req_str = True
            self.str_vars.add(name)
            return f"S_{safe_sym(name)}"
        self.req_float = True
        self.flt_vars.add(name)
        return f"F_{safe_sym(name)}"

    def emit(self, line: str) -> None:
        self.out.append(line)

    def infer_type(self, e: Expr) -> str:
        if isinstance(e, Num): return "INT"
        if isinstance(e, Flt): self.req_float = True; return "FLT"
        if isinstance(e, StrLit): return "STR"
        if isinstance(e, Var): return var_type(e.name)
        if isinstance(e, ArrRef): return var_type(e.name)
        if isinstance(e, Unary):
            if e.op == "$": self.req_str = True; return "STR"
            if e.op in ("?", "!", "NOT"): return "INT"
            return self.infer_type(e.expr)
        if isinstance(e, CallFn): return var_type(e.name)
        if isinstance(e, Builtin):
            if e.name == "GET$#":
                self.req_io = True; self.req_str = True; self.req_gets_file = True
                return "STR"
            if e.name in ("CHR$", "STR$", "LEFT$", "RIGHT$", "MID$", "STRING$"):
                self.req_str = True; return "STR"
            if e.name in ("OPENIN", "OPENOUT", "OPENUP", "BGET#", "EOF#", "EXT#", "PTR#"):
                self.req_io = True
                return "INT"
            if e.name == "POINT":
                self.req_grx = True
                return "INT"
            if e.name in ("LEN", "ASC", "INSTR", "INT", "SGN", "ADVAL", "INKEY", "MODE"):
                return "INT"
            if e.name == "VAL":
                return "FLT" if self.req_float else "INT"
            if e.name == "ABS":
                return self.infer_type(e.args[0])
            self.req_float = True
            return "FLT"
        if isinstance(e, Bin):
            op = e.op
            if op in ("?", "!", "DIV", "MOD", "<<", ">>", "AND", "OR", "EOR", "=", "<>", "<", "<=", ">", ">="):
                return "INT"
            lt = self.infer_type(e.left)
            rt = self.infer_type(e.right)
            if op == "+" and (lt == "STR" or rt == "STR"):
                self.req_str = True; return "STR"
            if op in ("/", "^") or lt == "FLT" or rt == "FLT":
                self.req_float = True; return "FLT"
            return "INT"
        return "INT"

    def load_source(self, path: str, visited: Optional[Set[str]] = None) -> List[Tuple[int, str]]:
        if visited is None:
            visited = set()
        abspath = os.path.abspath(path)
        if abspath in visited:
            return []
        visited.add(abspath)
        base_dir = os.path.dirname(abspath)

        with open(abspath, "rb") as f:
            raw = f.read()
        if is_tokenized_bbc(raw):
            text = detokenize_bbc(raw)
        else:
            text = raw.decode("latin-1")
        main_lines: List[Tuple[int, str]] = []
        installed_lines: List[Tuple[int, str]] = []
        auto_ln = 90000

        for raw_line in text.splitlines():
            s = raw_line.strip()
            if not s:
                continue
            m = re.match(r"^(\d+)\s*(.*)$", s)
            if m:
                ln = int(m.group(1))
                body = m.group(2)
            else:
                ln = auto_ln
                auto_ln += 10
                body = s
            mi = re.match(r'^\s*INSTALL\s*"([^"]+)"\s*$', body, re.IGNORECASE)
            if mi:
                inc_name = mi.group(1)
                inc_path = os.path.join(base_dir, inc_name)
                if not os.path.exists(inc_path):
                    raise FileNotFoundError(f"INSTALL no encontrado: {inc_path}")
                installed_lines.extend(self.load_source(inc_path, visited))
                main_lines.append((ln, f'REM INSTALL "{inc_name}" (incluida estaticamente)'))
            else:
                main_lines.append((ln, body))
        return main_lines + installed_lines

    def prescan(self) -> None:
        const_aliases: Dict[str, int] = {}
        for ln, body in self.lines:
            up_strip = body.strip()
            if up_strip.startswith("[") or self.in_asm:
                if "[" in up_strip: self.in_asm = True
                if "]" in up_strip: self.in_asm = False
                continue
            try:
                toks = tokenize_expr_line(body, ln)
            except SyntaxError:
                continue
            if not toks:
                continue
            if toks[0].kind == "KW" and toks[0].val == "DATA":
                items: List[Tuple[str, object]] = []
                p = Parser(toks[1:], ln)
                while p.peek() is not None:
                    t = p.peek()
                    if t.kind == "STR":
                        p.pos += 1
                        items.append(("STR", str(t.val)))
                    else:
                        e = p.parse_expr()
                        if isinstance(e, Num):
                            items.append(("INT", s16(e.val)))
                        elif isinstance(e, Flt):
                            self.req_float = True
                            items.append(("FLT", float(e.val)))
                        else:
                            raise SyntaxError(f"Linea {ln}: DATA debe contener constantes")
                    p.match("OP", ",")
                self.data_entries.append((ln, items))
                continue
            if toks[0].kind == "KW" and toks[0].val == "DEF":
                if len(toks) >= 3 and toks[1].kind == "KW" and toks[1].val in ("PROC", "FN"):
                    is_fn = toks[1].val == "FN"
                    pname = str(toks[2].val)
                    key = ("FN:" if is_fn else "PROC:") + pname
                    params: List[str] = []
                    param_rets: List[bool] = []
                    i = 3
                    if i < len(toks) and toks[i].kind == "OP" and toks[i].val == "(":
                        i += 1
                        next_ret = False
                        while i < len(toks) and not (toks[i].kind == "OP" and toks[i].val == ")"):
                            if toks[i].kind == "KW" and toks[i].val == "RETURN":
                                next_ret = True
                            elif toks[i].kind == "ID":
                                params.append(str(toks[i].val))
                                param_rets.append(next_ret)
                                next_ret = False
                            elif toks[i].kind == "OP" and toks[i].val == ",":
                                next_ret = False
                            i += 1
                    self.procs[key] = ProcInfo(pname, is_fn, var_type(pname) if is_fn else "", params, param_rets, called=self.keep_all)
            if any(t.kind == "KW" and t.val == "DIM" for t in toks):
                self._prescan_dim(toks, ln)
            for idx in range(len(toks) - 2):
                if toks[idx].kind == "ID" and toks[idx + 1].kind == "OP" and toks[idx + 1].val == "=" and toks[idx + 2].kind == "NUM":
                    const_aliases[str(toks[idx].val)] = int(toks[idx + 2].val)
            for idx, tk in enumerate(toks):
                if tk.kind == "KW" and tk.val in ("GOTO", "GOSUB") and idx + 1 < len(toks) and toks[idx + 1].kind == "NUM":
                    self.line_targets.add(int(toks[idx + 1].val))
                if tk.kind == "KW" and tk.val == "RESTORE" and idx + 1 < len(toks) and toks[idx + 1].kind == "NUM":
                    self.restore_targets.add(int(toks[idx + 1].val))
                if tk.kind == "KW" and tk.val in (
                    "CLG", "GCOL", "COLOUR", "COLOR", "ORIGIN", "PLOT", "MOVE",
                    "DRAW", "LINE", "CIRCLE", "ELLIPSE", "RECTANGLE", "FILL", "POINT"
                ):
                    self.req_grx = True
                    self.need_grx_rt = True
                if tk.kind == "KW" and tk.val in ("VDU", "TAB"):
                    self.need_grx_rt = True
                if tk.kind == "KW" and tk.val == "MODE":
                    # Distinguir MODE &87/&88 (TTX.LIB), MODE 0/1 (universal), y otros MODE (GRX.LIB)
                    if idx + 1 < len(toks) and toks[idx + 1].kind == "NUM":
                        mv = int(toks[idx + 1].val) & 0xFF
                        if mv in (0x87, 0x88):
                            self.req_ttx = True
                        elif mv not in (0, 1):
                            self.req_grx = True
                    elif idx + 1 < len(toks) and toks[idx + 1].kind == "ID":
                        mv = const_aliases.get(str(toks[idx + 1].val))
                        if mv in (0x87, 0x88):
                            self.req_ttx = True
                        elif mv is not None and mv not in (0, 1):
                            self.req_grx = True
                if tk.kind == "KW" and tk.val in ("SOUND", "ENVELOPE"): self.req_sound = True
                if tk.kind == "KW" and tk.val == "ADVAL": self.req_ppi = True
                if tk.kind == "KW" and tk.val in ("OPENIN", "OPENOUT", "OPENUP", "CLOSE", "BGET", "BPUT", "EOF", "EXT", "PTR"):
                    self.req_io = True
                if tk.kind == "KW" and tk.val == "GET$":
                    self.req_io = True; self.req_str = True; self.req_gets_file = True
                if tk.kind == "STR":
                    up_s = str(tk.val).upper()
                    if "TCP:" in up_s or "UDP:" in up_s:
                        self.req_net = True
                        self.req_io = True
                if tk.kind == "KW" and tk.val == "SYS" and idx + 1 < len(toks):
                    did = int(toks[idx + 1].val) if toks[idx + 1].kind == "NUM" else (const_aliases.get(str(toks[idx + 1].val)) if toks[idx + 1].kind == "ID" else None)
                    if did == 150: self.req_grx = True
                    elif did == 151: self.req_sound = True
                    elif did == 152: self.req_ppi = True
                    elif did == 153: self.req_agx = True
                    elif did == 154: self.req_ttx = True
                if tk.kind == "FLT" or (tk.kind == "OP" and tk.val in ("/", "^")):
                    self.req_float = True
                if tk.kind == "KW" and tk.val in ("PI", "SQR", "SIN", "COS", "TAN", "ASN", "ACS", "ATN", "EXP", "LN", "LOG", "DEG", "RAD"):
                    self.req_float = True
                if tk.kind == "KW" and tk.val in ("CHR$", "STR$", "LEFT$", "RIGHT$", "MID$", "STRING$", "LEN", "INSTR"):
                    self.req_str = True
                if tk.kind == "OP" and tk.val == "$":
                    self.req_str = True
                if tk.kind == "ID":
                    is_pfn = idx > 0 and toks[idx - 1].kind == "KW" and toks[idx - 1].val in ("PROC", "FN")
                    if not is_pfn:
                        vt = var_type(str(tk.val))
                        if vt == "STR": self.req_str = True
                        elif vt == "FLT": self.req_float = True
        self.in_asm = False

        # Dead-code elimination
        proc_refs: Dict[str, Set[str]] = {k: set() for k in self.procs}
        root_calls: Set[str] = set()
        cur_p: Optional[str] = None
        for ln, body in self.lines:
            try:
                toks = tokenize_expr_line(body, ln)
            except SyntaxError:
                continue
            if not toks:
                continue
            if toks[0].kind == "KW" and toks[0].val == "DEF" and len(toks) >= 3:
                cur_p = ("FN:" if toks[1].val == "FN" else "PROC:") + str(toks[2].val)
                start_idx = 3
            else:
                start_idx = 0
            for idx in range(start_idx, len(toks) - 1):
                if toks[idx].kind == "KW" and toks[idx].val in ("PROC", "FN") and toks[idx + 1].kind == "ID":
                    target = ("FN:" if toks[idx].val == "FN" else "PROC:") + str(toks[idx + 1].val)
                    if cur_p is None: root_calls.add(target)
                    else: proc_refs[cur_p].add(target)
            if any(t.kind == "KW" and t.val == "ENDPROC" for t in toks):
                cur_p = None
            if cur_p and cur_p.startswith("FN:") and any(t.kind == "OP" and t.val == "=" for t in toks[start_idx:]):
                if (start_idx == 0 and toks[0].kind == "OP" and toks[0].val == "=") or start_idx == 3:
                    cur_p = None

        work = list(root_calls)
        while work:
            k = work.pop()
            if k in self.procs and not self.procs[k].called:
                self.procs[k].called = True
                work.extend(proc_refs.get(k, ()))

    def _prescan_dim(self, toks: List[Tok], ln: int) -> None:
        i = 0
        while i < len(toks):
            if toks[i].kind == "KW" and toks[i].val == "DIM":
                p = Parser(toks[i + 1 :], ln)
                while p.peek() is not None and not (p.peek().kind == "OP" and p.peek().val == ":"):
                    if p.peek().kind != "ID":
                        break
                    name = str(p.eat("ID").val)
                    if p.match("OP", "("):
                        dims: List[int] = []
                        while True:
                            e = p.parse_expr()
                            if not isinstance(e, Num):
                                raise SyntaxError(f"Linea {ln}: dimension de array debe ser constante")
                            dims.append(e.val)
                            if not p.match("OP", ","):
                                break
                        p.eat("OP", ")")
                        if len(dims) > 2:
                            raise SyntaxError(f"Linea {ln}: arrays de mas de 2 dimensiones no soportados")
                        t = var_type(name)
                        if t == "STR": self.req_str = True
                        if t == "FLT": self.req_float = True
                        self.arrays[name] = ArrayInfo(name, t, dims, f"ARR_{safe_sym(name)}")
                    else:
                        p.parse_expr()
                    if not p.match("OP", ","):
                        break
                return
            i += 1

    def gen_array_addr(self, name: str, indices: List[Expr], ln: int = 0) -> ArrayInfo:
        if name not in self.arrays:
            raise NameError(f"Linea {ln}: array '{name}' no declarado con DIM")
        ai = self.arrays[name]
        if len(indices) != len(ai.dims):
            raise ValueError(f"Linea {ln}: array '{name}' espera {len(ai.dims)} indices, recibio {len(indices)}")
        if len(indices) == 1:
            self.gen_expr_as(indices[0], "INT")
        else:
            stride = ai.dims[1] + 1
            self.gen_expr_as(indices[0], "INT")
            self._emit_mul_hl_const(stride)
            self.emit("    PUSH    HL")
            self.gen_expr_as(indices[1], "INT")
            self.emit("    POP     DE\n    ADD     HL, DE")
        elem_sz = 2 if ai.typ == "INT" else (5 if ai.typ == "FLT" else self.str_size)
        self._emit_mul_hl_const(elem_sz)
        self.emit(f"    LD      DE, {ai.sym}\n    ADD     HL, DE")
        return ai

    def _emit_mul_hl_const(self, k: int) -> None:
        if k == 1: return
        if k == 2: self.emit("    ADD     HL, HL"); return
        if k == 4: self.emit("    ADD     HL, HL\n    ADD     HL, HL"); return
        if k == 5: self.emit("    LD      D, H\n    LD      E, L\n    ADD     HL, HL\n    ADD     HL, HL\n    ADD     HL, DE"); return
        if k == 8: self.emit("    ADD     HL, HL\n    ADD     HL, HL\n    ADD     HL, HL"); return
        self.emit(f"    LD      DE, {z80_hex16(k)}\n    CALL    RT_MUL16")

    def gen_expr_as(self, e: Expr, target: str) -> None:
        e = fold_expr(e)
        if isinstance(e, Builtin) and e.name == "VAL":
            self.req_str = True
            self.gen_expr_as(e.args[0], "STR")
            if target == "FLT":
                self.req_float = True
                self.emit("    CALL    RT_FP_VAL")
            else:
                self.emit("    CALL    RT_STR_VAL_INT")
            return
        src = self.infer_type(e)
        if src == target:
            if target == "STR": self._gen_str_expr(e)
            elif target == "FLT": self._gen_flt_expr(e)
            else: self._gen_int_expr(e)
            return
        if src == "INT" and target == "FLT":
            self.req_float = True
            self._gen_int_expr(e)
            self.emit("    CALL    RT_INT_TO_FP")
            return
        if src == "FLT" and target == "INT":
            self._gen_flt_expr(e)
            self.emit("    CALL    RT_FP_TO_INT")
            return
        raise TypeError(f"Conversion incompatible: {src} -> {target} en {e}")

    def _gen_str_expr(self, e: Expr) -> None:
        if isinstance(e, StrLit):
            self.emit(f"    LD      HL, {self.add_str(e.val)}")
            return
        self.req_str = True
        if isinstance(e, Var):
            self.emit(f"    LD      HL, {self.var_sym(e.name)}")
            return
        if isinstance(e, ArrRef):
            self.gen_array_addr(e.name, e.indices)
            return
        if isinstance(e, Unary) and e.op == "$":
            self.gen_expr_as(e.expr, "INT")
            self.emit("    CALL    RT_STR_FROM_CR")
            return
        if isinstance(e, Bin) and e.op == "+":
            self._gen_str_expr(e.left)
            self.emit("    PUSH    HL")
            self._gen_str_expr(e.right)
            self.emit("    POP     DE\n    CALL    RT_STR_CAT")
            return
        if isinstance(e, CallFn):
            self._gen_call_fn(e)
            return
        if isinstance(e, Builtin):
            if e.name == "GET$#":
                self.req_io = True; self.req_str = True; self.req_gets_file = True
                self.gen_expr_as(e.args[0], "INT")
                self.emit("    CALL    RT_GETS_FILE")
                return
            if e.name == "CHR$":
                self.gen_expr_as(e.args[0], "INT")
                self.emit("    CALL    RT_STR_CHR")
                return
            if e.name == "STR$":
                at = self.infer_type(e.args[0])
                if e.hex_flag:
                    self.gen_expr_as(e.args[0], "INT")
                    self.emit("    CALL    RT_STR_HEX")
                elif at == "FLT":
                    self.gen_expr_as(e.args[0], "FLT")
                    self.emit("    CALL    RT_FP_TO_BUF\n    CALL    RT_STR_DUP")
                else:
                    self.gen_expr_as(e.args[0], "INT")
                    self.emit("    CALL    RT_STR_INT")
                return
            if e.name == "LEFT$":
                self._gen_str_expr(e.args[0])
                self.emit("    PUSH    HL")
                if len(e.args) >= 2: self.gen_expr_as(e.args[1], "INT")
                else: self.emit("    CALL    RT_STR_LEN\n    DEC     HL")
                self.emit("    POP     DE\n    CALL    RT_STR_LEFT")
                return
            if e.name == "RIGHT$":
                self._gen_str_expr(e.args[0])
                self.emit("    PUSH    HL")
                if len(e.args) >= 2: self.gen_expr_as(e.args[1], "INT")
                else: self.emit("    LD      HL, 1")
                self.emit("    POP     DE\n    CALL    RT_STR_RIGHT")
                return
            if e.name == "MID$":
                self._gen_str_expr(e.args[0])
                self.emit("    PUSH    HL")
                self.gen_expr_as(e.args[1], "INT")
                self.emit("    PUSH    HL")
                if len(e.args) >= 3: self.gen_expr_as(e.args[2], "INT")
                else: self.emit(f"    LD      HL, {self.str_size}")
                self.emit("    POP     BC\n    POP     DE\n    CALL    RT_STR_MID")
                return
            if e.name == "STRING$":
                self._gen_str_expr(e.args[1])
                self.emit("    PUSH    HL")
                self.gen_expr_as(e.args[0], "INT")
                self.emit("    POP     DE\n    CALL    RT_STR_REP")
                return
        raise TypeError(f"Expresion string no soportada: {e}")

    def _gen_flt_expr(self, e: Expr) -> None:
        self.req_float = True
        if isinstance(e, Flt):
            self.emit(f"    LD      IX, {self.add_flt(e.val)}\n    CALL    RT_FP_LOAD")
            return
        if isinstance(e, Num):
            self.emit(f"    LD      IX, {self.add_flt(float(s16(e.val)))}\n    CALL    RT_FP_LOAD")
            return
        if isinstance(e, Var):
            self.emit(f"    LD      IX, {self.var_sym(e.name)}\n    CALL    RT_FP_LOAD")
            return
        if isinstance(e, ArrRef):
            self.gen_array_addr(e.name, e.indices)
            self.emit("    PUSH    HL\n    POP     IX\n    CALL    RT_FP_LOAD")
            return
        if isinstance(e, Unary) and e.op == "-":
            self.gen_expr_as(e.expr, "FLT")
            self.emit("    CALL    RT_FP_NEG")
            return
        if isinstance(e, CallFn):
            self._gen_call_fn(e)
            return
        if isinstance(e, Builtin):
            if e.name == "PI":
                self.emit("    LD      A, 35\n    CALL    FPP")
                return
            if e.name in FPP_UNARY_OPS:
                self.gen_expr_as(e.args[0], "FLT")
                self.emit(f"    LD      A, {FPP_UNARY_OPS[e.name]}\n    CALL    FPP")
                return
        if isinstance(e, Bin) and e.op in FPP_BIN_OPS:
            self.gen_expr_as(e.left, "FLT")
            self.emit("    CALL    RT_FP_PUSH")
            self.gen_expr_as(e.right, "FLT")
            self.emit(f"    LD      A, {FPP_BIN_OPS[e.op]}\n    CALL    RT_FP_BIN")
            return
        raise TypeError(f"Expresion flotante no soportada: {e}")

    def _gen_int_expr(self, e: Expr) -> None:
        if isinstance(e, Num):
            v = s16(e.val)
            self.emit("    LD      HL, 0" if v == 0 else f"    LD      HL, {z80_hex16(v)}")
            return
        if isinstance(e, Var):
            self.emit(f"    LD      HL, ({self.var_sym(e.name)})")
            return
        if isinstance(e, ArrRef):
            self.gen_array_addr(e.name, e.indices)
            self.emit("    LD      E, (HL)\n    INC     HL\n    LD      D, (HL)\n    EX      DE, HL")
            return
        if isinstance(e, Unary):
            if e.op == "-":
                self.gen_expr_as(e.expr, "INT")
                self.emit("    CALL    RT_NEG_HL")
                return
            if e.op == "NOT":
                self.gen_expr_as(e.expr, "INT")
                self.emit("    LD      A, L\n    CPL\n    LD      L, A\n    LD      A, H\n    CPL\n    LD      H, A")
                return
            if e.op == "?":
                if isinstance(e.expr, Num):
                    self.emit(f"    LD      A, ({z80_hex16(e.expr.val)})\n    LD      L, A\n    LD      H, 0")
                else:
                    self.gen_expr_as(e.expr, "INT")
                    self.emit("    LD      L, (HL)\n    LD      H, 0")
                return
            if e.op == "!":
                if isinstance(e.expr, Num):
                    self.emit(f"    LD      HL, ({z80_hex16(e.expr.val)})")
                else:
                    self.gen_expr_as(e.expr, "INT")
                    self.emit("    LD      E, (HL)\n    INC     HL\n    LD      D, (HL)\n    EX      DE, HL")
                return
        if isinstance(e, Builtin):
            if e.name == "INKEY" and isinstance(e.args[0], Num):
                kv = s16(e.args[0].val)
                if kv >= 0:
                    self.emit("    LD      HL, 0" if kv == 0 else f"    LD      HL, {z80_hex16(kv)}")
                    self.emit("    CALL    RT_INKEY_POS")
                    return
                info = resolve_inkey_const(kv)
                if info is not None:
                    addr, mask = info
                    lbl_f = self.new_lbl("IKF")
                    self.emit(f"    LD      A, ({z80_hex16(addr)})\n    AND     {z80_hex8(mask)}\n    LD      HL, 0FFFFh\n    JR      Z, {lbl_f}\n    INC     HL\n{lbl_f}:")
                    return
                self.emit("    LD      HL, 0")
                return
            if e.name == "INKEY":
                self.gen_expr_as(e.args[0], "INT"); self.emit("    CALL    RT_INKEY_ANY"); return
            if e.name == "ADVAL":
                self.req_ppi = True; self.gen_expr_as(e.args[0], "INT"); self.emit("    CALL    RT_ADVAL"); return
            if e.name == "ABS":
                self.gen_expr_as(e.args[0], "INT"); self.emit("    CALL    RT_ABS16"); return
            if e.name == "SGN":
                if self.infer_type(e.args[0]) == "FLT":
                    self.gen_expr_as(e.args[0], "FLT"); self.emit("    CALL    RT_FP_SGN")
                else:
                    self.gen_expr_as(e.args[0], "INT"); self.emit("    CALL    RT_SGN16")
                return
            if e.name == "INT":
                if self.infer_type(e.args[0]) == "FLT":
                    self.gen_expr_as(e.args[0], "FLT"); self.emit("    CALL    RT_FP_FLOOR")
                else:
                    self.gen_expr_as(e.args[0], "INT")
                return
            if e.name == "LEN":
                self.gen_expr_as(e.args[0], "STR"); self.emit("    CALL    RT_STR_LEN"); return
            if e.name == "ASC":
                self.gen_expr_as(e.args[0], "STR"); self.emit("    CALL    RT_STR_ASC"); return
            if e.name == "INSTR":
                self.gen_expr_as(e.args[0], "STR")
                self.emit("    PUSH    HL")
                self.gen_expr_as(e.args[1], "STR")
                self.emit("    PUSH    HL")
                if len(e.args) >= 3:
                    self.gen_expr_as(e.args[2], "INT")
                    self.emit("    LD      B, H\n    LD      C, L")
                else:
                    self.emit("    LD      BC, 1")
                self.emit("    POP     HL\n    POP     DE\n    CALL    RT_STR_INSTR")
                return
            if e.name == "MODE":
                self.emit("    CALL    RT_GET_MODE")
                return
            if e.name == "POINT":
                self.req_grx = True
                self.gen_expr_as(e.args[0], "INT")
                self.emit("    PUSH    HL")
                self.gen_expr_as(e.args[1], "INT")
                self.emit("    POP     DE\n    CALL    RT_POINT")
                return
            if e.name in ("OPENIN", "OPENOUT", "OPENUP"):
                self.req_io = True
                self.gen_expr_as(e.args[0], "STR")
                self.emit(f"    CALL    RT_{e.name}")
                return
            if e.name in ("BGET#", "EOF#", "EXT#", "PTR#"):
                self.req_io = True
                self.gen_expr_as(e.args[0], "INT")
                fn = {"BGET#": "RT_BGET", "EOF#": "RT_EOF", "EXT#": "RT_EXT", "PTR#": "RT_GETPTR"}[e.name]
                self.emit(f"    CALL    {fn}")
                return
        if isinstance(e, CallFn):
            self._gen_call_fn(e)
            return
        if isinstance(e, Bin):
            op = e.op
            if op in ("=", "<>", "<", "<=", ">", ">="):
                lt = self.infer_type(e.left)
                rt = self.infer_type(e.right)
                if lt == "STR" or rt == "STR":
                    self.gen_expr_as(e.left, "STR")
                    self.emit("    PUSH    HL")
                    self.gen_expr_as(e.right, "STR")
                    self.emit("    POP     DE")
                    fn = {"=": "RT_STR_EQ", "<>": "RT_STR_NE", "<": "RT_STR_LT",
                          "<=": "RT_STR_LE", ">": "RT_STR_GT", ">=": "RT_STR_GE"}[op]
                    self.emit(f"    CALL    {fn}")
                    return
                if lt == "FLT" or rt == "FLT":
                    self.gen_expr_as(e.left, "FLT")
                    self.emit("    CALL    RT_FP_PUSH")
                    self.gen_expr_as(e.right, "FLT")
                    self.emit(f"    LD      A, {FPP_CMP_OPS[op]}\n    CALL    RT_FP_CMP")
                    return
            if op in ("?", "!"):
                if isinstance(e.left, Var) and isinstance(e.right, Num):
                    off = s16(e.right.val)
                    self.emit(f"    LD      HL, ({self.var_sym(e.left.name)})")
                    if off != 0: self.emit(f"    LD      DE, {z80_hex16(off)}\n    ADD     HL, DE")
                else:
                    self.gen_expr_as(e.left, "INT")
                    self.emit("    PUSH    HL")
                    self.gen_expr_as(e.right, "INT")
                    self.emit("    POP     DE\n    ADD     HL, DE")
                if op == "?": self.emit("    LD      L, (HL)\n    LD      H, 0")
                else: self.emit("    LD      E, (HL)\n    INC     HL\n    LD      D, (HL)\n    EX      DE, HL")
                return
            if isinstance(e.right, Num):
                k = s16(e.right.val)
                if op == "+":
                    self.gen_expr_as(e.left, "INT")
                    if k == 0: return
                    if k == 1: self.emit("    INC     HL"); return
                    if k == -1: self.emit("    DEC     HL"); return
                    if k == 2: self.emit("    INC     HL\n    INC     HL"); return
                    self.emit(f"    LD      DE, {z80_hex16(k)}\n    ADD     HL, DE")
                    return
                if op == "-":
                    self.gen_expr_as(e.left, "INT")
                    if k == 0: return
                    if k == 1: self.emit("    DEC     HL"); return
                    if k == -1: self.emit("    INC     HL"); return
                    self.emit(f"    LD      DE, {z80_hex16(k)}\n    OR      A\n    SBC     HL, DE")
                    return
                if op == "*" and k in (0, 1, 2, 4, 8, 16):
                    if k == 0: self.emit("    LD      HL, 0"); return
                    self.gen_expr_as(e.left, "INT")
                    for _ in range({1: 0, 2: 1, 4: 2, 8: 3, 16: 4}[k]): self.emit("    ADD     HL, HL")
                    return
                if op == "<<" and 0 <= k <= 15:
                    self.gen_expr_as(e.left, "INT")
                    if k <= 4:
                        for _ in range(k): self.emit("    ADD     HL, HL")
                    else:
                        self.emit(f"    LD      B, {k}\n    CALL    RT_SHL16")
                    return
                if op == ">>" and 0 <= k <= 15:
                    self.gen_expr_as(e.left, "INT")
                    if k <= 3:
                        for _ in range(k): self.emit("    SRA     H\n    RR      L")
                    else:
                        self.emit(f"    LD      B, {k}\n    CALL    RT_SAR16")
                    return
                if op == "DIV" and self.fast_div and k > 0 and (k & (k - 1)) == 0:
                    sh = k.bit_length() - 1
                    self.gen_expr_as(e.left, "INT")
                    if sh <= 3:
                        for _ in range(sh): self.emit("    SRA     H\n    RR      L")
                    else:
                        self.emit(f"    LD      B, {sh}\n    CALL    RT_SAR16")
                    return
                if op in ("AND", "OR", "EOR"):
                    self.gen_expr_as(e.left, "INT")
                    lo, hi = k & 0xFF, (k >> 8) & 0xFF
                    zop = {"AND": "AND", "OR": "OR", "EOR": "XOR"}[op]
                    self.emit(f"    LD      A, L\n    {zop}     {z80_hex8(lo)}\n    LD      L, A")
                    self.emit(f"    LD      A, H\n    {zop}     {z80_hex8(hi)}\n    LD      H, A")
                    return
            self.gen_expr_as(e.left, "INT")
            self.emit("    PUSH    HL")
            self.gen_expr_as(e.right, "INT")
            self.emit("    POP     DE")
            if op == "+": self.emit("    ADD     HL, DE")
            elif op == "-": self.emit("    EX      DE, HL\n    OR      A\n    SBC     HL, DE")
            elif op == "*": self.emit("    CALL    RT_MUL16")
            elif op == "DIV": self.emit("    EX      DE, HL\n    CALL    RT_DIV16")
            elif op == "MOD": self.emit("    EX      DE, HL\n    CALL    RT_MOD16")
            elif op == "<<": self.emit("    LD      B, L\n    EX      DE, HL\n    CALL    RT_SHL16")
            elif op == ">>": self.emit("    LD      B, L\n    EX      DE, HL\n    CALL    RT_SAR16")
            elif op in ("AND", "OR", "EOR"):
                zop = {"AND": "AND", "OR": "OR", "EOR": "XOR"}[op]
                self.emit(f"    LD      A, L\n    {zop}     E\n    LD      L, A")
                self.emit(f"    LD      A, H\n    {zop}     D\n    LD      H, A")
            elif op in ("=", "<>", "<", "<=", ">", ">="):
                fn = {"=": "RT_CMP_EQ", "<>": "RT_CMP_NE", "<": "RT_CMP_LT",
                      "<=": "RT_CMP_LE", ">": "RT_CMP_GT", ">=": "RT_CMP_GE"}[op]
                self.emit(f"    EX      DE, HL\n    CALL    {fn}")
            else:
                raise ValueError(f"Operador binario no soportado: {op}")

    def _save_var(self, name: str) -> None:
        t = var_type(name)
        sym = self.var_sym(name)
        if t == "INT":
            self.emit(f"    LD      HL, ({sym})\n    PUSH    HL")
        elif t == "FLT":
            self.emit(f"    LD      IX, {sym}\n    CALL    RT_FP_LOAD\n    CALL    RT_FP_PUSH")
        else:
            self.emit(f"    LD      HL, {sym}\n    CALL    RT_STR_PUSH")

    def _restore_var(self, name: str) -> None:
        t = var_type(name)
        sym = self.var_sym(name)
        if t == "INT":
            self.emit(f"    POP     HL\n    LD      ({sym}), HL")
        elif t == "FLT":
            self.emit(f"    CALL    RT_FP_POP_HL\n    LD      IX, {sym}\n    CALL    RT_FP_STORE")
        else:
            self.emit(f"    LD      DE, {sym}\n    CALL    RT_STR_POP")

    def _writeback_return_args(self, pinfo: ProcInfo, args: List[Expr], ln: int = 0) -> None:
        """Restaura parametros formales y devuelve valores modificados de parametros RETURN."""
        ret_pairs: List[Tuple[str, Expr]] = [
            (pm, a) for pm, is_ret, a in zip(pinfo.params, pinfo.param_returns, args) if is_ret
        ]
        if not ret_pairs:
            for pm in reversed(pinfo.params):
                self._restore_var(pm)
            return
        # 1. Capturar nuevos valores de parametros RETURN en variables temporales antes de restaurar
        tmp_syms: List[Tuple[str, str, Expr]] = []
        for idx, (pm, a) in enumerate(ret_pairs):
            pt = var_type(pm)
            psym = self.var_sym(pm)
            if pt == "INT":
                tsym = self.var_sym(f"__ret_i{idx}%")
                self.emit(f"    LD      HL, ({psym})\n    LD      ({tsym}), HL")
            elif pt == "FLT":
                tsym = self.var_sym(f"__ret_f{idx}")
                self.emit(f"    LD      IX, {psym}\n    CALL    RT_FP_LOAD\n    LD      IX, {tsym}\n    CALL    RT_FP_STORE")
            else:
                tsym = self.var_sym(f"__ret_s{idx}$")
                self.emit(f"    LD      HL, {psym}\n    LD      DE, {tsym}\n    CALL    RT_STR_CPY")
            tmp_syms.append((pt, tsym, a))
        # 2. Restaurar todos los parametros formales del llamador
        for pm in reversed(pinfo.params):
            self._restore_var(pm)
        # 3. Escribir los valores devueltos sobre las variables/arrays del llamador
        for pt, tsym, a in tmp_syms:
            if isinstance(a, Var):
                at = var_type(a.name)
                asym = self.var_sym(a.name)
                if at == "INT":
                    if pt == "INT": self.emit(f"    LD      HL, ({tsym})\n    LD      ({asym}), HL")
                    else: self.emit(f"    LD      IX, {tsym}\n    CALL    RT_FP_LOAD\n    CALL    RT_FP_TO_INT\n    LD      ({asym}), HL")
                elif at == "FLT":
                    if pt == "FLT": self.emit(f"    LD      IX, {tsym}\n    CALL    RT_FP_LOAD\n    LD      IX, {asym}\n    CALL    RT_FP_STORE")
                    else: self.emit(f"    LD      HL, ({tsym})\n    CALL    RT_INT_TO_FP\n    LD      IX, {asym}\n    CALL    RT_FP_STORE")
                else:
                    self.emit(f"    LD      HL, {tsym}\n    LD      DE, {asym}\n    CALL    RT_STR_CPY")
            elif isinstance(a, ArrRef):
                at = var_type(a.name)
                self.gen_array_addr(a.name, a.indices, ln)
                if at == "INT":
                    self.emit(f"    LD      DE, ({tsym})\n    LD      (HL), E\n    INC     HL\n    LD      (HL), D")
                elif at == "STR":
                    self.emit(f"    EX      DE, HL\n    LD      HL, {tsym}\n    CALL    RT_STR_CPY")
                else:
                    self.emit(f"    PUSH    HL\n    LD      IX, {tsym}\n    CALL    RT_FP_LOAD\n    POP     IX\n    CALL    RT_FP_STORE")
            else:
                raise SyntaxError(f"Linea {ln}: parametro RETURN requiere variable o elemento de array")

    def _gen_call_fn(self, e: CallFn) -> None:
        key = "FN:" + e.name
        if key not in self.procs:
            raise NameError(f"Funcion FN{e.name} no definida")
        pinfo = self.procs[key]
        if len(e.args) != len(pinfo.params):
            raise ValueError(f"FN{e.name}: espera {len(pinfo.params)} args, recibio {len(e.args)}")
        for pm in pinfo.params:
            self._save_var(pm)
        for pm, a in zip(pinfo.params, e.args):
            pt = var_type(pm)
            self.gen_expr_as(a, pt)
            self.emit("    CALL    RT_FP_PUSH" if pt == "FLT" else "    PUSH    HL")
        for pm in reversed(pinfo.params):
            pt = var_type(pm)
            psym = self.var_sym(pm)
            if pt == "INT": self.emit(f"    POP     HL\n    LD      ({psym}), HL")
            elif pt == "STR": self.emit(f"    POP     HL\n    LD      DE, {psym}\n    CALL    RT_STR_CPY")
            else: self.emit(f"    CALL    RT_FP_POP_HL\n    LD      IX, {psym}\n    CALL    RT_FP_STORE")
        self.emit(f"    CALL    FN_{safe_sym(e.name)}")
        if pinfo.params:
            if pinfo.ret_type == "FLT":
                rsym = self.var_sym("__fn_rf")
                self.emit(f"    LD      IX, {rsym}\n    CALL    RT_FP_STORE")
            elif pinfo.ret_type == "STR":
                rsym = self.var_sym("__fn_rs%")
                self.emit(f"    CALL    RT_STR_DUP\n    LD      ({rsym}), HL")
            else:
                rsym = self.var_sym("__fn_ri%")
                self.emit(f"    LD      ({rsym}), HL")
            self._writeback_return_args(pinfo, e.args)
            if pinfo.ret_type == "FLT":
                self.emit(f"    LD      IX, {rsym}\n    CALL    RT_FP_LOAD")
            else:
                self.emit(f"    LD      HL, ({rsym})")

    def _gen_call_proc(self, pinfo: ProcInfo, args: List[Expr], ln: int) -> None:
        if len(args) != len(pinfo.params):
            raise ValueError(f"Linea {ln}: PROC{pinfo.name} espera {len(pinfo.params)} args")
        for pm in pinfo.params:
            self._save_var(pm)
        for pm, a in zip(pinfo.params, args):
            pt = var_type(pm)
            self.gen_expr_as(a, pt)
            self.emit("    CALL    RT_FP_PUSH" if pt == "FLT" else "    PUSH    HL")
        for pm in reversed(pinfo.params):
            pt = var_type(pm)
            psym = self.var_sym(pm)
            if pt == "INT": self.emit(f"    POP     HL\n    LD      ({psym}), HL")
            elif pt == "STR": self.emit(f"    POP     HL\n    LD      DE, {psym}\n    CALL    RT_STR_CPY")
            else: self.emit(f"    CALL    RT_FP_POP_HL\n    LD      IX, {psym}\n    CALL    RT_FP_STORE")
        self.emit(f"    CALL    PROC_{safe_sym(pinfo.name)}")
        self._writeback_return_args(pinfo, args, ln)

    def gen_cond_jump_false(self, e: Expr, target_lbl: str) -> None:
        e = fold_expr(e)
        if isinstance(e, Num):
            if s16(e.val) == 0:
                self.emit(f"    JP      {target_lbl}")
            return
        if isinstance(e, Bin) and e.op == "=" and isinstance(e.right, Num) and s16(e.right.val) == 0 and self.infer_type(e.left) == "INT":
            self.gen_expr_as(e.left, "INT")
            self.emit(f"    LD      A, H\n    OR      L\n    JP      NZ, {target_lbl}")
            return
        if isinstance(e, Bin) and e.op == "<>" and isinstance(e.right, Num) and s16(e.right.val) == 0 and self.infer_type(e.left) == "INT":
            self.gen_expr_as(e.left, "INT")
            self.emit(f"    LD      A, H\n    OR      L\n    JP      Z, {target_lbl}")
            return
        self.gen_expr_as(e, "INT")
        self.emit(f"    LD      A, H\n    OR      L\n    JP      Z, {target_lbl}")

    def _emit_plot(self, ek: Expr, ex: Expr, ey: Expr) -> None:
        self.req_grx = True
        ek = fold_expr(ek)
        if isinstance(ek, Num):
            self.gen_expr_as(ex, "INT")
            self.emit("    PUSH    HL")
            self.gen_expr_as(ey, "INT")
            self.emit(f"    POP     DE\n    LD      A, {z80_hex8(ek.val)}\n    CALL    RT_PLOT")
        else:
            self.gen_expr_as(ek, "INT")
            self.emit("    PUSH    HL")
            self.gen_expr_as(ex, "INT")
            self.emit("    PUSH    HL")
            self.gen_expr_as(ey, "INT")
            self.emit("    POP     DE\n    POP     BC\n    LD      A, C\n    CALL    RT_PLOT")

    def compile_stmts(self, toks: List[Tok], ln: int, in_if: bool = False) -> None:
        p = Parser(toks, ln)
        while p.peek() is not None:
            t = p.peek()
            if t.kind == "OP" and t.val == ":":
                p.pos += 1
                continue
            if t.kind == "KW" and t.val == "REM":
                p.pos += 1
                if p.peek() and p.peek().kind == "STR":
                    self.emit(f"    ; REM {str(p.eat('STR').val).encode('ascii', 'replace').decode('ascii')}")
                return
            if t.kind == "KW" and t.val == "DATA":
                return

            if t.kind == "KW" and t.val == "ELSE":
                p.pos += 1
                if not self.if_stack:
                    return
                ctx = self.if_stack[-1]
                ctx.has_else = True
                self.emit(f"    JP      {ctx.lbl_end}\n{ctx.lbl_else}:")
                continue
            if t.kind == "KW" and t.val == "ENDIF":
                p.pos += 1
                if not self.if_stack:
                    raise SyntaxError(f"Linea {ln}: ENDIF sin IF bloque")
                ctx = self.if_stack.pop()
                if not ctx.has_else:
                    self.emit(f"{ctx.lbl_else}:")
                self.emit(f"{ctx.lbl_end}:")
                continue

            if t.kind == "KW" and t.val == "IF":
                p.pos += 1
                cond = p.parse_expr()
                p.match("KW", "THEN")
                rest = p.toks[p.pos :]
                p.pos = len(p.toks)
                if not rest or (rest[0].kind == "KW" and rest[0].val == "REM"):
                    lbl_else = self.new_lbl("BELS")
                    lbl_end = self.new_lbl("BEND")
                    self.gen_cond_jump_false(cond, lbl_else)
                    self.if_stack.append(IfBlockCtx(lbl_else, lbl_end))
                    return
                then_toks, else_toks = self._split_if_else(rest)
                lbl_else = self.new_lbl("ELSE")
                lbl_end = self.new_lbl("ENDIF")
                if else_toks:
                    self.gen_cond_jump_false(cond, lbl_else)
                    self.compile_stmts(then_toks, ln, in_if=True)
                    self.emit(f"    JP      {lbl_end}\n{lbl_else}:")
                    self.compile_stmts(else_toks, ln, in_if=True)
                    self.emit(f"{lbl_end}:")
                else:
                    self.gen_cond_jump_false(cond, lbl_end)
                    self.compile_stmts(then_toks, ln, in_if=True)
                    self.emit(f"{lbl_end}:")
                return

            if t.kind == "KW" and t.val == "CASE":
                p.pos += 1
                ce = p.parse_expr()
                p.eat("KW", "OF")
                ctyp = self.infer_type(ce)
                lbl_end = self.new_lbl("ENDC")
                cid = self.lbl_counter
                if ctyp == "INT":
                    csym = self.var_sym(f"__cs{cid}%")
                    self.gen_expr_as(ce, "INT")
                    self.emit(f"    LD      ({csym}), HL")
                elif ctyp == "FLT":
                    csym = self.var_sym(f"__cs{cid}")
                    self.gen_expr_as(ce, "FLT")
                    self.emit(f"    LD      IX, {csym}\n    CALL    RT_FP_STORE")
                else:
                    csym = self.var_sym(f"__cs{cid}$")
                    self.gen_expr_as(ce, "STR")
                    self.emit(f"    LD      DE, {csym}\n    CALL    RT_STR_CPY")
                self.case_stack.append(CaseCtx(ctyp, csym, lbl_end))
                continue

            if t.kind == "KW" and t.val == "WHEN":
                p.pos += 1
                if not self.case_stack:
                    raise SyntaxError(f"Linea {ln}: WHEN sin CASE")
                cctx = self.case_stack[-1]
                if cctx.in_branch:
                    self.emit(f"    JP      {cctx.lbl_end}")
                if cctx.next_when_lbl:
                    self.emit(f"{cctx.next_when_lbl}:")
                lbl_body = self.new_lbl("WHNB")
                lbl_next = self.new_lbl("WHNN")
                cctx.next_when_lbl = lbl_next
                cctx.in_branch = True
                vals: List[Expr] = []
                while True:
                    vals.append(p.parse_expr())
                    if not p.match("OP", ","):
                        break
                for v in vals:
                    if cctx.typ == "INT":
                        self.emit(f"    LD      HL, ({cctx.var_sym})\n    PUSH    HL")
                        self.gen_expr_as(v, "INT")
                        self.emit(f"    POP     DE\n    OR      A\n    SBC     HL, DE\n    JP      Z, {lbl_body}")
                    elif cctx.typ == "FLT":
                        self.emit(f"    LD      IX, {cctx.var_sym}\n    CALL    RT_FP_LOAD\n    CALL    RT_FP_PUSH")
                        self.gen_expr_as(v, "FLT")
                        self.emit(f"    LD      A, 9\n    CALL    RT_FP_CMP\n    LD      A, H\n    OR      L\n    JP      NZ, {lbl_body}")
                    else:
                        self.gen_expr_as(v, "STR")
                        self.emit(f"    LD      DE, {cctx.var_sym}\n    CALL    RT_STR_CMP_RAW\n    JP      Z, {lbl_body}")
                self.emit(f"    JP      {lbl_next}\n{lbl_body}:")
                continue

            if t.kind == "KW" and t.val == "OTHERWISE":
                p.pos += 1
                if not self.case_stack:
                    raise SyntaxError(f"Linea {ln}: OTHERWISE sin CASE")
                cctx = self.case_stack[-1]
                if cctx.in_branch:
                    self.emit(f"    JP      {cctx.lbl_end}")
                if cctx.next_when_lbl:
                    self.emit(f"{cctx.next_when_lbl}:")
                    cctx.next_when_lbl = None
                cctx.in_branch = True
                continue

            if t.kind == "KW" and t.val == "ENDCASE":
                p.pos += 1
                if not self.case_stack:
                    raise SyntaxError(f"Linea {ln}: ENDCASE sin CASE")
                cctx = self.case_stack.pop()
                if cctx.next_when_lbl:
                    self.emit(f"{cctx.next_when_lbl}:")
                self.emit(f"{cctx.lbl_end}:")
                continue

            if t.kind == "KW" and t.val == "FOR":
                p.pos += 1
                vname = str(p.eat("ID").val)
                vtyp = var_type(vname)
                vsym = self.var_sym(vname)
                p.eat("OP", "=")
                e_start = p.parse_expr()
                p.eat("KW", "TO")
                e_end = p.parse_expr()
                e_step: Expr = Num(1) if vtyp == "INT" else Flt(1.0)
                if p.match("KW", "STEP"):
                    e_step = p.parse_expr()
                lbl_lp = self.new_lbl("FOR")
                lbl_end = self.new_lbl("ENDF")
                if vtyp == "INT":
                    self.gen_expr_as(e_start, "INT")
                    self.emit(f"    LD      ({vsym}), HL")
                    end_sym = self.var_sym(f"__fe{lbl_lp}%")
                    self.gen_expr_as(e_end, "INT")
                    self.emit(f"    LD      ({end_sym}), HL")
                    const_step: Optional[int] = s16(e_step.val) if isinstance(e_step, Num) else None
                    step_sym = ""
                    if const_step is None:
                        step_sym = self.var_sym(f"__fs{lbl_lp}%")
                        self.gen_expr_as(e_step, "INT")
                        self.emit(f"    LD      ({step_sym}), HL")
                    self.emit(f"{lbl_lp}:")
                    self.for_stack.append(("INT", vsym, lbl_lp, const_step, step_sym, end_sym, lbl_end))
                else:
                    self.gen_expr_as(e_start, "FLT")
                    self.emit(f"    LD      IX, {vsym}\n    CALL    RT_FP_STORE")
                    end_sym = self.var_sym(f"__fe{lbl_lp}")
                    self.gen_expr_as(e_end, "FLT")
                    self.emit(f"    LD      IX, {end_sym}\n    CALL    RT_FP_STORE")
                    step_sym = self.var_sym(f"__fs{lbl_lp}")
                    self.gen_expr_as(e_step, "FLT")
                    self.emit(f"    LD      IX, {step_sym}\n    CALL    RT_FP_STORE")
                    is_neg = isinstance(e_step, (Num, Flt)) and float(e_step.val) < 0.0
                    self.emit(f"{lbl_lp}:")
                    self.for_stack.append(("FLT", vsym, lbl_lp, is_neg, step_sym, end_sym, lbl_end))
                continue

            if t.kind == "KW" and t.val == "NEXT":
                p.pos += 1
                if p.peek() and p.peek().kind == "ID":
                    p.pos += 1
                if not self.for_stack:
                    raise SyntaxError(f"Linea {ln}: NEXT sin FOR")
                ftyp, vsym, lbl_lp, cstep, step_sym, end_sym, lbl_end = self.for_stack.pop()
                if ftyp == "INT":
                    self.emit(f"    LD      HL, ({vsym})")
                    if cstep == 1: self.emit("    INC     HL")
                    elif cstep == -1: self.emit("    DEC     HL")
                    elif cstep is not None: self.emit(f"    LD      DE, {z80_hex16(cstep)}\n    ADD     HL, DE")
                    else: self.emit(f"    LD      DE, ({step_sym})\n    ADD     HL, DE")
                    self.emit(f"    LD      ({vsym}), HL\n    LD      DE, ({end_sym})")
                    if cstep is not None and cstep >= 0:
                        self.emit(f"    CALL    RT_CMP_LE\n    LD      A, H\n    OR      L\n    JP      NZ, {lbl_lp}")
                    elif cstep is not None and cstep < 0:
                        self.emit(f"    CALL    RT_CMP_GE\n    LD      A, H\n    OR      L\n    JP      NZ, {lbl_lp}")
                    else:
                        lbl_neg = self.new_lbl("FNEG")
                        lbl_chk = self.new_lbl("FCHK")
                        self.emit(f"    PUSH    HL\n    PUSH    DE\n    LD      HL, ({step_sym})\n    BIT     7, H\n    POP     DE\n    POP     HL")
                        self.emit(f"    JR      NZ, {lbl_neg}\n    CALL    RT_CMP_LE\n    JR      {lbl_chk}")
                        self.emit(f"{lbl_neg}:\n    CALL    RT_CMP_GE\n{lbl_chk}:")
                        self.emit(f"    LD      A, H\n    OR      L\n    JP      NZ, {lbl_lp}")
                else:
                    self.emit(f"    LD      IX, {vsym}\n    CALL    RT_FP_LOAD\n    CALL    RT_FP_PUSH")
                    self.emit(f"    LD      IX, {step_sym}\n    CALL    RT_FP_LOAD\n    LD      A, 11\n    CALL    RT_FP_BIN")
                    self.emit(f"    LD      IX, {vsym}\n    CALL    RT_FP_STORE\n    CALL    RT_FP_PUSH")
                    self.emit(f"    LD      IX, {end_sym}\n    CALL    RT_FP_LOAD")
                    cmp_op = 7 if cstep else 5
                    self.emit(f"    LD      A, {cmp_op}\n    CALL    RT_FP_CMP\n    LD      A, H\n    OR      L\n    JP      NZ, {lbl_lp}")
                self.emit(f"{lbl_end}:")
                continue

            if t.kind == "KW" and t.val == "REPEAT":
                p.pos += 1; lbl = self.new_lbl("REP"); self.emit(f"{lbl}:"); self.rep_stack.append(lbl); continue
            if t.kind == "KW" and t.val == "UNTIL":
                p.pos += 1
                if not self.rep_stack: raise SyntaxError(f"Linea {ln}: UNTIL sin REPEAT")
                self.gen_cond_jump_false(p.parse_expr(), self.rep_stack.pop()); continue
            if t.kind == "KW" and t.val == "WHILE":
                p.pos += 1; lbl_w = self.new_lbl("WHL"); lbl_e = self.new_lbl("ENDW")
                self.emit(f"{lbl_w}:"); self.gen_cond_jump_false(p.parse_expr(), lbl_e)
                self.whl_stack.append((lbl_w, lbl_e)); continue
            if t.kind == "KW" and t.val == "ENDWHILE":
                p.pos += 1
                if not self.whl_stack: raise SyntaxError(f"Linea {ln}: ENDWHILE sin WHILE")
                lbl_w, lbl_e = self.whl_stack.pop(); self.emit(f"    JP      {lbl_w}\n{lbl_e}:"); continue
            if t.kind == "KW" and t.val == "GOTO":
                p.pos += 1; self.emit(f"    JP      LINE_{int(p.eat('NUM').val)}"); continue
            if t.kind == "KW" and t.val == "GOSUB":
                p.pos += 1; self.emit(f"    CALL    LINE_{int(p.eat('NUM').val)}"); continue
            if t.kind == "KW" and t.val == "RETURN":
                p.pos += 1; self.emit("    RET"); continue

            if t.kind == "KW" and t.val == "DEF":
                p.pos += 1
                is_fn = p.eat("KW").val == "FN"
                pname = str(p.eat("ID").val)
                if p.match("OP", "("):
                    while not p.match("OP", ")"):
                        p.pos += 1
                key = ("FN:" if is_fn else "PROC:") + pname
                self.cur_proc = self.procs[key]
                self.cur_proc.locals = []
                self.emit(f"\n; --- {'FN' if is_fn else 'PROC'}{pname} ---")
                self.emit(f"{'FN' if is_fn else 'PROC'}_{safe_sym(pname)}:")
                continue
            if t.kind == "KW" and t.val == "LOCAL":
                p.pos += 1
                if self.cur_proc is None: raise SyntaxError(f"Linea {ln}: LOCAL fuera de PROC/FN")
                while True:
                    vname = str(p.eat("ID").val)
                    self.cur_proc.locals.append((vname, var_type(vname)))
                    self._save_var(vname)
                    if not p.match("OP", ","): break
                continue
            if t.kind == "KW" and t.val == "ENDPROC":
                p.pos += 1
                if self.cur_proc:
                    for vname, _ in reversed(self.cur_proc.locals): self._restore_var(vname)
                    if not in_if and not self.if_stack and not self.case_stack: self.cur_proc = None
                self.emit("    RET")
                continue
            if t.kind == "OP" and t.val == "=" and self.cur_proc and self.cur_proc.is_fn:
                p.pos += 1
                ret_e = p.parse_expr()
                rt = self.cur_proc.ret_type
                self.gen_expr_as(ret_e, rt)
                if self.cur_proc.locals:
                    if rt == "FLT":
                        rsym = self.var_sym("__loc_rf")
                        self.emit(f"    LD      IX, {rsym}\n    CALL    RT_FP_STORE")
                    elif rt == "STR":
                        rsym = self.var_sym("__loc_rs%")
                        self.emit(f"    CALL    RT_STR_DUP\n    LD      ({rsym}), HL")
                    else:
                        rsym = self.var_sym("__loc_ri%")
                        self.emit(f"    LD      ({rsym}), HL")
                    for vname, _ in reversed(self.cur_proc.locals): self._restore_var(vname)
                    if rt == "FLT": self.emit(f"    LD      IX, {rsym}\n    CALL    RT_FP_LOAD")
                    else: self.emit(f"    LD      HL, ({rsym})")
                if not in_if and not self.if_stack and not self.case_stack: self.cur_proc = None
                self.emit("    RET")
                continue
            if t.kind == "KW" and t.val == "PROC":
                p.pos += 1
                pname = str(p.eat("ID").val)
                key = "PROC:" + pname
                if key not in self.procs: raise NameError(f"Linea {ln}: PROC{pname} no definido")
                args: List[Expr] = []
                if p.match("OP", "("):
                    if not p.match("OP", ")"):
                        while True:
                            args.append(p.parse_expr())
                            if not p.match("OP", ","): break
                        p.eat("OP", ")")
                self._gen_call_proc(self.procs[key], args, ln)
                continue

            if t.kind == "KW" and t.val == "DIM":
                p.pos += 1
                while True:
                    bname = str(p.eat("ID").val)
                    if p.match("OP", "("):
                        while not p.match("OP", ")"):
                            p.parse_expr()
                            p.match("OP", ",")
                    else:
                        sz_e = p.parse_expr()
                        if not isinstance(sz_e, Num):
                            raise SyntaxError(f"Linea {ln}: DIM buffer requiere tamano constante")
                        bsym = f"BUF_{safe_sym(bname)}"
                        self.dims[bsym] = sz_e.val + 1
                        vsym = self.var_sym(bname)
                        self.emit(f"    LD      HL, {bsym}\n    LD      ({vsym}), HL")
                    if not p.match("OP", ","): break
                continue

            if t.kind == "KW" and t.val == "SYS":
                p.pos += 1
                e_dev = p.parse_expr(); p.eat("OP", ","); e_fn = p.parse_expr()
                args = []
                while p.match("OP", ","): args.append(p.parse_expr())
                if len(args) > 8: raise SyntaxError(f"Linea {ln}: SYS admite max 8 argumentos")
                for idx, a in enumerate(args):
                    self.gen_expr_as(a, "INT")
                    self.emit(f"    LD      (RT_SCRAP + {idx * 2}), HL")
                if isinstance(e_dev, Num) and isinstance(e_fn, Num):
                    self.emit(f"    LD      D, {z80_hex8(e_dev.val)}\n    LD      E, {z80_hex8(e_fn.val)}")
                else:
                    self.gen_expr_as(e_dev, "INT"); self.emit("    PUSH    HL")
                    self.gen_expr_as(e_fn, "INT"); self.emit("    POP     DE\n    LD      D, E\n    LD      E, L")
                self.emit("    CALL    RT_EXTBIO")
                if p.match("KW", "TO"):
                    ridx = 0
                    while True:
                        rvar = str(p.eat("ID").val)
                        self.emit(f"    LD      HL, (RT_SCRAP + {ridx * 2})\n    LD      ({self.var_sym(rvar)}), HL")
                        ridx += 1
                        if not p.match("OP", ","): break
                continue

            if t.kind == "KW" and t.val == "SOUND":
                p.pos += 1; self.req_sound = True
                for idx in range(4):
                    if idx > 0: p.eat("OP", ",")
                    self.gen_expr_as(p.parse_expr(), "INT")
                    self.emit(f"    LD      (RT_SCRAP + {idx * 2}), HL")
                self.emit("    LD      D, DEV_SOUND\n    LD      E, 3\n    CALL    RT_EXTBIO")
                continue
            if t.kind == "KW" and t.val == "ENVELOPE":
                p.pos += 1; self.req_sound = True
                for idx in range(14):
                    if idx > 0: p.eat("OP", ",")
                    self.gen_expr_as(p.parse_expr(), "INT")
                    self.emit(f"    LD      A, L\n    LD      (RT_SCRAP + {idx}), A")
                self.emit("    LD      D, DEV_SOUND\n    LD      E, 4\n    CALL    RT_EXTBIO")
                continue
            if t.kind == "KW" and t.val == "MODE":
                p.pos += 1; e_m = p.parse_expr()
                if isinstance(e_m, Num):
                    mv = e_m.val & 0xFF
                    if mv in (0x87, 0x88): self.req_ttx = True
                    elif mv not in (0, 1): self.req_grx = True
                    self.emit(f"    LD      A, {z80_hex8(mv)}")
                else:
                    self.gen_expr_as(e_m, "INT"); self.emit("    LD      A, L")
                self.emit("    CALL    RT_MODE"); continue
            if t.kind == "KW" and t.val == "CLS": p.pos += 1; self.emit("    CALL    RT_CLS"); continue
            if t.kind == "KW" and t.val == "CLG": p.pos += 1; self.req_grx = True; self.need_grx_rt = True; self.emit("    CALL    RT_CLG"); continue
            if t.kind == "KW" and t.val == "OFF": p.pos += 1; self.emit("    CALL    RT_CSROFF"); continue
            if t.kind == "KW" and t.val == "ON":  p.pos += 1; self.emit("    CALL    RT_CSRON"); continue

            # ORIGIN x, y -> VDU 29, x;, y;
            if t.kind == "KW" and t.val == "ORIGIN":
                p.pos += 1; self.req_grx = True
                ex = p.parse_expr(); p.eat("OP", ","); ey = p.parse_expr()
                self.gen_expr_as(ex, "INT"); self.emit("    PUSH    HL")
                self.gen_expr_as(ey, "INT"); self.emit("    POP     DE\n    CALL    RT_ORIGIN")
                continue

            # GCOL [accion,] color -> VDU 18, a, c
            if t.kind == "KW" and t.val == "GCOL":
                p.pos += 1; self.req_grx = True
                e1 = p.parse_expr()
                if p.match("OP", ","):
                    e2 = p.parse_expr()
                    self.gen_expr_as(e1, "INT"); self.emit("    PUSH    HL")
                    self.gen_expr_as(e2, "INT"); self.emit("    POP     DE\n    CALL    RT_GCOL")
                else:
                    self.gen_expr_as(e1, "INT"); self.emit("    LD      E, 0\n    CALL    RT_GCOL")
                continue

            # COLOUR/COLOR n | l, p | l, r, g, b -> VDU 17 / VDU 19
            if t.kind == "KW" and t.val in ("COLOUR", "COLOR"):
                p.pos += 1; self.req_grx = True
                e1 = p.parse_expr()
                if not p.match("OP", ","):
                    self.gen_expr_as(e1, "INT"); self.emit("    CALL    RT_COLOUR1")
                else:
                    e2 = p.parse_expr()
                    if not p.match("OP", ","):
                        self.gen_expr_as(e1, "INT"); self.emit("    PUSH    HL")
                        self.gen_expr_as(e2, "INT"); self.emit("    POP     DE\n    CALL    RT_COLOUR2")
                    else:
                        e3 = p.parse_expr(); p.eat("OP", ","); e4 = p.parse_expr()
                        for idx, ex in enumerate((e1, e2, e3, e4)):
                            self.gen_expr_as(ex, "INT")
                            self.emit(f"    LD      A, L\n    LD      (RT_SCRAP + {idx}), A")
                        self.emit("    CALL    RT_COLOUR4")
                continue

            # VDU expr [, expr] [; expr] [|] -> flujo directo a GRX.LIB / TTX.LIB
            if t.kind == "KW" and t.val == "VDU":
                p.pos += 1; self.need_grx_rt = True
                while p.peek() is not None and not (p.peek().kind == "OP" and p.peek().val == ":") and not (p.peek().kind == "KW" and p.peek().val in ("ELSE", "REM")):
                    if p.match("OP", "|"):
                        self.emit("    CALL    RT_VDU_ZERO9")
                        p.match("OP", ",")
                        continue
                    ev = p.parse_expr()
                    if p.match("OP", ";"):
                        self.gen_expr_as(ev, "INT")
                        self.emit("    CALL    RT_VDU_WORD")
                    elif p.match("OP", "|"):
                        self.gen_expr_as(ev, "INT")
                        self.emit("    LD      A, L\n    CALL    RT_VDU_BYTE\n    CALL    RT_VDU_ZERO9")
                    else:
                        self.gen_expr_as(ev, "INT")
                        self.emit("    LD      A, L\n    CALL    RT_VDU_BYTE")
                        p.match("OP", ",")
                continue

            # MOVE [BY] x, y | DRAW [BY] x, y | FILL [BY] x, y
            if t.kind == "KW" and t.val in ("MOVE", "DRAW", "FILL"):
                kw = str(p.eat("KW").val)
                base_k = {"MOVE": 4, "DRAW": 5, "FILL": 133}[kw]
                if p.match("KW", "BY"):
                    base_k &= ~4
                ex = p.parse_expr(); p.eat("OP", ","); ey = p.parse_expr()
                self._emit_plot(Num(base_k), ex, ey)
                continue

            # PLOT [BY] [k,] x, y
            if t.kind == "KW" and t.val == "PLOT":
                p.pos += 1
                if p.match("KW", "BY"):
                    ex = p.parse_expr(); p.eat("OP", ","); ey = p.parse_expr()
                    self._emit_plot(Num(65), ex, ey)
                else:
                    e1 = p.parse_expr(); p.eat("OP", ","); e2 = p.parse_expr()
                    if p.match("OP", ","):
                        e3 = p.parse_expr()
                        self._emit_plot(e1, e2, e3)
                    else:
                        self._emit_plot(Num(69), e1, e2)
                continue

            # LINE x1, y1, x2, y2
            if t.kind == "KW" and t.val == "LINE":
                p.pos += 1; self.req_grx = True
                for idx in range(4):
                    if idx > 0: p.eat("OP", ",")
                    self.gen_expr_as(p.parse_expr(), "INT")
                    self.emit(f"    LD      (RT_SCRAP + {idx * 2}), HL")
                self.emit("    CALL    RT_LINE")
                continue

            # CIRCLE [FILL] x, y, r
            if t.kind == "KW" and t.val == "CIRCLE":
                p.pos += 1; self.req_grx = True
                is_fill = p.match("KW", "FILL")
                for idx in range(3):
                    if idx > 0: p.eat("OP", ",")
                    self.gen_expr_as(p.parse_expr(), "INT")
                    self.emit(f"    LD      (RT_SCRAP + {idx * 2}), HL")
                self.emit(f"    LD      A, {z80_hex8(153 if is_fill else 145)}\n    CALL    RT_CIRCLE")
                continue

            # ELLIPSE [FILL] x, y, a, b
            if t.kind == "KW" and t.val == "ELLIPSE":
                p.pos += 1; self.req_grx = True
                is_fill = p.match("KW", "FILL")
                for idx in range(4):
                    if idx > 0: p.eat("OP", ",")
                    self.gen_expr_as(p.parse_expr(), "INT")
                    self.emit(f"    LD      (RT_SCRAP + {idx * 2}), HL")
                self.emit(f"    LD      A, {z80_hex8(201 if is_fill else 193)}\n    CALL    RT_ELLIPSE")
                continue

            # RECTANGLE [FILL] x, y, w [, h] [TO nx, ny]
            if t.kind == "KW" and t.val == "RECTANGLE":
                p.pos += 1; self.req_grx = True
                is_fill = p.match("KW", "FILL")
                ex = p.parse_expr(); p.eat("OP", ",")
                ey = p.parse_expr(); p.eat("OP", ",")
                ew = p.parse_expr()
                eh = p.parse_expr() if p.match("OP", ",") else None
                self.gen_expr_as(ex, "INT"); self.emit("    LD      (RT_SCRAP + 0), HL")
                self.gen_expr_as(ey, "INT"); self.emit("    LD      (RT_SCRAP + 2), HL")
                self.gen_expr_as(ew, "INT"); self.emit("    LD      (RT_SCRAP + 4), HL")
                if eh is None:
                    self.emit("    LD      (RT_SCRAP + 6), HL")
                else:
                    self.gen_expr_as(eh, "INT"); self.emit("    LD      (RT_SCRAP + 6), HL")
                if p.match("KW", "TO"):
                    enx = p.parse_expr(); p.eat("OP", ","); eny = p.parse_expr()
                    self.gen_expr_as(enx, "INT"); self.emit("    LD      (RT_SCRAP + 8), HL")
                    self.gen_expr_as(eny, "INT"); self.emit("    LD      (RT_SCRAP + 10), HL")
                    self.emit(f"    LD      A, {z80_hex8(189 if is_fill else 191)}\n    CALL    RT_RECT_TO")
                else:
                    self.emit(f"    LD      A, {z80_hex8(97 if is_fill else 217)}\n    CALL    RT_RECT")
                continue

            # WAIT [n] -> espera 1 o n VBlanks (sincronizado con JIFFY 0FC9Eh)
            if t.kind == "KW" and t.val == "WAIT":
                p.pos += 1
                if p.peek() is None or (p.peek().kind == "OP" and p.peek().val == ":") or (p.peek().kind == "KW" and p.peek().val in ("ELSE", "REM")):
                    self.emit("    LD      HL, 1")
                else:
                    self.gen_expr_as(p.parse_expr(), "INT")
                l_out = self.new_lbl("WTO")
                l_in  = self.new_lbl("WTI")
                l_end = self.new_lbl("WTE")
                self.emit(f"    LD      A, H\n    OR      L\n    JR      Z, {l_end}")
                self.emit(f"{l_out}:\n    PUSH    HL\n    LD      HL, 0FC9Eh\n    LD      A, (HL)")
                self.emit(f"{l_in}:\n    EI\n    HALT\n    CP      (HL)\n    JR      Z, {l_in}")
                self.emit(f"    POP     HL\n    DEC     HL\n    LD      A, H\n    OR      L\n    JR      NZ, {l_out}")
                self.emit(f"{l_end}:")
                continue

            if t.kind == "KW" and t.val == "PRINT":
                p.pos += 1; need_nl = True; hex_mode = False
                while p.peek() is not None and not (p.peek().kind == "OP" and p.peek().val == ":") and not (p.peek().kind == "KW" and p.peek().val == "ELSE"):
                    nt = p.peek()
                    if nt.kind == "OP" and nt.val in (";", ","):
                        p.pos += 1; need_nl = False; hex_mode = False; continue
                    if nt.kind == "OP" and nt.val == "~":
                        p.pos += 1; hex_mode = True; continue
                    if nt.kind == "KW" and nt.val == "TAB":
                        p.pos += 1; self.need_grx_rt = True
                        p.eat("OP", "("); ex = p.parse_expr()
                        if p.match("OP", ","):
                            ey = p.parse_expr(); p.eat("OP", ")")
                            self.gen_expr_as(ex, "INT"); self.emit("    PUSH    HL")
                            self.gen_expr_as(ey, "INT"); self.emit("    POP     DE\n    CALL    RT_TAB_XY")
                        else:
                            p.eat("OP", ")")
                            self.gen_expr_as(ex, "INT"); self.emit("    CALL    RT_TAB_X")
                        hex_mode = False; need_nl = True; continue
                    pe = p.parse_expr()
                    pt = self.infer_type(pe)
                    if pt == "STR":
                        self.gen_expr_as(pe, "STR"); self.emit("    CALL    RT_PRINT_STR")
                    elif pt == "FLT" and not hex_mode:
                        self.gen_expr_as(pe, "FLT"); self.emit("    CALL    RT_FP_PRINT")
                    else:
                        self.gen_expr_as(pe, "INT")
                        self.emit("    CALL    RT_PRINT_HEX" if hex_mode else "    CALL    RT_PRINT_INT")
                    hex_mode = False; need_nl = True
                if need_nl: self.emit("    CALL    RT_PRINT_CRLF")
                continue

            if t.kind == "KW" and t.val == "READ":
                p.pos += 1
                while True:
                    vname = str(p.eat("ID").val)
                    vt = var_type(vname)
                    if p.match("OP", "("):
                        indices: List[Expr] = []
                        while True:
                            indices.append(p.parse_expr())
                            if not p.match("OP", ","): break
                        p.eat("OP", ")")
                        self.gen_array_addr(vname, indices, ln)
                        if vt == "INT":
                            self.emit("    PUSH    HL\n    CALL    RT_READ_INT\n    POP     DE\n    EX      DE, HL\n    LD      (HL), E\n    INC     HL\n    LD      (HL), D")
                        elif vt == "STR":
                            self.req_str = True; self.emit("    EX      DE, HL\n    CALL    RT_READ_STR")
                        else:
                            self.req_float = True; self.emit("    PUSH    HL\n    POP     IX\n    CALL    RT_READ_FLT")
                    else:
                        vsym = self.var_sym(vname)
                        if vt == "INT": self.emit(f"    CALL    RT_READ_INT\n    LD      ({vsym}), HL")
                        elif vt == "STR": self.req_str = True; self.emit(f"    LD      DE, {vsym}\n    CALL    RT_READ_STR")
                        else: self.req_float = True; self.emit(f"    LD      IX, {vsym}\n    CALL    RT_READ_FLT")
                    if not p.match("OP", ","): break
                continue

            if t.kind == "KW" and t.val == "RESTORE":
                p.pos += 1
                if p.peek() and p.peek().kind == "NUM": self.emit(f"    LD      HL, DATA_L{int(p.eat('NUM').val)}")
                else: self.emit("    LD      HL, DATA_START")
                self.emit("    LD      (RT_DATA_PTR), HL"); continue

            if t.kind == "KW" and t.val == "CALL":
                p.pos += 1; self.gen_expr_as(p.parse_expr(), "INT"); self.emit("    CALL    RT_CALL_HL"); continue
            # CLOSE#ch% (0 cierra todos los canales 1..7)
            if t.kind == "KW" and t.val == "CLOSE":
                p.pos += 1; self.req_io = True
                p.eat("OP", "#")
                self.gen_expr_as(p.parse_expr(), "INT")
                self.emit("    CALL    RT_CLOSE")
                continue

            # BPUT#ch%, byte_o_str [;]
            if t.kind == "KW" and t.val == "BPUT":
                p.pos += 1; self.req_io = True
                p.eat("OP", "#")
                ech = p.parse_expr()
                p.eat("OP", ",")
                ev = p.parse_expr()
                no_lf = p.match("OP", ";")
                vt = self.infer_type(ev)
                self.gen_expr_as(ech, "INT")
                self.emit("    PUSH    HL")
                if vt == "STR":
                    self.gen_expr_as(ev, "STR")
                    self.emit(f"    POP     DE\n    LD      A, {0 if no_lf else 1}\n    CALL    RT_BPUT_STR")
                else:
                    self.gen_expr_as(ev, "INT")
                    self.emit("    POP     DE\n    CALL    RT_BPUT")
                continue

            # PTR#ch% = pos%
            if t.kind == "KW" and t.val == "PTR":
                p.pos += 1; self.req_io = True
                p.eat("OP", "#")
                ech = p.parse_primary()
                p.eat("OP", "=")
                epos = p.parse_expr()
                self.gen_expr_as(ech, "INT")
                self.emit("    PUSH    HL")
                self.gen_expr_as(epos, "INT")
                self.emit("    POP     DE\n    CALL    RT_PUTPTR")
                continue

            if t.kind == "KW" and t.val == "END":
                p.pos += 1; self.emit("    JP      RT_EXIT"); continue

            if t.kind == "OP" and t.val in ("?", "!", "$"):
                ind_op = str(p.eat("OP").val)
                e_addr = p.parse_primary(); p.eat("OP", "="); e_val = p.parse_expr()
                if ind_op == "$":
                    self.req_str = True
                    self.gen_expr_as(e_addr, "INT"); self.emit("    PUSH    HL")
                    self.gen_expr_as(e_val, "STR"); self.emit("    POP     DE\n    CALL    RT_STR_TO_CR")
                elif isinstance(e_addr, Num):
                    self.gen_expr_as(e_val, "INT")
                    if ind_op == "?": self.emit(f"    LD      A, L\n    LD      ({z80_hex16(e_addr.val)}), A")
                    else: self.emit(f"    LD      ({z80_hex16(e_addr.val)}), HL")
                else:
                    self.gen_expr_as(e_addr, "INT"); self.emit("    PUSH    HL")
                    self.gen_expr_as(e_val, "INT"); self.emit("    POP     DE")
                    if ind_op == "?": self.emit("    LD      A, L\n    LD      (DE), A")
                    else: self.emit("    EX      DE, HL\n    LD      (HL), E\n    INC     HL\n    LD      (HL), D")
                continue

            if t.kind == "ID":
                name = str(p.eat("ID").val)
                if p.match("OP", "("):
                    indices = []
                    while True:
                        indices.append(p.parse_expr())
                        if not p.match("OP", ","): break
                    p.eat("OP", ")"); p.eat("OP", "="); e_val = p.parse_expr()
                    at = var_type(name)
                    self.gen_array_addr(name, indices, ln)
                    self.emit("    PUSH    HL")
                    if at == "INT":
                        self.gen_expr_as(e_val, "INT")
                        self.emit("    POP     DE\n    EX      DE, HL\n    LD      (HL), E\n    INC     HL\n    LD      (HL), D")
                    elif at == "STR":
                        self.gen_expr_as(e_val, "STR"); self.emit("    POP     DE\n    CALL    RT_STR_CPY")
                    else:
                        self.gen_expr_as(e_val, "FLT"); self.emit("    POP     IX\n    CALL    RT_FP_STORE")
                    continue
                if p.peek() and p.peek().kind == "OP" and p.peek().val in ("?", "!"):
                    ind_op = str(p.eat("OP").val)
                    e_off = p.parse_primary(); p.eat("OP", "="); e_val = p.parse_expr()
                    self.emit(f"    LD      HL, ({self.var_sym(name)})")
                    if isinstance(e_off, Num) and s16(e_off.val) == 0: pass
                    elif isinstance(e_off, Num): self.emit(f"    LD      DE, {z80_hex16(e_off.val)}\n    ADD     HL, DE")
                    else:
                        self.emit("    PUSH    HL"); self.gen_expr_as(e_off, "INT"); self.emit("    POP     DE\n    ADD     HL, DE")
                    self.emit("    PUSH    HL"); self.gen_expr_as(e_val, "INT"); self.emit("    POP     DE")
                    if ind_op == "?": self.emit("    LD      A, L\n    LD      (DE), A")
                    else: self.emit("    EX      DE, HL\n    LD      (HL), E\n    INC     HL\n    LD      (HL), D")
                    continue
                p.eat("OP", "="); e_val = p.parse_expr()
                vt = var_type(name); vsym = self.var_sym(name)
                if vt == "INT": self.gen_expr_as(e_val, "INT"); self.emit(f"    LD      ({vsym}), HL")
                elif vt == "FLT": self.gen_expr_as(e_val, "FLT"); self.emit(f"    LD      IX, {vsym}\n    CALL    RT_FP_STORE")
                else: self.gen_expr_as(e_val, "STR"); self.emit(f"    LD      DE, {vsym}\n    CALL    RT_STR_CPY")
                continue

            raise SyntaxError(f"Linea {ln}: sentencia no soportada: {t}")

    def _split_if_else(self, toks: List[Tok]) -> Tuple[List[Tok], List[Tok]]:
        depth = 0
        for i, tk in enumerate(toks):
            if tk.kind == "KW" and tk.val == "IF": depth += 1
            elif tk.kind == "KW" and tk.val == "ELSE":
                if depth == 0: return toks[:i], toks[i + 1 :]
                depth -= 1
        return toks, []

    def compile_file(self, src_path: str) -> str:
        self.lines = self.load_source(src_path)
        self.prescan()

        body_out: List[str] = []
        saved_out = self.out
        self.out = body_out

        skipping_dead: Union[bool, str] = False
        for ln, body in self.lines:
            if body.strip().startswith("[") or self.in_asm:
                self.in_asm = True
                raw_s = body.strip()
                if raw_s.startswith("["):
                    raw_s = re.sub(r"^\[\s*OPT\s+[^\s:\]]+\s*:?", "", raw_s, flags=re.IGNORECASE).strip()
                if "]" in raw_s:
                    before, after = raw_s.split("]", 1)
                    if before.strip(): self.emit("    " + convert_bbc_asm_line(before))
                    self.in_asm = False
                    if after.strip().lstrip(":"):
                        self.compile_stmts(tokenize_expr_line(after.strip().lstrip(":"), ln), ln)
                elif raw_s:
                    self.emit("    " + convert_bbc_asm_line(raw_s))
                continue

            toks = tokenize_expr_line(body, ln)
            if not toks:
                continue

            if toks[0].kind == "KW" and toks[0].val == "DEF" and len(toks) >= 3:
                key = ("FN:" if toks[1].val == "FN" else "PROC:") + str(toks[2].val)
                if not self.procs[key].called:
                    is_single_fn = key.startswith("FN:") and any(t.kind == "OP" and t.val == "=" for t in toks)
                    skipping_dead = False if is_single_fn else ("FN" if key.startswith("FN:") else "PROC")
                    self.emit(f"; [Eliminado codigo muerto: {key}]")
                    continue
                skipping_dead = False
            if skipping_dead:
                if skipping_dead == "FN":
                    if toks[0].kind == "OP" and toks[0].val == "=": skipping_dead = False
                elif any(t.kind == "KW" and t.val == "ENDPROC" for t in toks):
                    skipping_dead = False
                continue

            if ln in self.line_targets:
                self.emit(f"LINE_{ln}:")
            if not (toks[0].kind == "KW" and toks[0].val == "DATA"):
                self.emit(f"    ; [{ln}] {body.encode('ascii', 'replace').decode('ascii')}")
            self.compile_stmts(toks, ln)

        data_asm: List[str] = ["DATA_START:"]
        for ln, items in self.data_entries:
            if ln in self.restore_targets:
                data_asm.append(f"DATA_L{ln}:")
            for tag, val in items:
                if tag == "INT":
                    data_asm.append(f"    DEFB    0\n    DEFW    {z80_hex16(int(val))}")
                elif tag == "STR":
                    slbl = self.add_str(str(val))
                    data_asm.append(f"    DEFB    1\n    DEFW    {slbl}")
                elif tag == "FLT":
                    flbl = self.add_flt(float(val))
                    data_asm.append(f"    DEFB    2\n    DEFW    {flbl}")

        self.out = saved_out
        asm: List[str] = [
            "; ==============================================================================",
            f"; Generado automaticamente por bbc2z80.py v0.7 desde {os.path.basename(src_path)}",
            "; Ensamblar con: z88dk-z80asm -b -m -oPROGRAM.COM salida.asm",
            "; ==============================================================================",
            "",
            "    ORG     0100h",
            "",
            f"REQ_GRX     EQU {1 if self.req_grx else 0}",
            f"REQ_SOUND   EQU {1 if self.req_sound else 0}",
            f"REQ_PPI     EQU {1 if self.req_ppi else 0}",
            f"REQ_AGX     EQU {1 if self.req_agx else 0}",
            f"REQ_TTX     EQU {1 if self.req_ttx else 0}",
            f"REQ_STR     EQU {1 if self.req_str else 0}",
            f"REQ_FLOAT   EQU {1 if self.req_float else 0}",
            f"REQ_IO      EQU {1 if self.req_io else 0}",
            f"REQ_NET     EQU {1 if self.req_net else 0}",
            f"STR_SIZE    EQU {self.str_size}",
            "",
            "    CALL    RT_INIT",
            "    LD      HL, DATA_START",
            "    LD      (RT_DATA_PTR), HL",
            "    JP      PROG_START",
            "",
            '    INCLUDE "runtime.asm"',
        ]
        if self.dims:
            asm.append("")
            asm.append("; --- Buffers DIM estaticos (en Pagina 0: visibles para drivers EXTBIO en Pagina 1) ---")
            for bsym, size in sorted(self.dims.items()):
                asm.append(f"{bsym}:    DEFS {size}, 0")
            asm.append("")
        if self.req_net:
            asm.append('    INCLUDE "runtime_net.asm"')
        if self.req_grx or self.need_grx_rt:
            asm.append('    INCLUDE "runtime_grx.asm"')
        if self.req_io:
            asm.append('    INCLUDE "runtime_io.asm"')
            if not self.req_net:
                asm.extend([
                    "",
                    "; --- Stubs sin red (REQ_NET = 0) ---",
                    "RT_NET_TRY_OPEN:",
                    "    OR      A",
                    "    RET",
                    "RT_NET_BGET:",
                    "RT_NET_EXT:",
                    "    LD      HL, 0",
                    "    RET",
                    "RT_NET_BGET_RAW:",
                    "    XOR     A",
                    "    SCF",
                    "    RET",
                    "RT_NET_EOF:",
                    "    LD      HL, 0FFFFh",
                    "    RET",
                    "RT_NET_BPUT:",
                    "RT_NET_BPUT_STR:",
                    "RT_NET_CLOSE:",
                    "RT_NET_SHUT_ALL:",
                    "    RET",
                ])
        else:
            asm.append("RT_IO_SHUT_ALL:")
            asm.append("    RET")
        if self.req_str:
            asm.append('    INCLUDE "runtime_str.asm"')
        if self.req_gets_file:
            asm.extend([
                "",
                "; RT_GETS_FILE: HL = canal (1..7 disco, 128..129 red) -> HL = linea (sin CR, corta en LF/NUL/EOF)",
                "RT_GETS_FILE:",
                "    LD      A, H",
                "    OR      A",
                "    JR      NZ, RT_GF_DISK",
                "    BIT     7, L",
                "    JR      Z, RT_GF_DISK",
                "    LD      A, L",
                "    LD      (RT_IO_H), A",
                "    CALL    RT_STR_ALLOC",
                "    LD      (RT_STMP_PTR), HL",
                "    LD      B, STR_SIZE - 1",
                "RT_GF_NLP:",
                "    PUSH    HL",
                "    PUSH    BC",
                "    LD      A, (RT_IO_H)",
                "    LD      B, A",
                "    CALL    RT_NET_BGET_RAW",
                "    POP     BC",
                "    POP     HL",
                "    JR      C, RT_GF_END",
                "    OR      A",
                "    JR      Z, RT_GF_END",
                "    CP      0Ah",
                "    JR      Z, RT_GF_END",
                "    CP      0Dh",
                "    JR      Z, RT_GF_NLP",
                "    LD      (HL), A",
                "    INC     HL",
                "    DJNZ    RT_GF_NLP",
                "    JR      RT_GF_END",
                "RT_GF_DISK:",
                "    CALL    RT_IO_FINDH",
                "    JR      NZ, RT_GF_OK",
                "    CALL    RT_STR_ALLOC",
                "    LD      (HL), 0",
                "    RET",
                "RT_GF_OK:",
                "    LD      A, B",
                "    LD      (RT_IO_H), A",
                "    CALL    RT_STR_ALLOC",
                "    LD      (RT_STMP_PTR), HL",
                "    LD      B, STR_SIZE - 1",
                "RT_GF_LP:",
                "    PUSH    HL",
                "    PUSH    BC",
                "    LD      A, (RT_IO_H)",
                "    LD      B, A",
                "    LD      DE, RT_IO_BYTE",
                "    LD      HL, 1",
                "    LD      C, DOS_READ",
                "    CALL    RT_DOS2_CALL",
                "    LD      C, A",
                "    LD      A, H",
                "    OR      L",
                "    POP     DE",
                "    POP     HL",
                "    LD      B, D",
                "    OR      A",
                "    JR      Z, RT_GF_END",
                "    LD      A, C",
                "    OR      A",
                "    JR      NZ, RT_GF_END",
                "    LD      A, (RT_IO_BYTE)",
                "    OR      A",
                "    JR      Z, RT_GF_END",
                "    CP      0Ah",
                "    JR      Z, RT_GF_END",
                "    CP      0Dh",
                "    JR      Z, RT_GF_LP",
                "    LD      (HL), A",
                "    INC     HL",
                "    DJNZ    RT_GF_LP",
                "RT_GF_END:",
                "    LD      (HL), 0",
                "    LD      HL, (RT_STMP_PTR)",
                "    RET",
            ])
        if self.req_float:
            asm.append('    INCLUDE "runtime_fp.asm"')
            asm.append('    INCLUDE "math.asm"')

        asm.extend([
            "",
            "; ==============================================================================",
            "; CODIGO COMPILADO",
            "; ==============================================================================",
            "PROG_START:",
        ])
        asm.extend(body_out)
        asm.append("    JP      RT_EXIT")
        asm.append("")

        if self.strings:
            asm.append("; --- Cadenas literales ---")
            for s, slbl in self.strings.items():
                parts: List[str] = []
                for ch in s:
                    if ch == '"': parts.append("34")
                    elif ord(ch) < 32 or ord(ch) > 126: parts.append(str(ord(ch)))
                    else:
                        if parts and parts[-1].startswith('"'): parts[-1] = parts[-1][:-1] + ch + '"'
                        else: parts.append(f'"{ch}"')
                parts.append("0")
                asm.append(f"{slbl}:    DEFM " + ", ".join(parts))
            asm.append("")

        if self.floats:
            asm.append("; --- Constantes flotantes 40-bit (formato FPP R.T. Russell) ---")
            for b5, flbl in self.floats.items():
                asm.append(f"{flbl}:    DEFB " + ", ".join(z80_hex8(b) for b in b5))
            asm.append("")

        asm.append("; --- Tabla DATA (3 bytes/item: tag 0=INT 1=STR 2=FLT + DEFW) ---")
        asm.extend(data_asm)
        asm.append("")

        if self.int_vars:
            asm.append("; --- Variables enteras 16-bit ---")
            for name in sorted(self.int_vars): asm.append(f"V_{safe_sym(name)}:    DEFW 0")
            asm.append("")
        if self.flt_vars:
            asm.append("; --- Variables flotantes 40-bit ---")
            for name in sorted(self.flt_vars): asm.append(f"F_{safe_sym(name)}:    DEFS 5, 0")
            asm.append("")
        if self.str_vars:
            asm.append(f"; --- Variables string ({self.str_size} bytes cada una) ---")
            for name in sorted(self.str_vars): asm.append(f"S_{safe_sym(name)}:    DEFS {self.str_size}, 0")
            asm.append("")
        if self.arrays:
            asm.append("; --- Arrays estaticos 1D / 2D ---")
            for name in sorted(self.arrays):
                ai = self.arrays[name]
                elems = (ai.dims[0] + 1) * (ai.dims[1] + 1 if len(ai.dims) == 2 else 1)
                esz = 2 if ai.typ == "INT" else (5 if ai.typ == "FLT" else self.str_size)
                asm.append(f"{ai.sym}:    DEFS {elems * esz}, 0    ; {ai.name}({','.join(map(str, ai.dims))})")
            asm.append("")


        return "\n".join(asm) + "\n"


def main() -> None:
    ap = argparse.ArgumentParser(description="Compila BBC BASIC (.BAS) a z88dk-z80asm (.ASM)")
    ap.add_argument("input", help="Archivo fuente BBC BASIC (.BAS)")
    ap.add_argument("-o", "--output", help="Archivo de salida .asm")
    ap.add_argument("--fast-div", action="store_true", help="Usar SRA/RR para DIV por potencias de 2")
    ap.add_argument("--keep-all", action="store_true", help="No eliminar PROC/FN sin usar")
    ap.add_argument("--str-size", type=int, default=80, help="Tamano de buffer por string (defecto 80)")
    ap.add_argument("--net", action="store_true", help="Forzar inclusion de runtime_net.asm (UNAPI TCP/UDP)")
    ap.add_argument("--ttx", action="store_true", help="Forzar comprobacion de TTX.LIB (ID 154) al arranque")
    ap.add_argument("--detokenize", action="store_true", help="Exportar archivo .BBC/.LIB tokenizado a ASCII (.BAS)")
    args = ap.parse_args()

    if args.detokenize:
        with open(args.input, "rb") as f:
            raw = f.read()
        if not is_tokenized_bbc(raw):
            raise SystemExit(f"'{args.input}' no parece ser un archivo BBC BASIC tokenizado binario.")
        txt = detokenize_bbc(raw)
        out_path = args.output or os.path.splitext(args.input)[0] + ".BAS"
        with open(out_path, "w", encoding="latin-1", newline="\n") as f:
            f.write(txt)
        print(f"OK (detokenizado) -> {out_path} ({len(txt.splitlines())} lineas)")
        return

    out_path = args.output or os.path.splitext(args.input)[0] + ".asm"
    comp = BBCCompiler(fast_div=args.fast_div, keep_all=args.keep_all, str_size=args.str_size, force_net=args.net, force_ttx=args.ttx)
    asm = comp.compile_file(args.input)
    with open(out_path, "w", encoding="ascii", newline="\n") as f:
        f.write(asm)
    dim_total = sum(comp.dims.values())
    print(
        f"OK -> {out_path} ({len(asm.splitlines())} lineas | "
        f"GRX={int(comp.req_grx)} SND={int(comp.req_sound)} PPI={int(comp.req_ppi)} "
        f"AGX={int(comp.req_agx)} TTX={int(comp.req_ttx)} STR={int(comp.req_str)} FLT={int(comp.req_float)} "
        f"IO={int(comp.req_io)} NET={int(comp.req_net)} | DIM_P0={dim_total}B)"
    )
    if dim_total > 12000:
        print(f"AVISO: los buffers DIM ({dim_total} B) pueden cruzar 4000h (Pagina 1) y quedar ocultos a drivers EXTBIO.")


if __name__ == "__main__":
    main()
