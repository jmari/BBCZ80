#!/usr/bin/env python3
"""
train_trigrams.py — Multilingual Trigram Classifier Trainer for MSX2 BBC BASIC V5
Generates 4,096-byte nibble-packed weight tables (WG_ES.BIN, WG_EN.BIN, ...)
compatible with TRIGRAM.BBC v3.1 (512 buckets x 16 intents x signed 4-bit [-8..+7]).

Usage:
    python3 train_trigrams.py            # generates WG_ES.BIN and WG_EN.BIN
    python3 train_trigrams.py ES         # generates only WG_ES.BIN
"""
import sys, random

INTENTS = [
    "coger", "soltar", "examinar", "abrir",
    "forzar", "cortar", "quemar", "insertar",
    "usar", "hablar", "ir", "empujar",
    "tirar", "combinar", "dar", "inventario",
]

LEXICONS = {
    "ES": {
        0: [ # coger
            "coge", "coger", "cojo", "coja", "cojas", "toma", "tomar", "tome",
            "agarra", "agarrar", "agarre", "recoge", "recoger", "recoja", "pilla", "pillar",
            "apropia", "lleva", "llevar", "llevate", "roba", "robar", "sustrae", "captura",
            "atrapa", "atrapar", "alza", "alzar", "levanta", "levantar", "obten", "obtener",
            "saca", "sacar", "saque", "extrae", "extraer", "cosecha",
        ],
        1: [ # soltar
            "suelta", "soltar", "suelte", "deja", "dejar", "deje", "abandona", "abandonar",
            "deposita", "depositar", "posa", "posar", "deshazte", "descarta", "descartar",
            "descarga", "descargar", "libera", "liberar", "apoya", "apoyar", "baja",
        ],
        2: [ # examinar
            "examina", "examinar", "examine", "mira", "mirar", "mire", "observa", "observar",
            "inspecciona", "inspeccionar", "revisa", "revisar", "lee", "leer", "lea",
            "ojea", "ojear", "estudia", "estudiar", "analiza", "analizar", "investiga", "investigar",
            "registra", "registrar", "busca", "buscar", "explora", "explorar", "contempla", "ver",
            "chequea", "comprueba", "comprobar", "escudrina", "fisga", "curiosea", "detalla",
        ],
        3: [ # abrir
            "abre", "abrir", "abra", "abro", "destapa", "destapar", "desbloquea", "desbloquear",
            "descorre", "descorrer", "descubre", "descubrir", "desatranca", "desatrancar",
            "desabrocha", "desabrochar", "despliega", "desplegar", "entreabre", "entreabrir", "abrid",
        ],
        4: [ # forzar
            "fuerza", "forzar", "fuerce", "fuerzo", "apalanca", "apalancar", "apalanque",
            "revienta", "reventar", "reviente", "rompe", "romper", "rompa", "quiebra", "quebrar",
            "destroza", "destrozar", "deseraja", "descerraja", "descerrajar", "fractura", "fracturar",
            "parte", "partir", "astilla", "astillar", "machaca", "machacar", "golpea", "golpear",
            "arranca", "arrancar", "arranque", "desclava", "desclavar", "violenta", "violentar",
        ],
        5: [ # cortar
            "corta", "cortar", "corte", "corto", "rasga", "rasgar", "raja", "rajar",
            "rebana", "rebanar", "serrucha", "serruchar", "sierra", "serrar", "taja", "tajar",
            "secciona", "seccionar", "trocea", "trocear", "pica", "picar", "poda", "podar",
            "cercena", "cercenar", "desgarra", "desgarrar", "acuchilla", "navajea", "desata", "desatar",
        ],
        6: [ # quemar
            "quema", "quemar", "queme", "quemo", "enciende", "encender", "encienda",
            "prende", "prender", "prenda", "calienta", "calentar", "caliente", "incinera",
            "incinerar", "incendia", "incendiar", "abrasa", "abrasar", "chamusca",
            "chamuscar", "tuesta", "tostar", "derrite", "derretir", "funde", "fundir",
            "flamea", "flamear", "ilumina", "iluminar", "alumbra", "alumbrar", "asa", "asar",
        ],
        7: [ # insertar
            "inserta", "insertar", "inserte", "mete", "meter", "meta", "introduce", "introducir",
            "introduzca", "pon", "poner", "ponga", "encaja", "encajar", "encaje", "coloca",
            "colocar", "coloque", "guarda", "guardar", "guarde", "enchufa", "enchufar",
            "acopla", "acoplar", "clava", "clavar", "hunde", "hundir", "embute", "embutir",
            "ingresa", "ingresar",
        ],
        8: [ # usar
            "usa", "usar", "use", "uso", "utiliza", "utilizar", "utilice", "emplea", "emplear",
            "acciona", "accionar", "accione", "activa", "activar", "active", "opera", "operar",
            "maneja", "manejar", "aplica", "aplicar", "aplique", "pulsa", "pulsar", "toca",
            "tocar", "prueba", "probar", "ejecuta", "ejecutar", "manipula", "manipular",
        ],
        9: [ # hablar
            "habla", "hablar", "hable", "hablo", "conversa", "conversar", "charla", "charlar",
            "pregunta", "preguntar", "pregunte", "interroga", "interrogar", "saluda", "saludar",
            "dialoga", "dialogar", "comenta", "comentar", "consulta", "consultar", "llama",
            "llamar", "grita", "gritar", "susurra", "susurrar", "platica", "platicar",
        ],
        10: [ # ir
            "ir", "ve", "vete", "voy", "vaya", "camina", "caminar", "anda", "andar",
            "avanza", "avanzar", "sigue", "seguir", "entra", "entrar", "sal", "salir",
            "sube", "subir", "baja", "bajar", "trepa", "trepar", "escala", "escalar",
            "cruza", "cruzar", "atraviesa", "atravesar", "dirigete", "corre", "correr",
            "marcha", "marchar", "accede", "acceder",
        ],
        11: [ # empujar
            "empuja", "empujar", "empuje", "empujo", "mueve", "mover", "mueva", "muevo",
            "aparta", "apartar", "aparte", "desplaza", "desplazar", "presiona", "presionar",
            "aprieta", "apretar", "oprime", "oprimir", "desliza", "deslizar",
            "impulsa", "impulsar", "voltea", "voltear", "tumba", "tumbar", "inclina", "inclinar",
            "rueda", "rodar", "gira", "girar", "rota", "rotar",
        ],
        12: [ # tirar
            "tira", "tirar", "tire", "tiro", "jala", "jalar", "jale", "hala", "halar",
            "arrastra", "arrastrar", "arrastre", "estira", "estirar", "lanza", "lanzar",
            "arroja", "arrojar", "avienta", "aventar", "remolca", "remolcar", "tensa", "tensar",
            "tironea", "tironear", "succiona",
        ],
        13: [ # combinar
            "combina", "combinar", "combine", "junta", "juntar", "junte", "une", "unir",
            "mezcla", "mezclar", "ata", "atar", "ate", "amarra", "amarrar",
            "enlaza", "enlazar", "ensambla", "ensamblar", "monta", "montar", "construye",
            "construir", "fabrica", "fabricar", "crea", "crear", "fusiona", "fusionar",
            "pega", "pegar", "anuda", "anudar", "suelda", "soldar", "vincula", "vincular",
        ],
        14: [ # dar
            "da", "dar", "dame", "dale", "entrega", "entregar", "entregue",
            "ofrece", "ofrecer", "ofrezca", "pasa", "pasar", "pasame", "regala", "regalar",
            "cede", "ceder", "presta", "prestar", "dona", "donar", "alcanza", "alcanzar",
            "devuelve", "devolver", "muestra", "mostrar", "ensena", "ensenar", "otorga",
        ],
        15: [ # inventario
            "inventario", "inv", "equipo", "equipamiento", "mochila", "bolsillos", "bolsillo",
            "objetos", "pertenencias", "posesiones", "llevo", "cargo", "tengo", "bolsa",
            "zurron", "alforjas", "enseres", "bienes",
        ],
    },
    "EN": {
        0: [ # take
            "take", "get", "grab", "pick", "pickup", "collect", "acquire", "fetch",
            "carry", "hold", "obtain", "seize", "snatch", "steal", "gather", "lift",
            "keep", "pocket", "claim", "capture", "catch", "retrieve", "extract",
        ],
        1: [ # drop
            "drop", "leave", "discard", "release", "abandon", "dump", "setdown",
            "putdown", "unload", "deposit", "lay", "ditch", "chuck", "toss",
        ],
        2: [ # examine
            "examine", "exam", "look", "inspect", "read", "check", "view", "watch",
            "study", "observe", "search", "investigate", "scan", "peek", "peer",
            "scrutinize", "explore", "describe", "see", "glimpse", "peruse", "survey",
        ],
        3: [ # open
            "open", "unlock", "unseal", "uncover", "unfasten", "unlatch", "unbolt",
            "unfold", "unscrew", "unplug", "unzip", "uncork", "part", "expose",
        ],
        4: [ # force
            "force", "pry", "prise", "lever", "break", "smash", "crack", "bash",
            "shatter", "bust", "wreck", "jimmy", "crowbar", "hammer", "hit", "strike",
            "kick", "ram", "snap", "rip", "tear", "wrench", "splinter", "crush",
        ],
        5: [ # cut
            "cut", "slice", "slash", "chop", "sever", "saw", "carve", "trim",
            "snip", "clip", "hack", "dice", "shred", "slit", "incise", "shear", "untie",
        ],
        6: [ # burn
            "burn", "light", "ignite", "heat", "warm", "scorch", "torch", "kindle",
            "setfire", "fire", "melt", "roast", "toast", "char", "incinerate",
            "blaze", "spark", "illuminate", "flare", "cook",
        ],
        7: [ # insert
            "insert", "put", "place", "stuff", "stick", "fit", "slot", "plug",
            "embed", "tuck", "stow", "store", "pack", "pour", "inject", "dropin",
            "pushin", "wedge", "mount", "socket",
        ],
        8: [ # use
            "use", "utilize", "apply", "operate", "activate", "trigger", "engage",
            "flip", "toggle", "switch", "touch", "tap", "try", "work", "manipulate",
            "employ", "run", "test", "invoke",
        ],
        9: [ # talk
            "talk", "speak", "chat", "ask", "greet", "say", "converse",
            "question", "interrogate", "consult", "shout", "yell", "whisper",
            "hail", "address", "reply", "answer", "call",
        ],
        10: [ # go
            "go", "walk", "move", "head", "travel", "enter", "exit", "climb",
            "ascend", "descend", "step", "cross", "proceed", "advance",
            "venture", "hike", "crawl", "jump", "leap", "swim",
        ],
        11: [ # push
            "push", "shove", "press", "slide", "shift", "nudge", "heave", "budge",
            "roll", "tilt", "tip", "turn", "twist", "rotate", "spin", "lean",
            "depress", "squeeze", "thrust", "poke",
        ],
        12: [ # pull
            "pull", "yank", "tug", "drag", "haul", "draw", "tow",
            "throw", "hurl", "fling", "pitch", "cast", "stretch", "reel",
        ],
        13: [ # combine
            "combine", "join", "merge", "mix", "tie", "bind", "attach", "connect",
            "link", "assemble", "craft", "build", "make", "fasten", "glue", "tape",
            "weld", "fuse", "knot", "pair", "blend", "couple", "fix",
        ],
        14: [ # give
            "give", "hand", "offer", "pass", "deliver", "present", "gift", "lend",
            "grant", "show", "feed", "donate", "transfer", "trade", "bestow", "yield",
        ],
        15: [ # inventory
            "inventory", "inv", "items", "gear", "pack", "backpack", "bag", "pockets",
            "belongings", "possessions", "equipment", "carrying", "holding", "stuff",
        ],
    },
}

NEGATIVES = {
    "ES": [
        "hola", "adios", "caja", "barra", "hierro", "llave", "vitrina", "rubi",
        "estatua", "cuerda", "floyd", "robot", "piedra", "puerta", "pared", "techo",
        "suelo", "mesa", "silla", "ventana", "cristal", "madera", "fuego", "agua",
        "pergamino", "mechero", "pedestal", "sotano", "galeria", "camara", "norte",
        "sur", "este", "oeste", "arriba", "abajo", "dentro", "fuera", "gracias",
        "porfavor", "ayuda", "nada", "algo", "cosa", "cosas", "perro", "gato",
        "casa", "arbol", "cielo", "sol", "luna", "estrella", "tiempo", "musica",
        "libro", "carta", "oro", "plata", "moneda", "cofre", "baul", "navaja",
        "cuchillo", "espada", "escudo", "casco", "botella", "copa", "vaso",
        "zzzzz", "asdfg", "qwerty", "blabla", "patata", "tomate", "elefante",
        "ordenador", "teclado", "pantalla", "raton", "numero", "cuatro", "cinco",
        "verde", "azul", "rojo", "negro", "blanco", "grande", "pequeno", "viejo",
    ],
    "EN": [
        "hello", "goodbye", "crate", "box", "iron", "bar", "key", "brass",
        "case", "glass", "ruby", "gem", "statue", "stone", "rope", "floyd",
        "robot", "door", "wall", "ceiling", "floor", "table", "chair", "window",
        "wood", "water", "scroll", "paper", "lighter", "pedestal", "cellar",
        "basement", "gallery", "chamber", "vault", "north", "south", "east",
        "west", "up", "down", "inside", "outside", "thanks", "please", "help",
        "nothing", "something", "thing", "dog", "cat", "house", "tree",
        "sky", "sun", "moon", "star", "time", "music", "book", "letter", "gold",
        "silver", "coin", "chest", "knife", "sword", "shield", "helmet", "bottle",
        "zzzzz", "asdfg", "qwerty", "blabla", "potato", "tomato", "elephant",
        "computer", "keyboard", "screen", "mouse", "number", "four", "five",
        "green", "blue", "red", "black", "white", "large", "small", "ancient",
    ],
}

def trigram_hashes(word):
    s = f" {word.lower()} "
    codes = [ord(c) for c in s]
    return [((codes[i] * 31 + codes[i + 1]) * 31 + codes[i + 2]) & 511 for i in range(len(codes) - 2)]

def train_language(lang_code, out_dir="."):
    rng = random.Random(42 if lang_code == "ES" else 1337)
    lex = LEXICONS[lang_code]
    negs = NEGATIVES[lang_code]

    # Build positive + typo + negative training set
    pos_exact = []
    pos_typos = []
    for cls, words in lex.items():
        for w in words:
            pos_exact.append((w, cls, 2.5))
            if len(w) >= 5:
                p = rng.randint(1, len(w) - 2)
                pos_typos.append((w[:p] + w[p+1:], cls, 0.7))

    neg_samples = [(w, -1, 2.2) for w in negs]
    alpha = "abcdefghijklmnopqrstuvwxyz"
    for _ in range(180):
        ln = rng.randint(3, 9)
        neg_samples.append(("".join(rng.choice(alpha) for _ in range(ln)), -1, 1.0))

    W = [[0.0] * 16 for _ in range(512)]
    all_samples = pos_exact + pos_typos + neg_samples

    # Margin perceptron with dynamic target scaled to word length (handles 2-3 char verbs!)
    for epoch in range(90):
        rng.shuffle(all_samples)
        lr = 0.45 * (0.97 ** epoch)
        for word, y, mult in all_samples:
            hs = trigram_hashes(word)
            if not hs:
                continue
            sc = [0.0] * 16
            for h in hs:
                row = W[h]
                for c in range(16):
                    sc[c] += row[c]

            if y >= 0:
                target_pos = min(18.0, 5.5 * len(hs))
                margin_req = min(10.0, 3.5 * len(hs))
                if sc[y] < target_pos:
                    g = lr * mult / max(1.0, len(hs) ** 0.7)
                    for h in hs:
                        W[h][y] = min(7.4, W[h][y] + g)
                for c in range(16):
                    if c == y:
                        continue
                    if sc[c] > sc[y] - margin_req or sc[c] > 1.0:
                        g = lr * mult / max(1.0, len(hs) ** 0.7)
                        for h in hs:
                            W[h][c] = max(-8.0, W[h][c] - g * 0.85)
                            if sc[c] > sc[y] - margin_req:
                                W[h][y] = min(7.4, W[h][y] + g * 0.35)
            else:
                for c in range(16):
                    if sc[c] > 0.5:
                        g = lr * mult / max(1.0, len(hs) ** 0.7)
                        for h in hs:
                            W[h][c] = max(-8.0, W[h][c] - g * 0.95)

        for h in range(512):
            row = W[h]
            for c in range(16):
                row[c] *= 0.996

    # Quantize to 4-bit signed [-8..+7] and pack 2 nibbles per byte -> 4096 bytes
    blob = bytearray(4096)
    for h in range(512):
        for k in range(8):
            lo = max(-8, min(7, int(round(W[h][2 * k])))) & 0x0F
            hi = max(-8, min(7, int(round(W[h][2 * k + 1])))) & 0x0F
            blob[h * 8 + k] = lo | (hi << 4)

    # Exact TRIGRAM.BBC evaluation
    def eval_word(w):
        sc = [0] * 16
        for h in trigram_hashes(w):
            for k in range(8):
                b = blob[h * 8 + k]
                if b:
                    lo = b & 15
                    if lo > 7: lo -= 16
                    hi = b >> 4
                    if hi > 7: hi -= 16
                    sc[2 * k] += lo
                    sc[2 * k + 1] += hi
        best, sec = 0, 1
        if sc[1] > sc[0]: best, sec = 1, 0
        for c in range(2, 16):
            if sc[c] > sc[best]:
                sec = best; best = c
            elif sc[c] > sc[sec]:
                sec = c
        marg = sc[best] - sc[sec]
        # Exact thresholds in TRIGRAM.BBC v3.1:
        #   conf=0 if best < 6
        #   conf=2 if best >= 10 and marg >= 4
        #   conf=1 otherwise
        if sc[best] < 6: conf = 0
        elif sc[best] >= 10 and marg >= 4: conf = 2
        else: conf = 1
        return best, sc[best], marg, conf

    pos_ok = pos_hi = pos_tot = 0
    for cls, words in lex.items():
        for w in words:
            b, s, m, cf = eval_word(w)
            pos_tot += 1
            if b == cls and cf >= 1:
                pos_ok += 1
                if cf == 2: pos_hi += 1

    neg_rej = 0
    neg_fp = []
    for w in negs:
        b, s, m, cf = eval_word(w)
        if cf == 0: neg_rej += 1
        else: neg_fp.append((w, INTENTS[b], s, m, cf))

    print(f"=== {lang_code} -> WG_{lang_code}.BIN (4096 B) ===")
    print(f"  Verb accuracy   : {pos_ok}/{pos_tot} ({100*pos_ok/pos_tot:.1f}%) | high-conf: {pos_hi}/{pos_tot} ({100*pos_hi/pos_tot:.1f}%)")
    print(f"  NO_VERBO reject : {neg_rej}/{len(negs)} ({100*neg_rej/len(negs):.1f}%)")
    if neg_fp:
        print(f"  False positives : {neg_fp[:6]}")

    out_path = f"{out_dir}/WG_{lang_code}.BIN"
    with open(out_path, "wb") as f:
        f.write(blob)
    return eval_word

if __name__ == "__main__":
    langs = [a.upper() for a in sys.argv[1:]] or ["ES", "EN"]
    for lg in langs:
        train_language(lg, ".")
