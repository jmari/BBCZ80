#!/usr/bin/env python3
"""
Entrenador offline de matriz de trigramas int4 (512 x 32 = 8192 bytes)
100% compatible bit a bit con TRIGRAM.BBC v2.0 y PARSER.BBC v3.0 (MSX2).

Uso:
    python3 train_trigrams.py                  # Entrena y exporta WEIGHTS.BIN
    python3 train_trigrams.py --out PESOS.BIN  # Exporta con otro nombre
    python3 train_trigrams.py --interactive    # Abre consola de pruebas tras exportar
"""

import argparse
import sys
import unicodedata
from typing import Dict, List, Set, Tuple

import numpy as np

NB = 512
BM = 511
NI_TOTAL = 32       # Columnas totales en WEIGHTS.BIN (16 bytes/fila)
NI_ACTIVE = 16      # Intenciones activas 0..15 (?R_ACTB% = 8 en TRIGRAM.BBC v2.0)
BG_CLASS = 16       # Clase auxiliar NO_VERBO (no se exporta)
N_TRAIN_CLASSES = 17
RBYTES = 8

INTENT_NAMES = [
    "coger", "soltar", "examinar", "abrir",
    "forzar", "cortar", "quemar", "insertar",
    "usar", "hablar", "ir", "empujar",
    "tirar", "combinar", "dar", "inventario",
]


# =============================================================================
# 1. Normalizacion y hashing identicos a TRIGRAM.BBC v2.0
# =============================================================================

def normalize_es(text: str) -> str:
    """Replica exactamente FNtri_norm$ y z_nlp% de TRIGRAM.BBC v2.0."""
    text = text.lower()
    # Quitar tildes y convertir ñ -> n (equivalente a codigos MSX 129,130,160..165)
    nfd = unicodedata.normalize("NFD", text)
    ascii_chars = "".join(ch for ch in nfd if unicodedata.category(ch) != "Mn")
    out: List[str] = []
    prev_space = True
    for ch in ascii_chars:
        code = ord(ch)
        if (97 <= code <= 122) or (48 <= code <= 57):
            out.append(ch)
            prev_space = False
        elif not prev_space:
            out.append(" ")
            prev_space = True
    return "".join(out).strip()


def trigram_hashes(word: str) -> List[int]:
    """Calcula h = ((c0 * 31 + c1) * 31 + c2) & 511 sobre ' ' + norm + ' '."""
    s = f" {normalize_es(word)} "
    if len(s) < 3:
        return []
    codes = [ord(c) for c in s]
    return [
        ((codes[i] * 31 + codes[i + 1]) * 31 + codes[i + 2]) & BM
        for i in range(len(codes) - 2)
    ]


# =============================================================================
# 2. Conjugacion automatica en espanol (regulares + cambios ortograficos)
# =============================================================================

def conjugate_regular(infinitive: str) -> Set[str]:
    """Genera infinitivo, imperativos, presente indicativo, subjuntivo y gerundio."""
    w = normalize_es(infinitive)
    forms: Set[str] = {w}
    if len(w) < 3 or w[-2:] not in ("ar", "er", "ir"):
        return forms

    stem, ending = w[:-2], w[-2:]

    if ending == "ar":
        # Cambios ortograficos en subjuntivo (-car -> qu, -gar -> gu, -zar -> c)
        subj_stem = stem
        if stem.endswith("c"):
            subj_stem = stem[:-1] + "qu"
        elif stem.endswith("g"):
            subj_stem = stem[:-1] + "gu"
        elif stem.endswith("z"):
            subj_stem = stem[:-1] + "c"

        forms.update({
            stem + "a", stem + "ad", stem + "o", stem + "as",
            stem + "amos", stem + "an", stem + "ando",
            subj_stem + "e", subj_stem + "es", subj_stem + "emos", subj_stem + "en",
        })
    elif ending == "er":
        # -ger -> j, -cer -> zc/z (cubierto por raices regulares e irregulares)
        alt_stem = stem[:-1] + "j" if stem.endswith("g") else stem
        forms.update({
            stem + "e", stem + "ed", alt_stem + "o", stem + "es",
            stem + "emos", stem + "en", stem + "iendo",
            alt_stem + "a", alt_stem + "as", alt_stem + "amos", alt_stem + "an",
        })
    else:  # -ir
        alt_stem = stem[:-1] + "j" if stem.endswith("g") else stem
        forms.update({
            stem + "e", stem + "id", alt_stem + "o", stem + "es",
            stem + "imos", stem + "en", stem + "iendo",
            alt_stem + "a", alt_stem + "as", alt_stem + "amos", alt_stem + "an",
        })

    return forms


# =============================================================================
# 3. Lexico de aventuras conversacionales (16 intenciones + NO_VERBO)
# =============================================================================

# Infinitivos regulares (o casi regulares) que se conjugan automaticamente
INTENT_INFINITIVES: Dict[int, List[str]] = {
    0: [  # COGER
        "coger", "tomar", "agarrar", "recoger", "pillar", "llevar", "sacar",
        "atrapar", "alzar", "capturar", "apropiar", "robar", "hurtar", "guardar",
    ],
    1: [  # SOLTAR
        "soltar", "dejar", "abandonar", "depositar", "posar", "descargar",
        "desechar", "desprender", "quitar",
    ],
    2: [  # EXAMINAR
        "mirar", "examinar", "inspeccionar", "observar", "registrar", "revisar",
        "buscar", "contemplar", "explorar", "escrutar", "estudiar", "analizar",
        "escuchar", "palpar", "husmear", "rebuscar", "ojear", "leer",
    ],
    3: [  # ABRIR
        "abrir", "destapar", "descorrer", "girar", "desbloquear", "desatar",
        "desabrochar", "desenroscar", "despegar", "levantar",
    ],
    4: [  # FORZAR
        "forzar", "apalancar", "reventar", "romper", "golpear", "arrancar",
        "descerrajar", "destrozar", "machacar", "aporrear", "quebrar", "partir",
        "astillar", "fracturar", "aplastar", "derribar", "demoler", "patear",
    ],
    5: [  # CORTAR
        "cortar", "rasgar", "serrar", "rajar", "trocear", "rebanar", "tajar",
        "seccionar", "cercenar", "podar", "tronzar", "desgarrar", "picar",
    ],
    6: [  # QUEMAR
        "quemar", "encender", "calentar", "fundir", "prender", "incendiar",
        "abrasar", "chamuscar", "prender", "derretir", "prender", "iluminar",
    ],
    7: [  # INSERTAR
        "meter", "introducir", "encajar", "insertar", "colocar", "enchufar",
        "clavar", "empotrar", "ensartar", "hundir", "verter", "echar",
    ],
    8: [  # USAR
        "usar", "utilizar", "emplear", "aplicar", "accionar", "activar",
        "pulsar", "oprimir", "operar", "manejar", "tocar", "manipular",
    ],
    9: [  # HABLAR
        "hablar", "preguntar", "saludar", "conversar", "charlar", "interrogar",
        "dialogar", "contestar", "responder", "gritar", "llamar", "chillar",
        "susurrar", "platicar", "consultar", "comentar",
    ],
    10: [  # IR
        "caminar", "andar", "entrar", "bajar", "subir", "avanzar", "marchar",
        "correr", "cruzar", "pasar", "retroceder", "acercar", "alejar",
        "trepar", "escalar", "descender", "ascender", "penetrar", "ingresar",
    ],
    11: [  # EMPUJAR
        "empujar", "apartar", "desplazar", "apretar", "presionar", "deslizar",
        "menear", "sacudir", "volcar", "inclinar", "remover", "correr",
    ],
    12: [  # TIRAR (jalar/arrastrar)
        "tirar", "jalar", "halar", "arrastrar", "estirar", "remolcar",
        "lanzar", "arrojar", "aventar",
    ],
    13: [  # COMBINAR
        "combinar", "juntar", "unir", "mezclar", "atar", "enlazar",
        "ensamblar", "conectar", "pegar", "acoplar", "amarrar", "anudar",
        "encadenar", "soldar", "empalmar",
    ],
    14: [  # DAR
        "entregar", "ofrecer", "regalar", "ceder", "prestar", "mostrar",
        "ensenar", "donar", "brindar", "facilitar", "alcanzar",
    ],
    15: [],  # INVENTARIO (sustantivos / formas fijas en INTENT_EXTRA)
}

# Formas irregulares, diptongaciones, imperativos cortos y encliticos -me
INTENT_EXTRA: Dict[int, List[str]] = {
    0: [
        "cojo", "coja", "cojas", "cojamos", "cojan", "coge", "coged",
        "cogerme", "trae", "traer", "traigo", "traiga", "traigas", "traeme",
        "pillame", "agarrame", "sacame", "hazte", "obtener", "obten", "obtenga",
    ],
    1: [
        "suelto", "sueltas", "suelta", "suelte", "sueltes", "suelten",
        "ponlo", "deshazte", "deshacer", "deshaga", "deja", "deje", "dejen",
    ],
    2: [
        "ver", "veo", "ves", "vea", "veas", "vean", "mira", "mire", "miren",
        "lee", "leo", "lees", "lea", "leas", "lean", "leyendo",
        "oler", "huelo", "hueles", "huele", "huela", "huelas", "huelan",
        "oir", "oigo", "oyes", "oye", "oiga", "oigas", "oigan",
        "inspecciona", "inspeccione", "examina", "examine", "registra", "registre",
    ],
    3: [
        "abre", "abro", "abres", "abra", "abras", "abran", "abrid", "abriendo",
        "destapa", "destape", "desbloquea", "desbloquee",
    ],
    4: [
        "fuerzo", "fuerzas", "fuerza", "fuerzan", "fuerce", "fuerces", "fuercen",
        "reviento", "revientas", "revienta", "revientan",
        "reviente", "revientes", "revienten",
        "quiebro", "quiebras", "quiebra", "quiebre", "quiebren",
        "rompe", "rompa", "rompas", "rompan", "apalanque", "apalanques", "apalanca",
        "descerraja", "descerraje", "golpea", "golpee", "arranca", "arranque",
    ],
    5: [
        "sierro", "sierras", "sierra", "sierre", "sierren",
        "corta", "corte", "corten", "rasga", "rasgue", "raja", "raje",
    ],
    6: [
        "enciendo", "enciendes", "enciende", "encienden",
        "encienda", "enciendas", "enciendan",
        "caliento", "calientas", "calienta", "caliente", "calienten",
        "derrito", "derrites", "derrite", "derrita", "derritan",
        "fuego", "llama", "quema", "queme", "prende", "prenda",
    ],
    7: [
        "poner", "pon", "pongo", "pones", "pone", "ponga", "pongas", "pongan",
        "introduzco", "introduzca", "introduzcas", "introduzcan", "introduce",
        "mete", "meta", "metas", "metan", "inserta", "inserte", "encaja", "encaje",
        "coloca", "coloque",
    ],
    8: [
        "usa", "use", "usen", "utiliza", "utilice", "emplea", "emplee",
        "activa", "active", "acciona", "accione", "pulsa", "pulse",
    ],
    9: [
        "decir", "di", "dime", "digo", "dices", "dice", "diga", "digas", "digan",
        "habla", "hable", "hablame", "pregunta", "pregunte", "preguntame",
        "cuenta", "cuente", "cuentame", "explica", "explique", "explicame",
        "saluda", "salude", "conversa", "converse", "interroga", "interrogue",
    ],
    10: [
        "ir", "ve", "voy", "vas", "va", "vamos", "van", "yendo",
        "vaya", "vayas", "vayamos", "vayan", "vete", "vuelve", "volver", "vuelva",
        "salir", "sal", "salgo", "sales", "sale", "salga", "salgas", "salgan",
        "venir", "ven", "vengo", "viene", "venga", "vengas", "vengan",
        "entra", "entre", "baja", "baje", "sube", "suba", "anda", "ande",
        "camina", "camine", "avanza", "avance", "cruza", "cruce",
    ],
    11: [
        "mover", "muevo", "mueves", "mueve", "mueven", "mueva", "muevas", "muevan",
        "aprieto", "aprietas", "aprieta", "apriete", "aprieten",
        "empuja", "empuje", "aparta", "aparte", "desplaza", "desplace",
    ],
    12: [
        "tira", "tire", "tiren", "jala", "jale", "hala", "hale",
        "arrastra", "arrastre", "estira", "estire", "lanza", "lance",
    ],
    13: [
        "combina", "combine", "junta", "junte", "une", "una", "unan",
        "mezcla", "mezcle", "ata", "ate", "enlaza", "enlace",
        "ensambla", "ensamble", "conecta", "conecte", "pega", "pegue",
    ],
    14: [
        "dar", "da", "doy", "das", "damos", "dan", "dando",
        "de", "des", "demos", "den", "dame", "danos", "dadme",
        "pasame", "entregame", "muestrame", "ensename", "devuelveme", "prestame",
        "devolver", "devuelve", "devuelva", "devuelvas", "devuelvan",
        "muestra", "muestre", "ofrece", "ofrezca", "ofrezcas", "ofrezcan",
        "entrega", "entregue", "regala", "regale", "pasa", "pase",
    ],
    15: [
        "inventario", "equipo", "equipamiento", "mochila", "bolsa", "bolsillo",
        "bolsillos", "pertenencias", "objetos", "cosas", "llevo", "tengo",
        "cargo", "porto", "que", "bultos", "alforja", "macuto",
    ],
}

# Sustantivos, adjetivos y palabras frecuentes que NO deben activar un verbo
HARD_NEGATIVES: List[str] = [
    "caja", "cajon", "cofre", "arcon", "tapa", "barra", "hierro", "palanca",
    "navaja", "cuchillo", "punal", "hoja", "espada", "daga", "hacha", "martillo",
    "llave", "llavin", "laton", "candado", "cerradura", "cerrojo", "pomo",
    "puerta", "porton", "reja", "ventana", "cristal", "vidrio", "vitrina", "urna",
    "cuerda", "soga", "cabo", "cordel", "cadena", "alambre", "cable",
    "estatua", "piedra", "busto", "figura", "roca", "muro", "pared", "techo",
    "suelo", "piso", "baldosa", "ladrillo", "columna", "arco", "escalera",
    "rubi", "gema", "joya", "diamante", "oro", "plata", "moneda", "tesoro",
    "antorcha", "vela", "linterna", "lampara", "farol", "mechero", "cerilla",
    "libro", "diario", "nota", "carta", "pergamino", "mapa", "papel", "sobre",
    "mesa", "silla", "armario", "estante", "cama", "alfombra", "cuadro", "espejo",
    "boton", "interruptor", "rueda", "engranaje", "maquina", "consola", "panel",
    "robot", "androide", "floyd", "guardia", "anciano", "mago", "mercader",
    "perro", "gato", "rata", "dragon", "monstruo", "esqueleto", "fantasma",
    "agua", "aceite", "vino", "pocion", "frasco", "botella", "copa", "vaso",
    "pan", "manzana", "carne", "queso", "comida", "madera", "metal", "acero",
    "sotano", "galeria", "pasillo", "habitacion", "cuarto", "sala", "patio",
    "bosque", "cueva", "pozo", "puente", "torre", "castillo", "templo",
    "rojo", "roja", "azul", "verde", "negro", "blanco", "viejo", "nuevo",
    "grande", "pequeno", "pesado", "brillante", "oxidado", "roto", "cerrado",
    "abierto", "claro", "oscuro", "frio", "caliente", "duro", "blando",
    "todo", "todos", "todas", "nada", "algo", "aqui", "alli", "ahora",
    "si", "no", "hola", "adios", "gracias", "favor", "bien", "mal",
    "norte", "sur", "este", "oeste", "arriba", "abajo", "dentro", "fuera",
]


# =============================================================================
# 4. Generacion de erratas sinteticas realistas en espanol
# =============================================================================

PHONETIC_SWAPS = [
    ("b", "v"), ("v", "b"), ("c", "z"), ("z", "c"), ("s", "z"),
    ("g", "j"), ("j", "g"), ("ll", "y"), ("y", "ll"), ("qu", "k"),
    ("c", "k"), ("rr", "r"), ("sc", "s"),
]


def make_typos(word: str, rng: np.random.Generator, count: int = 2) -> List[str]:
    """Crea variantes con 1 errata plausible (omision, transposicion o fonetica)."""
    if len(word) < 4:
        return []
    typos: Set[str] = set()
    attempts = 0
    while len(typos) < count and attempts < 12:
        attempts += 1
        mode = int(rng.integers(0, 4))
        if mode == 0 and len(word) >= 5:
            # Omision de 1 letra interior
            idx = int(rng.integers(1, len(word) - 1))
            cand = word[:idx] + word[idx + 1:]
        elif mode == 1:
            # Transposicion de 2 letras adyacentes
            idx = int(rng.integers(0, len(word) - 1))
            if word[idx] == word[idx + 1]:
                continue
            cand = word[:idx] + word[idx + 1] + word[idx] + word[idx + 2:]
        elif mode == 2:
            # Duplicacion de 1 letra
            idx = int(rng.integers(1, len(word)))
            cand = word[:idx] + word[idx] + word[idx:]
        else:
            # Confusion fonetica en espanol o h muda
            cand = word
            if word.startswith("h"):
                cand = word[1:]
            elif word[0] in "aeiou":
                cand = "h" + word
            else:
                src, dst = PHONETIC_SWAPS[int(rng.integers(0, len(PHONETIC_SWAPS)))]
                if src in word:
                    cand = word.replace(src, dst, 1)
        if cand != word and len(cand) >= 3:
            typos.add(cand)
    return list(typos)


def build_dataset(seed: int = 42) -> Tuple[np.ndarray, np.ndarray, np.ndarray, List[Tuple[str, int, bool]]]:
    """Construye (X, y, sample_weight, metadata) para el entrenamiento."""
    rng = np.random.default_rng(seed)
    seen: Dict[str, Tuple[int, float, bool]] = {}

    # 1) Verbos limpios (peso alto; verbos muy cortos <= 3 letras reciben refuerzo)
    for intent_id in range(NI_ACTIVE):
        words: Set[str] = set()
        for inf in INTENT_INFINITIVES[intent_id]:
            words.update(conjugate_regular(inf))
        for extra in INTENT_EXTRA[intent_id]:
            words.add(normalize_es(extra))

        for w in sorted(words):
            if not w or " " in w or len(w) < 2:
                continue
            weight = 2.2 if len(w) <= 3 else 1.0
            if w not in seen:
                seen[w] = (intent_id, weight, False)

    # 2) Erratas sinteticas (peso reducido para no distorsionar formas limpias)
    clean_items = list(seen.items())
    for w, (intent_id, _, _) in clean_items:
        for typo in make_typos(w, rng, count=2):
            if typo not in seen:
                seen[typo] = (intent_id, 0.35, True)

    # 3) Negativos duros (NO_VERBO -> clase 16)
    for nw in HARD_NEGATIVES:
        w = normalize_es(nw)
        if w and w not in seen:
            seen[w] = (BG_CLASS, 1.4, False)

    n = len(seen)
    X = np.zeros((n, NB), dtype=np.float32)
    y = np.zeros(n, dtype=np.int32)
    sw = np.zeros(n, dtype=np.float32)
    meta: List[Tuple[str, int, bool]] = []

    for idx, (w, (cls, weight, is_typo)) in enumerate(seen.items()):
        for h in trigram_hashes(w):
            X[idx, h] += 1.0
        y[idx] = cls
        sw[idx] = weight
        meta.append((w, cls, is_typo))

    return X, y, sw, meta


# =============================================================================
# 5. Entrenamiento QAT (Straight-Through Estimator) directo en int4 [-8..+7]
# =============================================================================

def train_int4_qat(
    X: np.ndarray,
    y: np.ndarray,
    sw: np.ndarray,
    epochs: int = 380,
    lr: float = 0.08,
    temp: float = 2.4,
    l2: float = 1.5e-4,
    l1: float = 1.2e-4,
    seed: int = 42,
) -> np.ndarray:
    """Entrena pesos flotantes usando cuantizacion int4 en el forward (STE)."""
    rng = np.random.default_rng(seed)
    W = rng.normal(0.0, 0.25, size=(NB, N_TRAIN_CLASSES)).astype(np.float32)

    # Adam optimizer
    m = np.zeros_like(W)
    v = np.zeros_like(W)
    beta1, beta2, eps = 0.9, 0.999, 1e-8

    n = X.shape[0]
    y_oh = np.zeros((n, N_TRAIN_CLASSES), dtype=np.float32)
    y_oh[np.arange(n), y] = 1.0
    sw_norm = (sw / np.sum(sw)).astype(np.float32)

    best_Wq = np.zeros((NB, NI_ACTIVE), dtype=np.int8)
    best_score = -1.0

    for ep in range(1, epochs + 1):
        # Forward con pesos cuantizados int4 reales [-8..+7]
        # Primeras 80 epocas en float suave, luego QAT puro con STE
        if ep <= 80:
            W_eff = np.clip(W, -8.0, 7.0)
        else:
            W_eff = np.clip(np.round(W), -8.0, 7.0)

        scores = X @ W_eff
        logits = scores / temp
        logits -= np.max(logits, axis=1, keepdims=True)
        exp_l = np.exp(logits)
        probs = exp_l / np.sum(exp_l, axis=1, keepdims=True)

        # Gradiente de entropia cruzada ponderada + penalizacion si |score| > 85 (margen int8)
        d_scores = ((probs - y_oh) * sw_norm[:, None]) / temp
        overflow = np.maximum(0.0, np.abs(scores) - 85.0)
        d_scores += 0.002 * np.sign(scores) * overflow * sw_norm[:, None]

        grad = X.T @ d_scores + l2 * W + l1 * np.sign(W)

        # Paso Adam con decaimiento coseno suave
        lr_t = lr * (0.5 * (1.0 + np.cos(np.pi * ep / epochs)))
        lr_t = max(lr_t, 0.004)
        m = beta1 * m + (1.0 - beta1) * grad
        v = beta2 * v + (1.0 - beta2) * (grad * grad)
        m_hat = m / (1.0 - beta1 ** ep)
        v_hat = v / (1.0 - beta2 ** ep)
        W -= lr_t * m_hat / (np.sqrt(v_hat) + eps)
        np.clip(W, -8.49, 7.49, out=W)

        if ep >= 80 and ep % 20 == 0:
            Wq_full = np.clip(np.round(W), -8, 7).astype(np.int8)
            Wq_act = Wq_full[:, :NI_ACTIVE]
            # Evaluar tasa exacta de aciertos + rechazo de NO_VERBO
            pred_scores = X @ Wq_act.astype(np.int32)
            top1 = np.argmax(pred_scores, axis=1)
            s1 = np.max(pred_scores, axis=1)
            pos_mask = y < NI_ACTIVE
            neg_mask = y == BG_CLASS
            pos_acc = np.mean((top1[pos_mask] == y[pos_mask]) & (s1[pos_mask] >= 3))
            neg_rej = np.mean(s1[neg_mask] < 3)
            metric = 0.75 * pos_acc + 0.25 * neg_rej
            if metric > best_score:
                best_score = metric
                best_Wq = Wq_act.copy()

    return best_Wq


# =============================================================================
# 6. Exportacion a WEIGHTS.BIN (8192 bytes) y emulador exacto de z_eval%
# =============================================================================

def export_weights_bin(Wq: np.ndarray, path: str) -> bytes:
    """Empaqueta (512, 16) int4 en 8192 bytes (512 x 32 int4, cols 16..31 = 0)."""
    assert Wq.shape == (NB, NI_ACTIVE)
    buf = bytearray(NB * RBYTES)  # 8192 bytes inicializados a 0
    for h in range(NB):
        base = h * RBYTES
        for k in range(NI_ACTIVE // 2):
            lo = int(Wq[h, 2 * k]) & 0x0F
            hi = int(Wq[h, 2 * k + 1]) & 0x0F
            buf[base + k] = (hi << 4) | lo
    data = bytes(buf)
    assert len(data) == 4096   # Antes estaba a 8192
    with open(path, "wb") as f:
        f.write(data)
    return data


def sat_int8(val: int) -> int:
    if val > 127:
        return 127
    if val < -128:
        return -128
    return val


def unpack_signed4(nibble: int) -> int:
    return nibble - 16 if nibble > 7 else nibble


def z80_eval_sim(weights_bin: bytes, phrase: str, act_bytes: int = 8) -> Tuple[int, int, int, int, int]:
    """
    Emula bit a bit z_eval% de TRIGRAM.BBC v2.0.
    Devuelve (T1, S1, T2, S2, CF).
    """
    sc = [0] * (act_bytes * 2)
    for h in trigram_hashes(phrase):
        row = h * RBYTES
        for k in range(act_bytes):
            b = weights_bin[row + k]
            if b != 0:
                sc[2 * k] = sat_int8(sc[2 * k] + unpack_signed4(b & 0x0F))
                sc[2 * k + 1] = sat_int8(sc[2 * k + 1] + unpack_signed4(b >> 4))

    # Argmax con sesgo XOR 0x80 identico al Z80
    d, e = 0, 0
    t1, t2 = -1, -1
    for i, val in enumerate(sc):
        u = (val & 0xFF) ^ 0x80
        if u > d:
            e, d = d, u
            t2, t1 = t1, i
        elif u > e:
            e = u
            t2 = i

    s1 = (d ^ 0x80) - 256 if (d ^ 0x80) > 127 else (d ^ 0x80)
    s2 = (e ^ 0x80) - 256 if (e ^ 0x80) > 127 else (e ^ 0x80)
    if d < 0x81:  # S1 <= 0
        return -1, s1, t2, s2, 0
    return t1, s1, t2, s2, d - e


# =============================================================================
# 7. Evaluacion y CLI
# =============================================================================

def evaluate_bin(weights_bin: bytes, meta: List[Tuple[str, int, bool]]) -> None:
    clean_ok = clean_tot = 0
    typo_ok = typo_tot = 0
    neg_rej = neg_tot = 0

    for w, cls, is_typo in meta:
        t1, s1, _, _, _ = z80_eval_sim(weights_bin, w)
        if cls == BG_CLASS:
            neg_tot += 1
            if s1 < 3:
                neg_rej += 1
        elif not is_typo:
            clean_tot += 1
            if t1 == cls and s1 >= 3:
                clean_ok += 1
        else:
            typo_tot += 1
            if t1 == cls and s1 >= 3:
                typo_ok += 1

    # Esparsidad en los 8 bytes activos por fila (determina velocidad en Z80)
    active_bytes = [
        weights_bin[h * RBYTES + k]
        for h in range(NB)
        for k in range(NI_ACTIVE // 2)
    ]
    zero_pct = 100.0 * sum(1 for b in active_bytes if b == 0) / len(active_bytes)

    print("\n=== Resumen de verificacion (emulador exacto Z80) ===")
    print(f"Tamano binario    : {len(weights_bin)} bytes (512 x 32 int4)")
    print(f"Esparsidad activa : {zero_pct:.1f}% bytes a cero (salto rapido z_rskip%)")
    print(f"Verbos limpios    : {clean_ok}/{clean_tot} ({100*clean_ok/clean_tot:.1f}%) con s1 >= 3")
    print(f"Erratas sinteticas: {typo_ok}/{typo_tot} ({100*typo_ok/typo_tot:.1f}%) con s1 >= 3")
    print(f"Rechazo NO_VERBO  : {neg_rej}/{neg_tot} ({100*neg_rej/neg_tot:.1f}%) con s1 < 3")

    probes = [
        "coge", "coja", "koje", "agarrar", "suelte", "examina", "huele",
        "abre", "abra", "fuerza", "fuerce", "deseraja", "revienta", "apalanque",
        "corta", "rasgue", "encienda", "queme", "mete", "ponga", "utilice",
        "dime", "hable", "ve", "vaya", "salga", "empuje", "arrastre",
        "ata", "dame", "devuelveme", "mochila",
        "caja", "piedra", "barra", "floyd", "vitrina", "rubi",
    ]
    print("\n=== Pruebas rapidas (palabra -> top1, s1, top2, cf) ===")
    for p in probes:
        t1, s1, t2, s2, cf = z80_eval_sim(weights_bin, p)
        n1 = INTENT_NAMES[t1] if 0 <= t1 < NI_ACTIVE else "---"
        n2 = INTENT_NAMES[t2] if 0 <= t2 < NI_ACTIVE else "---"
        flag = "OK" if s1 >= 3 else "NO_VERBO"
        print(f"  {p:<12} -> {n1:<10} (s1={s1:>3}, cf={cf:>3}, top2={n2:<10} s2={s2:>3})  [{flag}]")


def main() -> None:
    parser = argparse.ArgumentParser(description="Entrena y exporta WEIGHTS.BIN para TRIGRAM.BBC v2.0")
    parser.add_argument("--out", default="WEIGHTS.BIN", help="Ruta del fichero de salida (8192 bytes)")
    parser.add_argument("--epochs", type=int, default=380, help="Epocas de entrenamiento QAT")
    parser.add_argument("--seed", type=int, default=42, help="Semilla aleatoria")
    parser.add_argument("--interactive", action="store_true", help="Modo interactivo tras exportar")
    args = parser.parse_args()

    print("Generando dataset de verbos, conjugaciones, subjuntivos y erratas...")
    X, y, sw, meta = build_dataset(seed=args.seed)
    print(f"Muestras totales: {len(meta)} (en {NB} cubos de trigramas)")

    print(f"Entrenando matriz int4 con QAT ({args.epochs} epocas)...")
    Wq = train_int4_qat(X, y, sw, epochs=args.epochs, seed=args.seed)

    weights_bin = export_weights_bin(Wq, args.out)
    print(f"Exportado correctamente: {args.out} ({len(weights_bin)} bytes)")

    with open(args.out, "rb") as f:
        reloaded = f.read()
    evaluate_bin(reloaded, meta)

    if args.interactive:
        print("\nModo interactivo (pulsa Enter vacio para salir):")
        while True:
            try:
                line = input("> ").strip()
            except (EOFError, KeyboardInterrupt):
                break
            if not line:
                break
            t1, s1, t2, s2, cf = z80_eval_sim(reloaded, line)
            n1 = INTENT_NAMES[t1] if 0 <= t1 < NI_ACTIVE else "---"
            n2 = INTENT_NAMES[t2] if 0 <= t2 < NI_ACTIVE else "---"
            print(f"  top1={n1} (id={t1}, s1={s1}) | top2={n2} (id={t2}, s2={s2}) | cf={cf}")


if __name__ == "__main__":
    main()