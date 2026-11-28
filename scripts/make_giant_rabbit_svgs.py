"""巨人とウサギの比喩の図 (授業資料 第7回 14-17, 第8回 65, 第9回 23 を描き直したもの).

見えない巨人 = 母集団分布 (データを生み出す仕組み), ウサギ = 観測される個体, 人 = 分析者.
巨人は, 分布が分かっている場面では濃い色で, 分布が分からない場面では薄い色で描く.
ピクトグラム (巨人, ウサギ, 人, 木) は塗りのシルエットで, 各図の <defs> に <symbol> として置く.
"""

import math
import random
from html import escape
from pathlib import Path
from subprocess import run

IMAGES = Path(__file__).resolve().parents[1] / "images/fields"
WIDTH = 960
INK = "#22324a"
GUIDE = "#c3cdd9"
BLUE = "#225f99"
BLUE_FILL = "#dceaf6"
RED = "#ac482b"
HIDDEN = "#b9c4d1"
SANS_FONT = "Hiragino Sans, BIZ UDPGothic, Noto Sans CJK JP, Arial, sans-serif"
MATH_FONT = "Times, 'Times New Roman', serif"
BG = "white"
WEIGHT = "ウサギの体重 (kg)"

# ---------------------------------------------------------------- ピクトグラム

PICTOGRAMS = {
    "rabbit": f"""
<g fill="currentColor">
  <ellipse cx="78" cy="30" rx="7" ry="24" transform="rotate(-14 78 30)"/>
  <ellipse cx="92" cy="30" rx="7.5" ry="25" transform="rotate(8 92 30)"/>
  <ellipse cx="90" cy="64" rx="19" ry="16"/>
  <ellipse cx="58" cy="90" rx="34" ry="26"/>
  <circle cx="42" cy="96" r="22"/>
  <circle cx="21" cy="84" r="9"/>
  <ellipse cx="46" cy="117" rx="24" ry="6"/>
  <ellipse cx="86" cy="116" rx="10" ry="5"/>
  <path d="M74 78 Q86 92 84 114 L74 114 Q72 96 66 86 Z"/>
</g>
<ellipse cx="78" cy="30" rx="2.6" ry="15" transform="rotate(-14 78 30)" fill="{BG}" opacity="0.45"/>
<circle cx="97" cy="59" r="3.4" fill="{BG}"/>
<path d="M44 88 Q48 106 64 110" fill="none" stroke="{BG}" stroke-width="3" stroke-linecap="round" opacity="0.8"/>
""",
    "giant": f"""
<g fill="currentColor">
  <path d="M34 50 Q36 40 50 38 L78 38 Q92 40 94 50 L90 100 L38 100 Z"/>
  <path d="M40 102 L62 102 L60 126 L42 126 Z"/>
  <path d="M66 102 L88 102 L86 126 L68 126 Z"/>
  <rect x="18" y="44" width="20" height="44" rx="10" stroke="{BG}" stroke-width="3.5"/>
  <rect x="90" y="44" width="20" height="44" rx="10" stroke="{BG}" stroke-width="3.5"/>
  <rect x="22" y="66" width="76" height="16" rx="8" transform="rotate(7 60 74)" stroke="{BG}" stroke-width="3.5"/>
  <rect x="30" y="66" width="76" height="16" rx="8" transform="rotate(-7 68 74)" stroke="{BG}" stroke-width="3.5"/>
  <path d="M50 24 Q52 50 64 54 Q76 50 78 24 Z" stroke="{BG}" stroke-width="3.5" stroke-linejoin="round"/>
  <circle cx="64" cy="20" r="14"/>
</g>
<line x1="40" y1="100" x2="88" y2="100" stroke="{BG}" stroke-width="3"/>
<path d="M57 31 Q64 35 71 31" fill="none" stroke="{BG}" stroke-width="2.4" stroke-linecap="round"/>
<circle cx="58" cy="18" r="2.2" fill="{BG}"/>
<circle cx="70" cy="18" r="2.2" fill="{BG}"/>
""",
    "person": """
<g fill="currentColor">
  <circle cx="64" cy="18" r="12"/>
  <path d="M46 46 Q46 36 56 36 L72 36 Q82 36 82 46 L82 80 L46 80 Z"/>
  <rect x="34" y="38" width="9" height="40" rx="4.5"/>
  <rect x="85" y="38" width="9" height="40" rx="4.5"/>
  <rect x="47" y="82" width="15" height="42" rx="4"/>
  <rect x="66" y="82" width="15" height="42" rx="4"/>
</g>
""",
    "tree": """
<g fill="currentColor">
  <rect x="58" y="100" width="12" height="24" rx="2"/>
  <path d="M64 6 L92 46 L80 46 L102 76 L88 76 L112 106 L16 106 L40 76 L26 76 L48 46 L36 46 Z"/>
</g>
""",
}


class Figure:
    def __init__(self, height, title):
        self.height = height
        self.title = title
        self.items = []

    def add(self, s):
        self.items.append(s)

    # -- 基本の部品

    def text(self, x, y, s, size=16, anchor="start", weight="normal", fill=INK, math_=False):
        font = f' font-family="{MATH_FONT}" font-style="italic"' if math_ else ""
        self.add(f'<text x="{x:.1f}" y="{y:.1f}" font-size="{size}" text-anchor="{anchor}" '
                 f'font-weight="{weight}" fill="{fill}"{font}>{s}</text>')

    def icon(self, name, x, y, size, color=INK, flip=False):
        """x, y は icon の箱の左上."""
        if flip:
            self.add(f'<g transform="translate({x + size:.1f} {y:.1f}) scale(-1 1)">'
                     f'<use href="#{name}" x="0" y="0" width="{size}" height="{size}" color="{color}"/></g>')
        else:
            self.add(f'<use href="#{name}" x="{x:.1f}" y="{y:.1f}" width="{size}" height="{size}" color="{color}"/>')

    def rabbit(self, cx, base, size, color=INK, flip=False):
        """cx は中心, base は足元の y."""
        self.icon("rabbit", cx - size / 2, base - size * 0.97, size, color, flip)

    def giant(self, cx, base, size, hidden=False):
        color = HIDDEN if hidden else INK
        self.icon("tree", cx - size * 0.78, base - size * 0.62, size * 0.62, color)
        self.icon("tree", cx + size * 0.16, base - size * 0.62, size * 0.62, color)
        self.icon("giant", cx - size / 2, base - size * 0.99, size, color)

    def person(self, cx, base, size):
        self.icon("person", cx - size / 2, base - size * 0.97, size)

    def bubble(self, x, y, w, lines, tail, size=16, fill=BG, stroke=INK, color=INK, extra_h=0):
        """x, y は左上. tail は尾の先の座標. 尾は箱の最も近い辺から出す."""
        lh = size * 1.5
        h = lh * len(lines) + 16 + extra_h
        tx, ty = tail
        if tx < x:
            m = min(max(ty, y + 18), y + h - 18)
            base = [(x + 2, m - 10), (x + 2, m + 10)]
        elif tx > x + w:
            m = min(max(ty, y + 18), y + h - 18)
            base = [(x + w - 2, m - 10), (x + w - 2, m + 10)]
        elif ty > y + h:
            m = min(max(tx, x + 24), x + w - 24)
            base = [(m - 10, y + h - 2), (m + 10, y + h - 2)]
        else:
            m = min(max(tx, x + 24), x + w - 24)
            base = [(m - 10, y + 2), (m + 10, y + 2)]
        pts = f"{base[0][0]:.1f},{base[0][1]:.1f} {tx:.1f},{ty:.1f} {base[1][0]:.1f},{base[1][1]:.1f}"
        self.add(f'<polygon points="{pts}" fill="{fill}" stroke="{stroke}" stroke-width="1.6" stroke-linejoin="round"/>')
        self.add(f'<rect x="{x}" y="{y}" width="{w}" height="{h:.1f}" rx="10" fill="{fill}" stroke="{stroke}" stroke-width="1.6"/>')
        self.add(f'<polygon points="{pts}" fill="{fill}"/>')
        for i, ln in enumerate(lines):
            self.text(x + 12, y + 8 + size + i * lh, ln, size, fill=color)
        return h

    def arrow(self, x1, y1, x2, y2, color=BLUE, bend=0, width=2.4, dash=""):
        mx, my = (x1 + x2) / 2, (y1 + y2) / 2 - bend
        d = f' stroke-dasharray="{dash}"' if dash else ""
        mk = {BLUE: "arrow-blue", RED: "arrow-red"}.get(color, "arrow-ink")
        self.add(f'<path d="M{x1:.1f},{y1:.1f} Q{mx:.1f},{my:.1f} {x2:.1f},{y2:.1f}" fill="none" '
                 f'stroke="{color}" stroke-width="{width}"{d} marker-end="url(#{mk})"/>')

    def curve(self, x, base, w, h, density, color=BLUE, axis=True, width=2.4):
        pts = []
        vals = [density(i / 80) for i in range(81)]
        top = max(vals)
        for i, v in enumerate(vals):
            pts.append(f"{x + i / 80 * w:.1f},{base - v / top * h:.1f}")
        if axis:
            self.add(f'<line x1="{x}" y1="{base}" x2="{x + w}" y2="{base}" stroke="{INK}" stroke-width="1.4"/>')
        self.add(f'<polyline points="{" ".join(pts)}" fill="none" stroke="{color}" stroke-width="{width}" stroke-linejoin="round"/>')

    def write(self, field, block, name):
        folder = IMAGES / field / block
        folder.mkdir(parents=True, exist_ok=True)
        svg = folder / f"{name}.svg"
        defs = "\n".join(f'<symbol id="{k}" viewBox="0 0 128 128">{v}</symbol>' for k, v in PICTOGRAMS.items())
        markers = "".join(
            f'<marker id="arrow-{n}" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="6" markerHeight="6" '
            f'orient="auto"><path d="M0,0 L10,5 L0,10 Z" fill="{c}"/></marker>'
            for n, c in (("blue", BLUE), ("ink", INK), ("red", RED)))
        svg.write_text(
            f'<svg xmlns="http://www.w3.org/2000/svg" width="{WIDTH}" height="{self.height}" '
            f'viewBox="0 0 {WIDTH} {self.height}" role="img" aria-labelledby="title">\n'
            f'<title id="title">{escape(self.title)}</title>\n'
            f"<defs>{markers}\n{defs}</defs>\n"
            f'<rect width="{WIDTH}" height="{self.height}" fill="#fff"/>\n'
            f'<g font-family="{SANS_FONT}">\n' + "\n".join(self.items) + "\n</g>\n</svg>\n",
            encoding="utf-8",
        )
        run(["rsvg-convert", "-w", str(2 * WIDTH), "-o", str(svg.with_suffix(".png")), str(svg)], check=True)


# ---------------------------------------------------------------- 分布

def skewed(t):
    """本文のウサギの母集団分布と同じく, 山が 1 つで右に裾を引く形."""
    return (t ** 2.2) * math.exp(-t * 7.5)


def bimodal(t):
    """中くらいのウサギが少ない, 山が 2 つの分布 (中心極限定理の図だけで使う)."""
    return math.exp(-((t - 0.28) / 0.1) ** 2) + 0.85 * math.exp(-((t - 0.72) / 0.11) ** 2)


def normal(t):
    return math.exp(-((t - 0.5) / 0.16) ** 2 / 2)


RABBIT_COUNTS = (1, 4, 9, 11, 10, 7, 3, 1)   # 確率変数のブロックの架空の標本と同じ


def histogram(fig, x, base, w, h, counts, color=BLUE, fill=BLUE_FILL):
    top = max(counts)
    bw = w / len(counts)
    for i, c in enumerate(counts):
        bh = c / top * h
        fig.add(f'<rect x="{x + i * bw:.1f}" y="{base - bh:.1f}" width="{bw:.1f}" height="{bh:.1f}" '
                f'fill="{fill}" stroke="{color}" stroke-width="1.4"/>')
    fig.add(f'<line x1="{x}" y1="{base}" x2="{x + w}" y2="{base}" stroke="{INK}" stroke-width="1.4"/>')


# ---------------------------------------------------------------- 第7回 14: 巨人がウサギを作る

def giant_makes_rabbits():
    fig = Figure(400, "見えない巨人が決まった分布でウサギを作り, 人は一部のウサギの体重を測ってヒストグラムを作る")
    fig.giant(120, 300, 170, hidden=True)
    fig.text(120, 330, "見えない巨人", 15, "middle", fill="#6b7b8f")
    h = fig.bubble(220, 24, 272, ["この分布でウサギを作り続けます.", ""], (165, 150), extra_h=44)
    fig.curve(244, 24 + h - 14, 224, 52, skewed)
    # 作られたウサギ (体重に応じて大きさが違う)
    for (cx, base, s, fl) in [(270, 250, 40, False), (322, 288, 50, True), (380, 246, 34, False),
                              (420, 300, 58, False), (478, 258, 44, True), (360, 330, 46, False)]:
        fig.rabbit(cx, base, s, flip=fl)
    fig.arrow(198, 200, 250, 214, bend=18)
    # 人
    fig.person(560, 384, 70)
    fig.bubble(600, 300, 340, ["全部は測れないので, 一部のウサギを", "測って体重ごとに数えます."], (578, 340))
    # 測った体重のヒストグラム
    histogram(fig, 640, 230, 280, 150, RABBIT_COUNTS)
    fig.text(780, 256, WEIGHT, 15, "middle")
    fig.text(640, 64, "測ったウサギの数", 15)
    fig.arrow(500, 230, 628, 190, color=INK, bend=10, width=1.8)
    fig.write("probability", "prob-variable", "giant-makes-rabbits")


# ---------------------------------------------------------------- 第7回 15: 記述統計と推測統計

def giant_description_and_inference():
    fig = Figure(480, "記述統計は作られたウサギの全部を数えて要約し, 推測統計は見えるウサギから作り方 (確率分布) を推測する")
    fig.add(f'<line x1="480" y1="16" x2="480" y2="{fig.height - 16}" stroke="{GUIDE}" stroke-width="1.6" stroke-dasharray="7 6"/>')
    # 左: 記述統計
    fig.text(24, 40, "記述統計", 22, weight="bold")
    fig.giant(100, 270, 150)
    fig.bubble(180, 60, 284, ["これが私の作ったウサギの全部です.", "これ以上は作りません."], (140, 130))
    fig.add(f'<circle cx="330" cy="236" r="78" fill="none" stroke="{INK}" stroke-width="1.6"/>')
    for (cx, base, s, fl) in [(300, 222, 40, False), (358, 210, 36, True), (290, 280, 42, True),
                              (350, 284, 46, False), (380, 248, 30, False)]:
        fig.rabbit(cx, base, s, flip=fl)
    fig.person(64, 452, 66)
    fig.bubble(104, 362, 340, ["それなら, 全部を数えれば", "ウサギのことはすべて分かります."], (84, 410))
    # 右: 推測統計
    fig.text(504, 40, "推測統計", 22, weight="bold")
    fig.giant(580, 270, 150, hidden=True)
    fig.text(580, 296, "見えない巨人", 14, "middle", fill="#6b7b8f")
    fig.bubble(676, 60, 268, ["どんどん作りますが, 作り方は", "教えません. 私の姿も見えません."], (620, 130))
    for (cx, base, s, fl) in [(720, 214, 40, False), (790, 262, 44, True), (860, 220, 36, False), (900, 286, 48, True)]:
        fig.rabbit(cx, base, s, flip=fl)
    fig.arrow(640, 190, 696, 196, bend=14)
    fig.arrow(646, 236, 762, 246, bend=18)
    fig.person(544, 452, 66)
    fig.bubble(584, 340, 360, ["見えるウサギを数えて, ウサギが", "作られる法則を推測しよう."], (564, 400))
    fig.curve(760, 456, 150, 46, skewed)
    fig.text(835, 474, "推測する法則 = 確率分布", 14, "middle", fill=BLUE)
    fig.write("probability", "prob-variable", "giant-description-and-inference")


# ---------------------------------------------------------------- 第7回 16: 3 つの分散

def giant_three_variances():
    fig = Figure(460, "見えない巨人の分布から計算する母分散, 手元のデータの分散, データから推定する不偏分散の 3 つを区別する")
    fig.giant(90, 190, 130, hidden=True)
    fig.text(90, 214, "母集団分布", 15, "middle", weight="bold", fill="#6b7b8f")
    for (cx, base, s, fl) in [(200, 300, 34, False), (240, 320, 40, True), (280, 296, 32, False)]:
        fig.rabbit(cx, base, s, flip=fl)
    fig.text(240, 344, "手元のデータ", 15, "middle", weight="bold")
    fig.arrow(130, 180, 196, 262, bend=-10)
    fig.person(70, 440, 64)
    fig.bubble(110, 372, 230, ["数えたウサギから, 作られる", "法則を推測します."], (90, 410), size=15)
    # 3 つの箱
    boxes = [
        (40, "母集団分布から計算する分散 = 母分散", "σ² = V(X) = Σ (x − μ)² p(x)", 150, 168),
        (172, "手元のデータだけの分散 (記述統計の分散)", "S² = (1/n) Σ (xᵢ − x̄)²", 300, 290),
        (304, "データから推定した母分散 = 不偏分散", "u² = (1/(n − 1)) Σ (Xᵢ − X̄)²", 330, 400),
    ]
    for (y, label, formula, sx, sy) in boxes:
        fig.add(f'<rect x="420" y="{y}" width="500" height="104" rx="10" fill="{BLUE_FILL}" stroke="{BLUE}" stroke-width="1.6"/>')
        fig.text(440, y + 34, label, 17, weight="bold")
        fig.text(440, y + 76, formula, 21, math_=True)
    fig.arrow(150, 150, 412, 92, bend=24)
    fig.arrow(300, 300, 412, 224, bend=10)
    fig.arrow(340, 404, 412, 356, bend=10)
    fig.write("probability", "prob-variable", "giant-three-variances")


# ---------------------------------------------------------------- 第7回 17: 分布が分かっている世界と分からない世界

def giant_known_and_unknown():
    fig = Figure(420, "確率と確率分布の分野では巨人が分布を教えてくれる場面を, 推測統計の分野では分布が秘密の場面を扱う")
    fig.add(f'<line x1="480" y1="16" x2="480" y2="{fig.height - 16}" stroke="{GUIDE}" stroke-width="1.6" stroke-dasharray="7 6"/>')
    fig.text(24, 36, "分布が分かっている場面", 20, weight="bold")
    fig.text(24, 62, "確率と確率分布の分野", 15, fill=BLUE)
    fig.giant(100, 280, 150)
    h = fig.bubble(196, 84, 260, ["こういう分布でウサギを", "作っています.", ""], (142, 150), extra_h=20)
    fig.curve(216, 84 + h - 12, 200, 44, skewed)
    for (cx, base, s, fl) in [(240, 290, 34, False), (290, 300, 40, True)]:
        fig.rabbit(cx, base, s, flip=fl)
    fig.person(64, 400, 60)
    fig.bubble(104, 330, 300, ["それなら, 期待値や確率を", "計算できます."], (84, 366))
    fig.text(504, 36, "分布が分からない場面", 20, weight="bold")
    fig.text(504, 62, "推測統計の分野", 15, fill=BLUE)
    fig.giant(580, 280, 150, hidden=True)
    fig.bubble(676, 84, 268, ["作り方は秘密です. ウサギだけを", "見て考えてください."], (622, 150))
    for (cx, base, s, fl) in [(720, 290, 34, False), (770, 300, 40, True), (830, 286, 32, False), (880, 304, 44, True)]:
        fig.rabbit(cx, base, s, flip=fl)
    fig.person(544, 400, 60)
    fig.bubble(584, 330, 330, ["見えるウサギから, 分布を", "推測するしかありません."], (564, 366))
    fig.write("probability", "prob-variable", "giant-known-and-unknown")


# ---------------------------------------------------------------- 第8回 65: 中心極限定理

def giant_central_limit():
    fig = Figure(560, "山が 2 つの分布で作られたウサギから群れを選び, 群れの平均体重を数えると, もとの分布と同じ平均の正規分布に近づく")
    fig.giant(84, 200, 130, hidden=True)
    fig.text(84, 224, "見えない巨人", 14, "middle", fill="#6b7b8f")
    h = fig.bubble(160, 20, 270, ["中くらいのウサギは作りません.", ""], (124, 96), extra_h=46)
    fig.curve(180, 20 + h - 12, 230, 52, bimodal)
    # 森のウサギ全体と群れ
    fig.add(f'<circle cx="300" cy="330" r="112" fill="{BLUE_FILL}" stroke="{BLUE}" stroke-width="1.6"/>')
    fig.text(300, 240, "森のすべてのウサギ", 15, "middle", weight="bold")
    groups = [("群れ A", 250, 300), ("群れ B", 350, 300), ("群れ C", 300, 386)]
    for (name, gx, gy) in groups:
        fig.add(f'<circle cx="{gx}" cy="{gy}" r="44" fill="white" stroke="{INK}" stroke-width="1.4" stroke-dasharray="5 4"/>')
        fig.text(gx, gy - 24, name, 13, "middle")
        for dx, dy, s in ((-18, 6, 22), (14, 2, 18), (0, 30, 24)):
            fig.rabbit(gx + dx, gy + dy, s)
    fig.arrow(150, 210, 214, 262, bend=-12)
    # 群れの平均を軸に打つ
    ax, ay, aw = 500, 150, 400
    fig.add(f'<line x1="{ax}" y1="{ay}" x2="{ax + aw}" y2="{ay}" stroke="{INK}" stroke-width="1.4"/>')
    fig.text(ax + aw, ay + 24, "群れの平均体重", 14, "end")
    for (name, t) in (("A", 0.36), ("B", 0.62), ("C", 0.48)):
        px = ax + t * aw
        fig.add(f'<rect x="{px - 10:.1f}" y="{ay - 20}" width="20" height="20" fill="{BLUE}"/>')
        fig.text(px, ay - 28, name, 14, "middle", weight="bold", fill=BLUE)
    fig.arrow(392, 300, 540, 160, bend=30, color=INK, width=1.6, dash="6 4")
    fig.bubble(560, 36, 340, ["群れごとに平均は違います."], (640, 110), size=15)
    # 多くの群れの平均のヒストグラム
    bins = [1, 2, 4, 7, 10, 12, 10, 7, 4, 2, 1]   # 群れの平均の分布 (模式)
    hx, hb, cell = 520, 520, 14
    for i, c in enumerate(bins):
        for j in range(c):
            fig.add(f'<rect x="{hx + i * (cell + 2) + 102}" y="{hb - (j + 1) * (cell + 2)}" width="{cell}" height="{cell}" fill="{BLUE}"/>')
    fig.add(f'<line x1="{hx}" y1="{hb}" x2="{hx + 380}" y2="{hb}" stroke="{INK}" stroke-width="1.4"/>')
    fig.text(hx + 380, hb + 24, "群れの平均体重", 14, "end")
    fig.person(470, 300, 60)
    fig.bubble(510, 204, 400, ["多くの群れ (1 群れ 30 匹) の平均体重を数えると,", "正規分布に近い形になり, その平均は",
                                "もとの分布の平均と同じです."], (490, 260), size=15)
    fig.write("probability", "prob-clt", "giant-central-limit")


# ---------------------------------------------------------------- 第9回 23: 母集団と標本

def population_and_samples():
    fig = Figure(440, "森のウサギ全部が母集団で, 3 匹ずつの標本を抽出し, 標本から母集団の母数を推測する")
    fig.add(f'<circle cx="230" cy="236" r="180" fill="none" stroke="#5c8a3a" stroke-width="2"/>')
    fig.text(230, 40, "母集団 = 森のウサギ全部", 17, "middle", weight="bold")
    random.seed(23)
    spots = [(150, 150), (200, 120), (262, 128), (320, 170), (120, 214), (190, 200), (262, 212),
             (330, 250), (140, 290), (200, 286), (270, 300), (322, 330), (180, 360), (250, 370), (100, 250)]
    for i, (sx, sy) in enumerate(spots):
        fig.rabbit(sx, sy + 20, 30 + (i * 7) % 14, flip=(i % 3 == 0))
    picks = [[0, 1, 5], [3, 6, 7], [9, 10, 12]]
    for g in picks:
        cx = sum(spots[k][0] for k in g) / 3
        cy = sum(spots[k][1] for k in g) / 3 + 8
        fig.add(f'<ellipse cx="{cx:.1f}" cy="{cy:.1f}" rx="68" ry="52" fill="none" stroke="{BLUE}" stroke-width="1.8" stroke-dasharray="7 5"/>')
    fig.text(230, 432, "母集団の代表値 (母平均, 母分散など) = 母数", 15, "middle")
    # 標本
    for r in range(3):
        y = 70 + r * 116
        fig.add(f'<rect x="640" y="{y}" width="230" height="96" rx="8" fill="none" stroke="{BLUE}" stroke-width="1.8" stroke-dasharray="7 5"/>')
        fig.text(652, y + 22, f"標本 {r + 1}", 14, fill=BLUE, weight="bold")
        for k, dx in enumerate((690, 755, 820)):
            fig.rabbit(dx, y + 88, 36 + (k * 5 + r * 3) % 10, flip=(k == 1))
    fig.text(880, 130, "標本サイズ", 14)
    fig.text(880, 150, "n = 3", 16, math_=True)
    fig.text(880, 248, "標本数 3", 14)
    fig.arrow(420, 236, 628, 236, color=BLUE, width=3)
    fig.text(524, 222, "標本抽出", 16, "middle", weight="bold", fill=BLUE)
    fig.arrow(630, 390, 400, 368, color=RED, width=2.4, bend=-30)
    fig.text(520, 420, "推測: 標本から母数を推定する", 15, "middle", fill=RED)
    fig.write("inference", "inf-population", "population-and-samples")


if __name__ == "__main__":
    giant_makes_rabbits()
    giant_description_and_inference()
    giant_three_variances()
    giant_known_and_unknown()
    giant_central_limit()
    population_and_samples()
