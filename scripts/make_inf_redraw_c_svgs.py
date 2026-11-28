#!/usr/bin/env python3
"""Generate additional figures for confidence intervals and hypothesis tests."""

from html import escape
from math import exp, factorial, sqrt
from statistics import NormalDist

from make_inf_testing_svgs import (
    ALPHA, BINOMIAL, BLUE, BLUE_FILL, EXAMPLE_CORRECT, GUIDE, INK, MATH_FONT,
    MEAN_TESTS, NORMAL, ONE_SIDED, RED, RED_FILL, TESTING, TRIALS, TWO_SIDED,
    Diagram, tick,
)

INTERVAL = "inf-interval"
PALE = "#f2f5f8"


class DensityPlot:
    def __init__(self, diagram, left, right, bottom, low, high, scale):
        self.diagram = diagram
        self.left = left
        self.right = right
        self.bottom = bottom
        self.low = low
        self.high = high
        self.scale = scale

    def x(self, value):
        return self.left + (value - self.low) / (self.high - self.low) * (
            self.right - self.left
        )

    def y(self, density):
        return self.bottom - density * self.scale

    def points(self, density, low, high):
        for step in range(241):
            value = low + (high - low) * step / 240
            yield self.x(value), self.y(density(value))

    def curve(self, density, *, low=None, stroke=INK, dash=False):
        start = self.low if low is None else low
        coords = " ".join(
            f"{x:.2f},{y:.2f}" for x, y in self.points(density, start, self.high)
        )
        pattern = ' stroke-dasharray="8 5"' if dash else ""
        self.diagram.elements.append(
            f'<polyline points="{coords}" fill="none" stroke="{stroke}" '
            f'stroke-width="3"{pattern}/>'
        )

    def area(self, density, low, high, fill):
        self.diagram.path(
            [(self.x(low), self.bottom), *self.points(density, low, high),
             (self.x(high), self.bottom)],
            width=0, fill=fill,
        )

    def axes(self, x_label, x_ticks, y_ticks, *, y_label="確率密度"):
        diagram = self.diagram
        diagram.line(self.left, self.bottom, self.right + 12, self.bottom, arrow=True)
        diagram.line(self.left, self.bottom, self.left, self.y(y_ticks[-1]) - 17,
                     arrow=True)
        diagram.label(self.left - 10, self.y(y_ticks[-1]) - 31, y_label,
                      size=18, anchor="start")
        for value in y_ticks:
            y = self.y(value)
            diagram.line(self.left - 5, y, self.left, y)
            diagram.label(self.left - 9, y + 6, f"{value:g}", size=18, math=True,
                          anchor="end")
        for value, label in x_ticks:
            tick(diagram, self.x(value), self.bottom, label)
        diagram.label((self.left + self.right) / 2, self.bottom + 61, x_label, size=19)


def normal_table():
    diagram = Diagram()
    plot = DensityPlot(diagram, 55, 430, 302, -3.6, 3.9, 460)
    z = TWO_SIDED
    plot.area(NORMAL.pdf, 0, z, BLUE_FILL)
    plot.area(NORMAL.pdf, z, plot.high, RED_FILL)
    plot.curve(NORMAL.pdf)
    plot.axes("Z (単位なし)", [(-2, "−2"), (0, "0"), (z, "1.96")], (0.1, 0.2, 0.3, 0.4))
    diagram.label(274, 244, f"{NORMAL.cdf(z) - 0.5:.4f}", math=True, fill=BLUE)
    diagram.label(407, 268, f"{1 - NORMAL.cdf(z):.3f}", math=True, fill=RED)
    diagram.line(379, 270, plot.x(2.31), plot.y(0.01), stroke=RED)

    diagram.label(720, 49, "標準正規分布の数値表 (抜粋)")
    diagram.label(720, 80, "0 から z までの確率", size=20)
    rows = (1.8, 1.9, 2.0)
    columns = (0.05, 0.06, 0.07)
    # Highlight the row and column that locate the selected probability.
    for row in range(4):
        for col in range(4):
            selected = (row, col) == (2, 2)
            header = (row, col) in ((2, 0), (0, 2))
            fill = BLUE_FILL if selected or header else "white"
            x, y = 500 + 110 * col, 112 + 46 * row
            diagram.rect(x, y, 110, 46, fill)
            if row == col == 0:
                value = "z"
            elif row == 0:
                value = f"{columns[col - 1]:.2f}"
            elif col == 0:
                value = f"{rows[row - 1]:.1f}"
            else:
                score = rows[row - 1] + columns[col - 1]
                value = f"{NORMAL.cdf(score) - 0.5:.4f}"
            diagram.label(x + 55, y + 31, value, math=True,
                          fill=BLUE if selected or header else INK)
    diagram.line(555, 207, 555, 198, stroke=BLUE)
    diagram.line(555, 198, 775, 198, stroke=BLUE)
    diagram.line(775, 198, 775, 207, stroke=BLUE)
    diagram.line(775, 150, 729, 150, stroke=BLUE)
    diagram.line(729, 150, 729, 207, stroke=BLUE)
    diagram.line(315, 238, 488, 238, arrow=True)
    diagram.label(720, 333, f"1.9 + 0.06 = {z:.2f}", math=True)
    diagram.write(INTERVAL, "standard-normal-table-lookup", 382,
                  "標準正規分布の面積と数値表の読み取り")


def exponential_mean_density(n, value):
    # n times the mean of n unit exponential variables has a Gamma(n, 1) law.
    return n * (n * value) ** (n - 1) * exp(-n * value) / factorial(n - 1)


def sampling_mean_comparison():
    diagram = Diagram()
    diagram.label(262, 37, "非正規母集団 (指数分布)")
    diagram.label(712, 37, "正規母集団 N(μ, σ²)")
    diagram.label(262, 72, "中心極限定理による近似", size=21)
    diagram.label(712, 72, "再生性による厳密な分布", size=21)
    diagram.label(480, 109, "両母集団とも μ = 1, σ = 1 (単位なし)", size=21)
    diagram.line(493, 128, 493, 808, stroke=GUIDE)
    for index, n in enumerate((1, 4, 32)):
        bottom = 307 + index * 230
        for left, right, exact_normal in ((68, 450, False), (538, 920, True)):
            plot = DensityPlot(diagram, left, right, bottom, -1.1, 4.1, 49)
            normal = NormalDist(1, 1 / sqrt(n))
            if exact_normal:
                plot.curve(normal.pdf, stroke=BLUE)
            else:
                plot.curve(lambda value: exponential_mean_density(n, value), low=0)
                if index == 2:
                    plot.curve(normal.pdf, stroke=BLUE, dash=True)
            plot.axes("標本平均 (単位なし)", [(-1, "−1"), (0, "0"), (1, "1"),
                                           (2, "2"), (3, "3"), (4, "4")], (1, 2))
            diagram.label(right - 35, bottom - 127, f"n = {n}", size=21, math=True)
    diagram.line(80, 854, 114, 854, stroke=INK)
    diagram.label(126, 861, "標本平均の厳密な密度", size=19, anchor="start")
    diagram.line(80, 888, 114, 888, stroke=BLUE, dash="8 5")
    diagram.label(126, 895, "n = 32 の正規近似", size=19, anchor="start", fill=BLUE)
    diagram.line(550, 854, 584, 854, stroke=BLUE)
    diagram.label(596, 861, "各 n で厳密に N(μ, σ²/n)", size=19,
                  anchor="start", fill=BLUE)
    diagram.write(INTERVAL, "sampling-mean-normal-comparison", 920,
                  "標本平均の正規近似と厳密な正規分布")


def box(diagram, x, y, width, lines, fill=PALE, size=21):
    height = 20 + 27 * len(lines)
    diagram.rect(x, y - height / 2, width, height, fill)
    first_baseline = y - 27 * (len(lines) - 1) / 2 + 7
    for index, line in enumerate(lines):
        center = x + width / 2
        baseline = first_baseline + index * 27
        if isinstance(line, tuple):
            symbol, subscript, suffix = line
            diagram.elements.append(
                f'<text x="{center}" y="{baseline}" fill="{INK}" font-size="{size}" '
                f'text-anchor="middle"><tspan font-family="{MATH_FONT}">'
                f'{escape(symbol)}<tspan baseline-shift="sub" font-size="15">'
                f'{escape(subscript)}</tspan>{escape(suffix)}</tspan></text>'
            )
        else:
            diagram.label(center, baseline, line, size=size)


def branches(diagram, start_x, start_y, joint_x, end_x, end_rows):
    diagram.line(start_x, start_y, joint_x, start_y)
    diagram.line(joint_x, min(start_y, *end_rows), joint_x, max(start_y, *end_rows))
    for end_y in end_rows:
        diagram.line(joint_x, end_y, end_x, end_y, arrow=True)


def method_rows(diagram, y_values, rows, *, condition_x, method_x):
    for y, (condition, method) in zip(y_values, rows, strict=True):
        box(diagram, condition_x, y, method_x - condition_x - 29, condition,
            fill="white")
        diagram.line(method_x - 29, y, method_x, y, arrow=True)
        box(diagram, method_x, y, 945 - method_x, method, fill=BLUE_FILL)


def interval_methods():
    diagram = Diagram()
    diagram.label(290, 29, "独立な標本, 正で有限な母分散", size=22)
    diagram.label(775, 29, "参照する分布と区間の半幅", size=22)
    box(diagram, 12, 310, 135, ("母集団分布",))
    box(diagram, 184, 180, 105, ("正規",))
    box(diagram, 184, 450, 105, ("非正規",))
    branches(diagram, 147, 310, 164, 184, (180, 450))
    normal_rows = (92, 180, 268)
    nonnormal_rows = (362, 450, 538)
    branches(diagram, 289, 180, 310, 332, normal_rows)
    branches(diagram, 289, 450, 310, 332, nonnormal_rows)
    method_rows(diagram, normal_rows, (
        (("母分散が既知", "任意の n"),
         ("標準正規分布 (厳密)", ("z", "α/2", " σ/√n"))),
        (("母分散が未知", "n が小さい (n ≥ 2)"),
         ("t(n − 1) (厳密)", ("t", "α/2", "(n − 1) u/√n"))),
        (("母分散が未知", "n が大きい"),
         ("t(n − 1) (厳密)", "標準正規分布でも近似可")),
    ), condition_x=332, method_x=606)
    method_rows(diagram, nonnormal_rows, (
        (("n が大きい", "母分散が既知"),
         ("標準正規分布 (近似)", ("z", "α/2", " σ/√n"))),
        (("n が大きい", "母分散が未知"),
         ("標準正規分布 (近似)", ("z", "α/2", " u/√n"))),
        (("n が小さい", "母分散の条件を問わず"),
         ("この表の分布を適用する", "根拠がありません")),
    ), condition_x=332, method_x=606)
    diagram.write(INTERVAL, "mean-interval-methods", 592, "母平均の区間推定に使う分布の選択")


def testing_errors():
    diagram = Diagram()
    plot = DensityPlot(diagram, 71, 892, 308, -4, 6, 460)
    shift = 2.9
    alternative = NormalDist(shift)
    cutoff = TWO_SIDED
    plot.area(NORMAL.pdf, -4, -cutoff, RED_FILL)
    plot.area(NORMAL.pdf, cutoff, 6, RED_FILL)
    plot.area(alternative.pdf, -cutoff, cutoff, BLUE_FILL)
    for z in (-cutoff, cutoff):
        x = plot.x(z)
        diagram.line(x, 101, x, plot.bottom, stroke=GUIDE, dash="5 4")
    plot.curve(NORMAL.pdf)
    plot.curve(alternative.pdf, stroke=BLUE, dash=True)
    plot.axes("検定統計量 T (標準化, 単位なし)",
              [(-cutoff, "−1.960"), (0, "0"), (cutoff, "1.960"),
               (shift, f"{shift:g}")], (0.1, 0.2, 0.3, 0.4))
    diagram.label(399, 39, "H₀: μ = μ₀", math=True)
    diagram.label(619, 39, "H₁ の例: μ > μ₀ の 1 点", fill=BLUE)
    diagram.label(399, 71, "N(0, 1)", math=True)
    diagram.label(619, 71, f"N({shift:g}, 1)", math=True, fill=BLUE)
    diagram.label(148, 236, "左の棄却域", size=19, fill=RED)
    diagram.line(159, 245, plot.x(-2.18), plot.y(0.013), stroke=RED)
    diagram.label(723, 283, "右の棄却域", size=19, fill=RED)
    diagram.label(548, 297, "β", size=24, math=True, fill=BLUE)
    diagram.rect(98, 390, 25, 19, RED_FILL)
    diagram.label(134, 406, "第一種の過誤 (左右の面積の和 α = 0.05)",
                  size=20, anchor="start")
    diagram.rect(98, 424, 25, 19, BLUE_FILL)
    diagram.label(134, 440, "第二種の過誤 (対立仮説の分布で境界の内側の面積 β)",
                  size=20, anchor="start")
    diagram.write(TESTING, "null-and-alternative-errors", 463,
                  "共通の棄却境界での第一種と第二種の過誤")


def testing_steps():
    diagram = Diagram()
    diagram.label(379, 35, "観測前に決める", size=21)
    diagram.line(15, 52, 561, 52, stroke=GUIDE)
    diagram.label(764, 35, "標本を得て判断する", size=21)
    diagram.line(589, 52, 945, 52, stroke=GUIDE)
    labels = (
        ("仮説と方向", "H₀ と H₁", "片側か両側か"),
        ("統計量と分布", "T を選ぶ", "H₀ のもとでの", "T の分布を求める"),
        ("棄却の条件", "有意水準 α", "対応する棄却域"),
        ("標本と観測値", "計画に沿って抽出", "t を計算"),
        ("t と棄却域を比較", "域内は H₀ を棄却", "域外は非棄却"),
    )
    for index, lines in enumerate(labels):
        x = 15 + index * 190
        box(diagram, x, 128, 170, lines, fill=BLUE_FILL if index < 3 else PALE,
            size=18)
        if index < 4:
            diagram.line(x + 170, 128, x + 190, 128, arrow=True)
    diagram.write(TESTING, "hypothesis-testing-steps", 208, "仮説検定の手順")


def tea_p_value():
    diagram = Diagram()
    diagram.label(480, 38, "紅茶の右片側検定")
    diagram.label(480, 73, "正解確率 p = 1/2 のとき T ∼ Bi(10, 1/2)",
                  size=21)
    left, bottom, step, scale = 96, 311, 73, 665
    for k, probability in enumerate(BINOMIAL):
        x = left + (k + 0.7) * step
        fill = BLUE_FILL if k >= EXAMPLE_CORRECT else "white"
        diagram.rect(x - 23, bottom - probability * scale, 46,
                     probability * scale, fill)
        tick(diagram, x, bottom, str(k))
    for probability in (0.05, 0.10, 0.15, 0.20, 0.25):
        y = bottom - probability * scale
        diagram.line(left - 5, y, left, y)
        diagram.label(left - 10, y + 6, f"{probability:.2f}", size=18, math=True,
                      anchor="end")
    diagram.line(left, bottom, left, 122, arrow=True)
    diagram.line(left, bottom, 913, bottom, arrow=True)
    diagram.label(left, 108, "確率 P(T = k)", size=20)
    diagram.label(495, 429, "正解数 k (回)", size=21)
    start = left + (EXAMPLE_CORRECT + 0.7) * step - 23
    end = left + (TRIALS + 0.7) * step + 23
    diagram.path([(start, 354), (start, 362), (end, 362), (end, 354)])
    tail = sum(BINOMIAL[EXAMPLE_CORRECT:])
    diagram.label((start + end) / 2, 393,
                  f"p 値 = P(T ≥ {EXAMPLE_CORRECT}) = {tail:.6f}", size=21, fill=BLUE)
    diagram.write(TESTING, "tea-binomial-p-value", 451, "紅茶の正解数から求める p 値")


def mean_test_methods():
    diagram = Diagram()
    diagram.label(481, 28, "各標本内の観測は独立 (対応があるときは差が独立)", size=21)
    box(diagram, 10, 330, 65, ("群数",))
    box(diagram, 105, 174, 109, ("1 標本",))
    box(diagram, 105, 498, 109, ("2 標本",))
    box(diagram, 247, 349, 106, ("対応あり",), size=19)
    box(diagram, 247, 566, 106, ("独立",), size=19)
    branches(diagram, 75, 330, 90, 105, (174, 498))
    branches(diagram, 214, 498, 230, 247, (349, 566))
    one_sample = (85, 174, 263)
    independent = (437, 523, 609, 695)
    branches(diagram, 214, 174, 372, 390, one_sample)
    diagram.line(353, 349, 390, 349, arrow=True)
    branches(diagram, 353, 566, 372, 390, independent)
    method_rows(diagram, one_sample, (
        (("正規母集団", "母分散が既知"), ("1 標本 Z 検定",)),
        (("正規母集団", "母分散が未知"), ("1 標本 t 検定",)),
        (("有限で正の母分散", "標本サイズが十分大きい"), ("正規近似による検定",)),
    ), condition_x=390, method_x=698)
    method_rows(diagram, (349,), (
        (("対応ごとの差が正規分布",), ("対応のある t 検定",)),
    ), condition_x=390, method_x=698)
    method_rows(diagram, independent, (
        (("正規母集団", "両群の母分散が既知"), ("2 標本 Z 検定",)),
        (("正規母集団・母分散は未知", "共通分散を仮定する"), ("Student の t 検定",)),
        (("正規母集団・母分散は未知", "共通分散を仮定しない"), ("Welch の t 検定",)),
        (("両群に有限で正の母分散", "両標本サイズが十分大きい"),
         ("正規近似による", "2 標本検定")),
    ), condition_x=390, method_x=698)
    diagram.write(MEAN_TESTS, "mean-test-methods", 750, "標本の構成と母平均の検定手法")


def z_rejection_directions():
    diagram = Diagram()
    diagram.label(480, 37, "H₀ のもとで Z ∼ N(0, 1), 有意水準 α = 0.05")
    cases = (
        ("両側検定", "μ ≠ μ₀", (-TWO_SIDED, TWO_SIDED),
         ((-4, -TWO_SIDED), (TWO_SIDED, 4))),
        ("左片側検定", "μ < μ₀", (-ONE_SIDED,), ((-4, -ONE_SIDED),)),
        ("右片側検定", "μ > μ₀", (ONE_SIDED,), ((ONE_SIDED, 4),)),
    )
    for index, (name, hypothesis, cutoffs, tails) in enumerate(cases):
        left = 47 + index * 313
        plot = DensityPlot(diagram, left, left + 254, 301, -4, 4, 368)
        diagram.label(left + 127, 75, name)
        diagram.label(left + 127, 105, f"H₁: {hypothesis}", math=True)
        for low, high in tails:
            plot.area(NORMAL.pdf, low, high, RED_FILL)
            area = NORMAL.cdf(high) if low == -4 else 1 - NORMAL.cdf(low)
            x = plot.x((low + high) / 2)
            diagram.label(x, 241, f"{area:.3f}", size=20, math=True, fill=RED)
            diagram.line(x, 248, plot.x(high - 0.22 if low == -4 else low + 0.22),
                         295, stroke=RED)
        plot.curve(NORMAL.pdf)
        axis_ticks = [(0, "0"), *((z, f"{z:.3f}".replace("-", "−")) for z in cutoffs)]
        plot.axes("Z (単位なし)", axis_ticks, (0.2, 0.4), y_label="密度")
    diagram.rect(405, 387, 25, 19, RED_FILL)
    diagram.label(444, 403, "棄却域", size=21, anchor="start")
    diagram.write(MEAN_TESTS, "z-test-rejection-directions", 422,
                  "両側、左片側、右片側の Z 検定の棄却域")


def illuminance_p_value():
    diagram = Diagram()
    observed = (203.6 - 200) / (10 / sqrt(25))
    diagram.label(480, 37, "照度の右片側 Z 検定")
    diagram.label(480, 69, "帰無仮説の境界 μ = 200 lx で Z ∼ N(0, 1)", size=22)
    plot = DensityPlot(diagram, 67, 889, 317, -3.4, 3.9, 500)
    plot.area(NORMAL.pdf, ONE_SIDED, plot.high, RED_FILL)
    plot.area(NORMAL.pdf, observed, plot.high, BLUE_FILL)
    plot.curve(NORMAL.pdf)
    plot.axes("Z (単位なし)", [(-2, "−2"), (0, "0"), (1, "1"), (3, "3")],
              (0.1, 0.2, 0.3, 0.4))
    for value, color, x, y, label in (
        (ONE_SIDED, RED, 646, 193, f"臨界値 {ONE_SIDED:.3f}"),
        (observed, BLUE, 755, 245, f"観測値 z = {observed:.1f}"),
    ):
        cut = plot.x(value)
        diagram.line(cut, plot.bottom, cut, plot.y(NORMAL.pdf(value)), stroke=color)
        diagram.line(x, y + 8, cut, plot.y(NORMAL.pdf(value)) - 3, stroke=color)
        diagram.label(x, y, label, size=21, fill=color)
    diagram.rect(122, 405, 25, 19, RED_FILL)
    diagram.rect(147, 405, 25, 19, BLUE_FILL)
    diagram.label(185, 421, f"赤と青の面積   棄却域の確率 {ALPHA:.2f}",
                  size=21, anchor="start")
    diagram.rect(147, 439, 25, 19, BLUE_FILL)
    diagram.label(185, 455, f"青の面積   p 値 = 1 − Φ(1.8) ≈ {1 - NORMAL.cdf(observed):.4f}",
                  size=21, anchor="start")
    diagram.write(MEAN_TESTS, "illuminance-z-test-p-value", 477,
                  "照度の Z 検定での臨界値、観測値と p 値")


def main():
    normal_table()
    sampling_mean_comparison()
    interval_methods()
    testing_errors()
    testing_steps()
    tea_p_value()
    mean_test_methods()
    z_rejection_directions()
    illuminance_p_value()


if __name__ == "__main__":
    main()
