#!/usr/bin/env python3
"""Draw probability figures for the standardization and CLT lessons."""

from math import comb, sqrt
from random import Random

from make_giant_rabbit_svgs import bimodal
from make_prob_ch8_svgs import (
    BLUE, BLUE_FILL, CLT, INK, NORMAL, RED, RED_FILL,
    Diagram, Plot, cdf, gaussian, key,
)


def interval_marker(plot, start, end, y, label, color):
    d = plot.diagram
    left, right = plot.x(start), plot.x(end)
    d.line(left, y, right, y, stroke=color)
    for x in (left, right):
        d.line(x, y - 5, x, y + 5, stroke=color)
    d.label((left + right) / 2, y + 30, label)


def exam_score_density():
    d = Diagram()
    for left, exam, width, ratio_digits in ((78, "A", 10, 2), (548, "B", 8, 3)):
        half_width = width / 2
        density = lambda score: max(0, 1 - abs(score) / half_width) / half_width
        plot = Plot(d, (left, 108, left + 352, 266), (-6, 6), 0.28)
        center = plot.x(0)
        d.label(center, 36, f"試験 {exam}", size=28)
        plot.curve(density, stroke=BLUE)
        plot.guide(0, density(0))
        plot.guide(3, density(3))
        plot.frame("", "密度 (1/点)", (-width // 2, 0, 3, width // 2), (0.1, 0.2))
        d.label(center, 332, "平均からの得点差 (点)")
        interval_marker(plot, 0, 3, 355, "平均との差 3 点", BLUE)
        interval_marker(plot, -half_width, half_width, 408, f"範囲の幅 {width} 点", INK)
        d.label(center, 484, f"3 / {width} = {3 / width:.{ratio_digits}f}", math=True, size=30)
    d.write(NORMAL, "exam-score-density", 508, "三角形の得点分布で比べた得点差と範囲の幅")


def normal_standardization_curves():
    d = Diagram()
    key(d, 153, 39, "数学 N(30, 10²)", stroke=BLUE)
    key(d, 515, 39, "国語 N(50, 15²)", stroke=RED, dash="9 5")
    exams = ((30, 10, BLUE, None), (50, 15, RED, "9 5"))
    panels = (
        (134, "元の得点分布", "得点 X (点)", (-50, 110), (-50, 0, 30, 50, 100)),
        (428, "各分布の平均を引く", "中心化した得点 X − μ (点)", (-50, 110), (-50, 0, 50, 100)),
        (722, "各分布の標準偏差で割る", "標準得点 Z", (-4, 4), (-4, -2, 0, 2, 4)),
    )
    for index, (top, title, axis_label, domain, ticks) in enumerate(panels):
        d.label(480, top - 40, title, size=28)
        standard = index == 2
        peak = 0.45 if standard else 0.045
        plot = Plot(d, (104, top, 866, top + 148), domain, peak)
        if index:
            plot.guide(0, peak)
        for mean, sigma, stroke, dash in exams:
            center = mean if index == 0 else 0
            scale = 1 if standard else sigma
            plot.curve(gaussian(center, scale), stroke=stroke, dash=dash)
        y_ticks = (0.2, 0.4) if standard else (0.02, 0.04)
        y_label = "密度" if standard else "密度 (1/点)"
        plot.frame("", y_label, ticks, y_ticks)
        d.label(480, plot.bottom + 64, axis_label)
        if standard:
            d.label(742, top + 42, "ともに N(0, 1)", size=26)
    d.write(NORMAL, "normal-standardization-curves", 950, "2 つの得点分布の中心化と標準化")


def draw_histogram(plot, values, bin_width, *, density):
    bin_count = round((plot.high - plot.low) / bin_width)
    counts = [0] * bin_count
    for value in values:
        if plot.low <= value < plot.high:
            counts[int((value - plot.low) / bin_width)] += 1
    divisor = len(values) * bin_width if density else len(values)
    for index, count in enumerate(counts):
        if count:
            start = plot.low + index * bin_width
            left = plot.x(start)
            width = plot.x(start + bin_width) - left
            top = plot.y(count / divisor)
            plot.diagram.rect(left, top, width, plot.bottom - top, BLUE_FILL)


def rabbit_sample_means():
    d = Diagram()
    rng = Random(873)
    trials = 12_000

    # Use the same shape as the giant's figure, with t in [0, 1] mapped to kg.
    def sample_weight():
        while True:
            t = rng.random()
            if rng.uniform(0, 1.85) <= bimodal(t):
                return 1 + 4 * t

    midpoints = [(index + 0.5) / 1000 for index in range(1000)]
    weights = [bimodal(t) for t in midpoints]
    integral = sum(weights) / len(weights)
    mean = 1 + 4 * sum(t * weight for t, weight in zip(midpoints, weights)) / sum(weights)

    for index, n in enumerate((1, 2, 8, 32)):
        left = 87 + 460 * (index % 2)
        top = 107 + 300 * (index // 2)
        plot = Plot(d, (left, top, left + 354, top + 142), (1, 5), 3.0)
        label = "もとの体重の分布" if n == 1 else f"{n} 匹の標本平均"
        d.label(left + 177, top - 50, label, size=28)
        if n == 1:
            plot.curve(lambda x: bimodal((x - 1) / 4) / (4 * integral), stroke=BLUE)
        else:
            averages = [sum(sample_weight() for _ in range(n)) / n for _ in range(trials)]
            draw_histogram(plot, averages, 0.1, density=True)
        d.line(plot.x(mean), plot.bottom, plot.x(mean), top, dash="5 5")
        plot.frame("", "密度 (1/kg)", (1, 2, 3, 4, 5), (1, 2, 3))
        axis = "体重 (kg)" if n == 1 else "標本平均 (kg)"
        d.label(left + 177, plot.bottom + 65, axis)
    d.label(480, 656, "破線はもとの分布の平均です. 各ヒストグラムは 12,000 組の標本平均を集めています.", size=22)
    d.write(CLT, "bimodal-rabbit-sample-means", 676, "ウサギの体重の分布と標本平均の分布")


def waiting_times_one_sample():
    d = Diagram()
    rng = Random(875)
    n, trials, mean = 16, 12_000, 5
    observations = [rng.expovariate(1 / mean) for _ in range(n)]
    averages = [sum(rng.expovariate(1 / mean) for _ in range(n)) / n
                for _ in range(trials - 1)]
    first_mean = sum(observations) / n
    averages.insert(0, first_mean)
    for left, title, values, axis in (
        (78, "1 組の 16 人分の観測値", observations, "1 人の待ち時間 (分)"),
        (548, "12,000 組から 1 組につき平均 1 個", averages, "標本平均 (分)"),
    ):
        plot = Plot(d, (left, 125, left + 347, 288), (0, 30), 0.69)
        d.label(left + 174, 39, title, size=25)
        draw_histogram(plot, values, 2, density=False)
        plot.frame("", "相対度数", (0, 5, 10, 15, 20, 25, 30), (0.2, 0.4, 0.6))
        d.label(left + 174, 354, axis)
    d.label(480, 404, f"左の組の平均は約 {first_mean:.1f} 分で, 右の標本平均の 1 個です.")
    d.write(CLT, "waiting-times-in-one-sample", 432, "1 組の待ち時間と多くの組の標本平均")


def binomial_approximation_steps():
    d = Diagram()
    n, p = 40, 0.5
    example = (1, 0, 1, 1, 0)
    mean = n * p
    variance = n * p * (1 - p)
    d.label(480, 35, "コイン 1 回の結果", size=29)
    d.label(480, 74, "Xᵢ = 0 (裏), 1 (表)    表の確率 p = 1/2")
    d.line(480, 90, 480, 119, arrow=True)
    d.label(480, 151, "独立に投げた 40 回の結果を足す", size=29)
    terms = " + ".join(map(str, example))
    d.label(480, 191, f"S₄₀ = X₁ + X₂ + … + X₄₀    例 ({terms} + …)")
    d.line(480, 208, 270, 208)
    d.line(270, 208, 270, 232, arrow=True)
    for left, title, approximate in (
        (77, "表の回数の分布 Bi(40, 1/2)", False),
        (548, "正規近似 N(20, 10)", True),
    ):
        plot = Plot(d, (left, 339, left + 350, 507), (-1, 41), 0.145)
        d.label(left + 175, 271, title, size=25)
        for k in range(n + 1):
            mass = comb(n, k) * p**k * (1 - p)**(n - k)
            x = plot.x(k - 0.5)
            top = plot.y(mass)
            d.rect(x, top, plot.x(k + 0.5) - x, plot.bottom - top, BLUE_FILL)
        if approximate:
            plot.curve(gaussian(mean, sqrt(variance)), stroke=RED)
        y_label = "確率質量・密度" if approximate else "確率質量"
        plot.frame("", y_label, (0, 10, 20, 30, 40), (0.05, 0.10))
        d.label(left + 175, 571, "表の回数 (回)")
    d.line(455, 407, 487, 407, arrow=True)
    d.write(CLT, "binomial-normal-approximation-steps", 601, "ベルヌーイ試行の和と正規近似")


def normal_right_tail_subtraction():
    d = Diagram()
    bound = 2
    half = cdf(0)
    table_area = cdf(bound) - half
    tail_area = half - table_area
    panels = (
        (62, "右半分", 0, 4, BLUE_FILL, f"{half:.1f}"),
        (379, "数値表の面積", 0, bound, RED_FILL, f"{table_area:.4f}"),
        (695, "残る右裾", bound, 4, BLUE, f"{tail_area:.4f}"),
    )
    density = gaussian(0, 1)
    for left, title, start, end, fill, value in panels:
        plot = Plot(d, (left, 106, left + 202, 248), (-4, 4), 0.44)
        d.label(left + 101, 36, title, size=27)
        plot.area(density, start, end, fill)
        plot.curve(density)
        plot.guide(bound, density(bound))
        plot.frame("z", "φ(z)", (-4, 0, 2, 4), (0.2, 0.4))
        d.label(left + 101, 334, value, math=True, size=34)
        if start == bound:
            target = bound + 0.15
            d.label(890, 184, value, math=True, size=25)
            d.line(885, 192, plot.x(target), plot.y(density(target) / 2), arrow=True)
    d.label(321, 334, "−", math=True, size=34)
    d.label(638, 334, "≈", math=True, size=34)

    d.line(480, 380, 480, 349, arrow=True)
    d.label(285, 443, "数値表 (抜粋)", anchor="end")
    for row, values in enumerate((
        ("z", "0.00", "0.01"),
        ("1.9", f"{cdf(1.9) - half:.4f}", f"{cdf(1.91) - half:.4f}"),
        ("2.0", f"{table_area:.4f}", f"{cdf(bound + 0.01) - half:.4f}"),
    )):
        for col, value in enumerate(values):
            left, top = 300 + col * 120, 386 + row * 42
            if (row, col) == (2, 1):
                fill = RED_FILL
            else:
                fill = "#f4f7fb" if row == 0 or col == 0 else "white"
            d.rect(left, top, 120, 42, fill)
            d.label(left + 60, top + 29, value, math=True)
    d.write(CLT, "normal-right-tail-subtraction", 535, "数値表の面積を引いて標準正規分布の右裾を求める")


def independent_joint_probabilities():
    d = Diagram()
    left, top = 72, 64
    row_header_width, cell_width = 168, 318
    header_height, row_height = 48, 98
    symbols = "pquvUV"
    d.label(558, 38, "V の値 v", size=26, italic_symbols=symbols)

    d.rect(left, top, row_header_width, header_height, "#f4f7fb")
    d.label(left + row_header_width / 2, top + 33, "U の値 u", italic_symbols=symbols)
    column_values = ("v₁", "v₂")
    for col, v in enumerate(column_values):
        x = left + row_header_width + col * cell_width
        d.rect(x, top, cell_width, header_height, "#f4f7fb")
        d.label(x + cell_width / 2, top + 33, v, math=True, size=26, italic_symbols=symbols)

    for row, u in enumerate(("u₁", "u₂")):
        y = top + header_height + row * row_height
        d.rect(left, y, row_header_width, row_height, "#f4f7fb")
        d.label(left + row_header_width / 2, y + 57, u, math=True, size=26, italic_symbols=symbols)
        for col, v in enumerate(column_values):
            x = left + row_header_width + col * cell_width
            probability = f"p({u})q({v})"
            d.rect(x, y, cell_width, row_height / 2, BLUE_FILL)
            d.label(x + cell_width / 2, y + 33, probability, math=True, size=27,
                    italic_symbols=symbols)
            d.rect(x, y + row_height / 2, cell_width, row_height / 2, "white")
            d.label(x + cell_width / 2, y + 82, f"{u}{v} × {probability}", math=True, size=27,
                    italic_symbols=symbols)

    d.label(480, 354, "各セルの上段は同時確率, 下段は積 uv に同時確率を掛けた値です.",
            size=23, italic_symbols=symbols)
    d.write(CLT, "independent-joint-probabilities", 379, "独立な U, V の同時確率と積の期待値")


def main():
    exam_score_density()
    normal_standardization_curves()
    rabbit_sample_means()
    waiting_times_one_sample()
    independent_joint_probabilities()
    binomial_approximation_steps()
    normal_right_tail_subtraction()


if __name__ == "__main__":
    main()
