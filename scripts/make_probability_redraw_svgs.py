#!/usr/bin/env python3
"""Regenerate figures for the probability basics, variable, and density blocks."""

from itertools import permutations
from math import sqrt

from make_prob_ch8_svgs import (
    BLUE,
    BLUE_FILL,
    CONTINUOUS,
    GUIDE,
    INK,
    RED,
    RED_FILL,
    Diagram,
    Plot,
    gamma_density,
    key,
)

BASICS = "prob-basics"
VARIABLE = "prob-variable"


def probability_definitions():
    diagram = Diagram()
    rows = (
        ("古典的定義", "等確率の標本点と事象 A", "P(A) = R/N", "A に含まれる R 個を全 N 個で割る"),
        ("頻度による解釈", "同じ条件で繰り返す試行", "相対度数が近づく値", "A が起きた回数を試行回数で割る"),
        ("公理主義的定義", "標本空間 Ω と事象", "公理を満たす関数 P", "非負性, P(Ω) = 1, 可算加法性"),
    )
    diagram.label(48, 40, "定義・解釈", anchor="start")
    diagram.label(275, 40, "前提", anchor="start")
    diagram.label(555, 40, "確率の表し方", anchor="start")
    for index, (name, premise, expression, detail) in enumerate(rows):
        top = 58 + 94 * index
        diagram.rect(30, top, 900, 80, BLUE_FILL if index % 2 == 0 else "#ffffff")
        diagram.label(48, top + 46, name, size=22, anchor="start")
        diagram.label(275, top + 46, premise, size=21, anchor="start")
        diagram.label(555, top + 33, expression, size=23, anchor="start")
        diagram.label(555, top + 60, detail, size=18, anchor="start")
    diagram.write(BASICS, "probability-definitions", 348, "確率の定義と解釈")


def card(diagram, x, y, name):
    diagram.rect(x - 19, y - 18, 38, 36, BLUE_FILL)
    diagram.label(x, y + 7, name, size=22, math=True)


def permutation_tree():
    diagram = Diagram()
    cards = "ABCD"
    diagram.label(86, 38, "選び始め", size=22)
    diagram.label(314, 38, "1 枚目 (4 通り)", size=22)
    diagram.label(568, 38, "2 枚目 (各 3 通り)", size=22)
    diagram.label(804, 38, "順序付きの組", size=22)

    root_x, root_y = 86, 314
    for index, first in enumerate(cards):
        center = 112 + index * 134
        diagram.line(root_x, root_y, 295, center, stroke=GUIDE)
        for leaf, second in enumerate(name for name in cards if name != first):
            y = center + (leaf - 1) * 40
            diagram.line(333, center, 549, y, stroke=BLUE)
            card(diagram, 568, y, second)
            diagram.label(804, y + 7, f"({first}, {second})", size=23, math=True)
        card(diagram, 314, center, first)
    diagram.dot(root_x, root_y)
    diagram.label(480, 620, "4 × 3 = 12 通り", size=25)
    diagram.write(BASICS, "card-permutation-tree", 648, "4 枚から 2 枚を並べる樹形図")


def combination_group():
    diagram = Diagram()
    selected = "ABC"
    diagram.label(248, 44, "同じ 3 枚の順列 (6 通り)", size=24)
    diagram.label(718, 44, "選んだ 3 枚の組合せ (1 通り)", size=24)
    for index, order in enumerate(permutations(selected)):
        x = 82 + (index % 2) * 208
        y = 94 + (index // 2) * 62
        for offset, name in enumerate(order):
            card(diagram, x + 45 * offset, y, name)
    diagram.rect(627, 118, 182, 76, "#ffffff")
    for index, name in enumerate(selected):
        card(diagram, 673 + index * 45, 156, name)
    diagram.line(431, 156, 600, 156, arrow=True)
    diagram.label(480, 286, "すべての順列 60 通り ÷ 1 組あたり 6 通り = 10 組", size=23)
    diagram.write(BASICS, "card-combination-group", 310, "6 通りの順列を 1 つの組合せにまとめる")


def distribution_features():
    diagram = Diagram()
    sections = (
        ("値の中心", ("期待値", "中央値", "最頻値")),
        ("散らばり", ("分散", "標準偏差")),
        ("形", ("歪度", "尖度")),
    )
    row_spacing = 37
    for index, (name, measures) in enumerate(sections):
        x = 32 + 304 * index
        height = 110 + row_spacing * (len(measures) - 1)
        diagram.rect(x, 26, 288, height, "#ffffff")
        diagram.rect(x, 26, 288, 52, BLUE_FILL)
        diagram.label(x + 144, 60, name)
        for offset, measure in enumerate(measures):
            diagram.label(x + 144, 114 + row_spacing * offset, measure)
    diagram.write(VARIABLE, "distribution-features", 236, "分布の中心, 散らばり, 形を表す指標")


def probability_bars(plot, bars, width):
    for value, probability in bars:
        x = plot.x(value)
        y = plot.y(probability)
        plot.diagram.rect(x - width / 2, y, width, plot.bottom - y, BLUE_FILL)


def expectation_transform():
    diagram = Diagram()
    outcomes = range(1, 7)
    panels = (
        ("X", outcomes),
        ("X + 1", [outcome + 1 for outcome in outcomes]),
        ("2X", [2 * outcome for outcome in outcomes]),
    )
    for index, (name, values) in enumerate(panels):
        top = 58 + 178 * index
        plot = Plot(diagram, (106, top, 875, top + 84), (0, 12.3), 0.23)
        probability = 1 / len(values)
        mean = sum(values) / len(values)
        probability_bars(plot, [(value, probability) for value in values], 16)
        plot.guide(mean, 0.215)
        diagram.label(plot.x(mean), top - 13, f"E({name}) = {mean:g}", math=True)
        diagram.label(106, top - 15, name, math=True)
        plot.frame("", "", ticks=range(13), y_ticks=((0, "0"), (probability, "1/6")))
    diagram.label(24, 31, "確率", anchor="start", size=20)
    diagram.label(875, 563, "受取額 (万円)", anchor="end", size=22)
    diagram.write(VARIABLE, "die-expectation-transform", 587, "受取額を変換したときの期待値")


def central_values():
    diagram = Diagram()

    def symmetric_density(x):
        # Symmetric triangular density on [0, 6].
        return min(x, 6 - x) / 9

    def right_skewed_density(x):
        # Triangular density on [0, 6] with a peak at x = 1.
        return x / 3 if x <= 1 else (6 - x) / 15

    panels = (
        (84, "左右対称な分布", symmetric_density, (3, 3, 3)),
        (565, "右に裾を引く分布", right_skewed_density, (1, 6 - sqrt(15), 7 / 3)),
    )
    for left, title, density, (mode, median, mean) in panels:
        plot = Plot(diagram, (left, 119, left + 306, 324), (0, 6), 0.4)
        for low, high, fill in ((0, median, BLUE_FILL), (median, 6, RED_FILL)):
            diagram.path(
                [(plot.x(low), plot.bottom), *plot.sample(density, low, high),
                 (plot.x(high), plot.bottom)],
                stroke="none",
                fill=fill,
            )
        plot.curve(density)
        if mode == median == mean:
            diagram.line(plot.x(median), plot.bottom, plot.x(median), 83, dash="5 5")
            diagram.label(plot.x(median), 72, "最頻値・中央値・期待値", size=19)
        else:
            markers = (
                ("最頻値", mode, BLUE, None),
                ("中央値", median, INK, "5 5"),
                ("期待値", mean, RED, "2 4"),
            )
            for _, value, color, dash in markers:
                diagram.line(plot.x(value), plot.bottom, plot.x(value), plot.y(density(value)),
                             stroke=color, dash=dash)
            for index, (label, _, color, dash) in enumerate(markers):
                x = left - 8 + 110 * index
                diagram.line(x, 400, x + 26, 400, stroke=color, dash=dash)
                diagram.label(x + 33, 406, label, anchor="start", size=18)
        plot.frame("x", "密度 f(x)", ticks=range(7), y_ticks=(0, 0.1, 0.2, 0.3, 0.4))
        diagram.label(left + 153, 38, title)
    diagram.rect(220, 445, 25, 19, BLUE_FILL)
    diagram.label(255, 462, "中央値以下の面積 1/2", size=20, anchor="start")
    diagram.rect(522, 445, 25, 19, RED_FILL)
    diagram.label(557, 462, "中央値以上の面積 1/2", size=20, anchor="start")
    diagram.write(VARIABLE, "mode-median-mean", 490, "対称な分布と右裾の長い分布の中心")


def card_value_mass():
    diagram = Diagram()
    bars = tuple((value, count / 10) for value, count in ((-1, 2), (1, 4), (2, 4)))
    plot = Plot(diagram, (104, 65, 835, 286), (-1.5, 2.5), 0.5)
    probability_bars(plot, bars, 44)
    for value, probability in bars:
        diagram.label(plot.x(value), plot.y(probability) - 13, f"{probability:g}", math=True)
    plot.frame("x", "確率 p(x)", ticks=range(-1, 3), y_ticks=(0, 0.1, 0.2, 0.3, 0.4, 0.5))
    diagram.label(874, 321, "カードの値", anchor="end", size=20)
    diagram.write(VARIABLE, "card-value-mass", 349, "カードの値とその確率")


def density_moment_weights():
    diagram = Diagram()

    def density(x):
        # Symmetric triangular density on [0, 4], with mean 2.
        return min(x, 4 - x) / 4

    panels = (
        (84, "期待値への寄与", "x × 区間確率", "x", 0),
        (565, "分散への寄与", "(x − μ)² × 区間確率", "x − μ", 2),
    )
    for left, title, product, weight, start in panels:
        plot = Plot(diagram, (left, 107, left + 306, 318), (0, 4), 0.6)
        plot.area(density, 3, 3.2)
        plot.curve(density)
        plot.guide(3, 0.25)
        if start:
            plot.guide(2, 0.5)
            diagram.label(plot.x(2), 132, "μ = 2", math=True)
        y = 279
        diagram.line(plot.x(start), y, plot.x(3), y, stroke=RED)
        for endpoint in (start, 3):
            diagram.line(plot.x(endpoint), y - 6, plot.x(endpoint), y + 6, stroke=RED)
        diagram.label((plot.x(start) + plot.x(3)) / 2, y - 9, weight, math=True)
        plot.frame("x", "密度 f(x)", ticks=range(5), y_ticks=(0, 0.25, 0.5))
        center = left + 153
        diagram.label(center, 39, title)
        diagram.label(center, 398, "青い面積 = 区間 [3, 3.2] の確率", size=19)
        diagram.label(center, 434, f"寄与 ≈ {product}", size=21)
    diagram.write(CONTINUOUS, "density-moment-weights", 463, "区間確率で重み付けする期待値と分散")


def exponential_rates():
    diagram = Diagram()
    plot = Plot(diagram, (108, 62, 894, 414), (0, 6), 1.6)
    rates = ((0.5, RED, "2 4"), (1, BLUE, "9 5"), (1.5, INK, None))
    diagram.label(675, 89, "率 λ (1/時間)", size=20, anchor="start")
    for index, (rate, color, dash) in enumerate(rates):
        plot.curve(lambda x: gamma_density(x, 1, rate), stroke=color, dash=dash)
        key(diagram, 675, 126 + index * 35, f"λ = {rate:g}", stroke=color, dash=dash)
    plot.frame("", "密度 f(x) (1/時間)", ticks=range(7), y_ticks=(0, 0.5, 1, 1.5))
    diagram.label(894, 486, "待ち時間 x (時間)", size=22, anchor="end")
    diagram.write(CONTINUOUS, "exponential-rates", 510, "率の異なる指数分布の密度曲線")


def main():
    probability_definitions()
    permutation_tree()
    combination_group()
    distribution_features()
    expectation_transform()
    central_values()
    card_value_mass()
    density_moment_weights()
    exponential_rates()


if __name__ == "__main__":
    main()
