"""Static figures for the p-value talk (EN). Run: python3 figures/make_figures.py"""
import glob, os
import matplotlib.pyplot as plt
from matplotlib import font_manager as fm
from matplotlib.patches import FancyBboxPatch, Polygon

for f in glob.glob(os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "app/www/fonts/*.ttf")):
    fm.fontManager.addfont(f)
OUT = os.path.dirname(os.path.abspath(__file__))
INK, MUTED, GRID = "#1B2A4A", "#7B8798", "#E3E8F0"
SIG, NS, BAR = "#1A7FCB", "#B8C0CC", "#E3E8F0"
NAVY = "#12346B"
plt.rcParams.update({"font.family": ["Inter", "DejaVu Sans"], "text.color": INK})


def save(fig, name):
    for ext in ("png", "svg"):
        fig.savefig(f"{OUT}/{name}.{ext}", facecolor="white", dpi=150 if ext == "png" else None)
    plt.close(fig)


# ---------------------------------------------------------------- 1. evidence scale
def evidence_scale(lang="en"):
    # Rigollet, MITx 18.6501x, Unit 4 slide 19 ("The evidence scale")
    pt = lang == "pt"
    names = (["quase nenhuma", "fraca", "forte", "muito forte", "indiscutível"] if pt else
             ["almost none", "weak", "strong", "very strong", "undisputable"])
    bands = list(zip([1.0, 0.10, 0.05, 0.01, 0.001], [0.10, 0.05, 0.01, 0.001, 0.0001], names,
                     ["#eef2f1", "#c9e9df", "#7fcdb4", "#2fa983", "#0b6e52"]))
    import math
    L = lambda p: -math.log10(p)
    fig, ax = plt.subplots(figsize=(16, 9), dpi=150)
    fig.subplots_adjust(left=0.05, right=0.95, top=0.78, bottom=0.10)
    ax.set_xlim(0, 4); ax.set_ylim(0, 0.88)
    ax.axis("off")
    for hi, lo, lab, c in bands:
        x0, x1 = L(hi), L(lo)
        ax.add_patch(FancyBboxPatch((x0 + 0.012, 0.30), x1 - x0 - 0.024, 0.40,
                     boxstyle="round,pad=0,rounding_size=0.02", mutation_aspect=4,
                     fc=c, ec="none"))
        dark = lab in names[3:]
        ax.text((x0 + x1) / 2, 0.50, lab, ha="center", va="center", fontsize=22 if (x1 - x0) > 0.4 else 19,
                fontweight="bold", color="white" if dark else INK)
    ticks = [(p, (s.replace(".", ",") if pt else s)) for p, s in
             [(1, "1"), (0.1, "0.10"), (0.05, "0.05"), (0.01, "0.01"), (0.001, "0.001"), (0.0001, "0.0001")]]
    for p, s in ticks:
        ax.plot([L(p)] * 2, [0.24, 0.29], color=MUTED, lw=1.2)
        ax.text(L(p), 0.20, s, ha="center", va="top", fontsize=17, color=INK)
    ax.text(2, 0.04, "p-valor  (escala log — p menor à direita)" if pt else "p-value  (log scale — smaller p to the right)", ha="center", fontsize=15, color=MUTED)
    ax.text(0, 0.78, "Evidência contra H₀" if pt else "Evidence against H₀", fontsize=16, color=MUTED, fontweight="bold")
    ax.annotate("", xy=(4, 0.79), xytext=(1.25, 0.79),
                arrowprops=dict(arrowstyle="-|>", color=MUTED, lw=1.5))
    fig.text(0.05, 0.92, "A escala de evidência" if pt else "The evidence scale", fontsize=32, fontweight="bold", family=["Montserrat", "DejaVu Sans"], color=NAVY)
    fig.text(0.05, 0.84, ("Uma conversão mental comum de p-valor para força de evidência. É uma regra prática, não uma lei:\n"
             "o mesmo p significa coisas diferentes com n, conhecimento prévio e desenhos de estudo diferentes.") if pt else
             ("A common mental conversion from p-value to strength of evidence. It is a rule of thumb, not a law:\n"
             "the same p means different things with different n, priors and study designs."),
             fontsize=16, color=MUTED, va="center", linespacing=1.4)
    fig.text(0.95, 0.04, ("Adaptado de P. Rigollet, MITx 18.6501x Fundamentals of Statistics, Unidade 4 (\"The evidence scale\")" if pt else
             "Adapted from P. Rigollet, MITx 18.6501x Fundamentals of Statistics, Unit 4 (\"The evidence scale\")"),
             fontsize=12, color=MUTED, ha="right")
    save(fig, "evidence_scale" + ("_pt" if pt else ""))


# ---------------------------------------------------------------- 2. ASA statement
def asa(lang="en"):
    P = [("Incompatibility, not truth", "A p-value measures how incompatible the data are with a specified statistical model."),
         ("Not P(H₀ is true)", "It is neither the probability that the hypothesis is true nor that the data arose by chance alone."),
         ("No bright lines", "Conclusions and decisions should not rest only on whether p crosses a threshold."),
         ("Full transparency", "Proper inference requires reporting all analyses performed, not only the significant ones."),
         ("Not effect size", "A p-value does not measure the size of an effect or the importance of a result."),
         ("Not evidence by itself", "On its own, a p-value is not a good measure of evidence for a model or hypothesis.")]
    pt = lang == "pt"
    if pt:
        P = [("Incompatibilidade, não verdade", "O p-valor indica o quão incompatíveis os dados são com um modelo estatístico especificado."),
             ("Não é P(H₀ verdadeira)", "Não é a probabilidade de a hipótese ser verdadeira, nem de os dados terem surgido só por acaso."),
             ("Sem linhas mágicas", "Conclusões e decisões não devem depender apenas de o p cruzar um limiar."),
             ("Transparência total", "Inferência adequada exige relatar todas as análises feitas, não só as significativas."),
             ("Não é tamanho de efeito", "O p-valor não mede o tamanho de um efeito nem a importância de um resultado."),
             ("Não é evidência sozinho", "Isoladamente, o p-valor não é uma boa medida de evidência sobre um modelo ou hipótese.")]
    fig = plt.figure(figsize=(16, 9), dpi=150)
    fig.text(0.05, 0.92, "Seis princípios sobre o p-valor" if pt else "Six principles on p-values", fontsize=32, fontweight="bold", family=["Montserrat", "DejaVu Sans"], color=NAVY)
    fig.text(0.05, 0.855, ("American Statistical Association, 2016 — a primeira vez que a ASA se posicionou oficialmente "
             "sobre uma prática estatística específica") if pt else ("American Statistical Association, 2016 — the first time the ASA took an official "
             "position on a specific statistical practice"), fontsize=16, color=MUTED, va="center")
    for i, (h, b) in enumerate(P):
        col, row = i % 2, i // 2
        x, y = 0.05 + col * 0.46, 0.70 - row * 0.19
        fig.text(x, y, str(i + 1), fontsize=40, fontweight="bold", family=["Montserrat", "DejaVu Sans"], color=SIG, va="top")
        fig.text(x + 0.045, y - 0.005, h, fontsize=19, fontweight="bold", family=["Montserrat", "DejaVu Sans"], color=NAVY, va="top")
        fig.text(x + 0.045, y - 0.055, b, fontsize=14.5, color=MUTED, va="top", wrap=True)
        fig.texts[-1]._get_wrap_line_width = lambda: 0.37 * 16 * 150
    fig.add_artist(plt.Line2D([0.05, 0.95], [0.155, 0.155], color=GRID, lw=1.5))
    fig.text(0.05, 0.10, "“…taken by itself offers only weak evidence against the null hypothesis”",
             fontsize=19, style="italic", color=INK, va="center")
    fig.text(0.05, 0.055, "— sobre um p-valor próximo de 0,05, Wasserstein & Lazar (2016)" if pt else "— on a p-value near 0.05, Wasserstein & Lazar (2016)",
             fontsize=13, color=MUTED, va="center")
    fig.text(0.95, 0.03, ("Princípios parafraseados de" if pt else "Principles paraphrased from") + " Wasserstein & Lazar (2016), The American Statistician 70(2):129–133",
             fontsize=11, color=MUTED, ha="right")
    save(fig, "asa_principles" + ("_pt" if pt else ""))


if __name__ == "__main__":
    for lang in ("en", "pt"):
        evidence_scale(lang); asa(lang)
