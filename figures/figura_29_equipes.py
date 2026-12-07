"""Figura 'Mesmos dados, conclusões diferentes' — 29 equipes, mesmo dataset.
Dados: Silberzahn et al. (2018), AMPPS 1(3):337-356, Figura 2. doi:10.1177/2515245917747646
"""
import matplotlib.pyplot as plt
from matplotlib.patches import FancyBboxPatch, Polygon
from matplotlib import font_manager as fm

# equipe, OR, IC95% inf, IC95% sup
D = [(12,.89,.49,1.60),(17,.96,.77,1.19),(15,1.02,1.00,1.03),(10,1.03,1.01,1.05),
     (18,1.10,.98,1.27),(31,1.12,.88,1.43),(1,1.18,.95,1.41),(4,1.21,1.20,1.21),
     (14,1.21,.97,1.46),(11,1.25,1.05,1.49),(30,1.28,1.04,1.57),(6,1.28,.77,2.13),
     (26,1.30,1.08,1.56),(3,1.31,1.09,1.57),(23,1.31,1.10,1.56),(16,1.32,1.06,1.63),
     (2,1.34,1.10,1.63),(5,1.38,1.10,1.75),(24,1.38,1.11,1.72),(28,1.38,1.12,1.71),
     (32,1.39,1.10,1.75),(8,1.39,1.17,1.65),(20,1.40,1.15,1.71),(13,1.41,1.13,1.75),
     (25,1.42,1.19,1.71),(9,1.48,1.20,1.84),(7,1.71,1.70,1.72),(21,2.88,1.03,11.47),
     (27,2.93,.11,78.66)]

import sys, os, glob
ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
LANG = sys.argv[1] if len(sys.argv) > 1 else "pt"
TXT = {
 "pt": dict(eq="Chance igual\n(OR = 1)", x2="2× mais chance", x3="3× mais chance",
   sig="Resultado significativo (p < 0,05):\nárbitros dão mais cartões vermelhos\na jogadores de pele escura",
   ns="Resultado não significativo:\no IC 95% cruza a linha do 1", one="uma equipe", bar="barra = IC 95%",
   ci1="IC até\n11,5", ci2="IC até\n78,7", xl="29 equipes, ordenadas pela razão de chances (OR) estimada",
   title="Mesmos dados, resultados diferentes",
   sub="29 equipes de pesquisa receberam o mesmo banco de dados de futebol e a mesma pergunta: árbitros dão mais cartões\n"
       "vermelhos a jogadores de pele escura? Cada equipe escolheu seu próprio método — e cada uma chegou a uma estimativa diferente.",
   lsig="{} de 29 com p < 0,05", lns="{} de 29 com p ≥ 0,05",
   src="Dados: Silberzahn et al. (2018), Fig. 2 · Adaptado de FiveThirtyEight (2015)",
   out="figures/mesmos_dados_29_equipes"),
 "en": dict(eq="Equally likely\n(OR = 1)", x2="Twice as likely", x3="3× as likely",
   sig="Significant (p < 0.05):\nreferees give more red cards\nto dark-skinned players",
   ns="Not significant:\nthe 95% CI crosses 1", one="one team", bar="bar = 95% CI",
   ci1="CI to\n11.5", ci2="CI to\n78.7", xl="29 teams, sorted by estimated odds ratio (OR)",
   title="Same data, different results",
   sub="29 research teams received the same soccer dataset and the same question: are referees more likely to give red cards\n"
       "to dark-skinned players? Each team chose its own analysis — and each reached a different estimate.",
   lsig="{} of 29 with p < 0.05", lns="{} of 29 with p ≥ 0.05",
   src="Data: Silberzahn et al. (2018), Fig. 2 · Adapted from FiveThirtyEight (2015)",
   out="figures/same_data_29_teams"),
}
T = TXT[LANG]

INK, MUTED, GRID = "#1B2A4A", "#7B8798", "#E3E8F0"
SIG, NS, BAR = "#1A7FCB", "#B8C0CC", "#E3E8F0"
NAVY = "#12346B"
import glob
for f in glob.glob(os.path.join(ROOT, "app/www/fonts/*.ttf")):
    fm.fontManager.addfont(f)
FONT = ["Inter", "DejaVu Sans"]
plt.rcParams.update({"font.family": FONT, "text.color": INK})

YMAX, YMIN = 3.35, 0.0
fig, ax = plt.subplots(figsize=(16, 9), dpi=150)
fig.subplots_adjust(left=0.13, right=0.97, top=0.75, bottom=0.10)
ax.set_xlim(-0.8, len(D) - 0.2); ax.set_ylim(YMIN, YMAX)
for s in ax.spines.values(): s.set_visible(False)
ax.set_xticks([]); ax.set_yticks([])

for y in [0.25*i for i in range(1, 14)]:
    ax.axhline(y, color=GRID, lw=0.8, zorder=0)
for y, lw in [(1, 2.2), (2, 1.2), (3, 1.2)]:
    ax.axhline(y, color=INK if y == 1 else MUTED, lw=lw, zorder=1)

w = 0.62
for i, (t, orr, lo, hi) in enumerate(D):
    sig = lo > 1.0
    top, bot = min(hi, YMAX - 0.08), max(lo, YMIN + 0.02)
    if top - bot < 0.06: top, bot = orr + 0.03, orr - 0.03
    ax.add_patch(FancyBboxPatch((i - w/2, bot), w, top - bot,
                 boxstyle="round,pad=0,rounding_size=0.08", mutation_aspect=0.25,
                 fc=BAR, ec="none", zorder=2))
    if hi > YMAX - 0.08:   # IC truncado: seta
        ax.add_patch(Polygon([(i - w/2, top), (i + w/2, top), (i, top + 0.08)],
                     fc=BAR, ec="none", zorder=2))
    ax.scatter(i, orr, s=150, zorder=4, color=SIG if sig else NS,
               edgecolor="white", linewidth=2)

# rótulos do eixo (à esquerda)
lab = dict(ha="right", va="center", fontsize=15, transform=ax.get_yaxis_transform())
ax.text(-0.012, 1, T["eq"], fontweight="bold", **lab)
ax.text(-0.012, 2, T["x2"], color=MUTED, **lab)
ax.text(-0.012, 3, T["x3"], color=MUTED, **lab)

# anotações
ax.annotate(T["sig"],
            xy=(3, 1.03), xytext=(4.2, 2.45), fontsize=14, color=SIG, fontweight="bold",
            ha="left", va="center",
            arrowprops=dict(arrowstyle="-", color=SIG, lw=1.3, connectionstyle="arc3,rad=0.25"))
ax.annotate(T["ns"],
            xy=(1, 0.80), xytext=(2.6, 0.38), fontsize=14, color=MUTED, fontweight="bold",
            ha="left", va="center",
            arrowprops=dict(arrowstyle="-", color=MUTED, lw=1.3, connectionstyle="arc3,rad=-0.2"))
ax.annotate(T["one"], xy=(13, 1.62), xytext=(13, 2.02), fontsize=13, color=MUTED,
            ha="center", va="bottom", arrowprops=dict(arrowstyle="-|>", color=MUTED, lw=1))
ax.annotate(T["bar"], xy=(19.3, 1.72), xytext=(20.5, 2.25), fontsize=13, color=MUTED,
            ha="center", va="bottom", arrowprops=dict(arrowstyle="-", color=MUTED, lw=1))
ax.text(27, YMAX + 0.04, T["ci1"], fontsize=11, color=MUTED, ha="center", va="bottom", clip_on=False)
ax.text(28, YMAX + 0.04, T["ci2"], fontsize=11, color=MUTED, ha="center", va="bottom", clip_on=False)

ax.text(len(D)/2 - 0.5, -0.1, T["xl"],
        ha="center", va="top", fontsize=13, color=MUTED)

fig.text(0.03, 0.93, T["title"], fontsize=30, fontweight="bold", family=["Montserrat", "DejaVu Sans"], color=NAVY)
fig.text(0.03, 0.86,
         T["sub"],
         fontsize=15, color=MUTED, va="center", linespacing=1.4)
n_sig = sum(lo > 1 for _, _, lo, _ in D)
for x, c, t in [(0.03, SIG, T["lsig"].format(n_sig)), (0.19 if LANG == 'pt' else 0.18, NS, T["lns"].format(29-n_sig))]:
    fig.text(x, 0.03, "●", fontsize=16, color=c, va="baseline")
    fig.text(x + 0.017, 0.03, t, fontsize=13, color=INK, va="baseline")
fig.text(0.97, 0.03, T["src"],
         fontsize=11, color=MUTED, ha="right")

for ext in ("png", "svg", "pdf"):
    fig.savefig(os.path.join(ROOT, f"{T['out']}.{ext}"),
                facecolor="white", dpi=150 if ext == "png" else None)
