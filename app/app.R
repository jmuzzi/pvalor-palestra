# O p-valor além do 0,05 — apresentação interativa (Shiny)
# João Muzzi, Ph.D · Pós-Graduação em Parasitologia, Patologia e Microbiologia – UFPR
# Rodar: shiny::runApp("app")   ·   Navegação: ← → · T esconde o menu · N notas · F tela cheia

library(shiny)
library(ggplot2)
library(patchwork)
library(plotly)
library(pwr)

# ---------------------------------------------------------------- identidade visual (Quantum)
NAVY <- "#12346B"; BLUE <- "#1A7FCB"; CYAN <- "#0EA9D0"; TEAL <- "#17C39A"
INK <- "#1B2A4A"; TEXT <- "#3A4A6B"; MUTED <- "#7B8798"; LINE <- "#E3E8F0"
SIG <- BLUE; NS <- "#B8C0CC"; RED <- "#C2410C"; REDF <- "#F4C7B8"
RAMP <- c("#9FD8EA", CYAN, BLUE, NAVY)

for (f in c("Inter", "Montserrat"))
  systemfonts::register_font(f, plain = sprintf("www/fonts/%s-Regular.ttf", f),
                             bold = sprintf("www/fonts/%s-Bold.ttf", f))
options(shiny.useragg = TRUE)

theme_q <- theme_minimal(base_family = "Inter", base_size = 15) +
  theme(plot.title = element_text(family = "Montserrat", face = "bold", colour = NAVY, size = rel(1.15)),
        plot.subtitle = element_text(colour = MUTED, size = rel(0.88)),
        axis.text = element_text(colour = TEXT), axis.title = element_text(colour = TEXT),
        panel.grid.minor = element_blank(), panel.grid.major = element_line(colour = LINE),
        legend.position = "top", strip.text = element_text(family = "Montserrat", face = "bold", colour = NAVY, size = rel(0.85)))
theme_set(theme_q)
# escala de fonte dos gráficos (teclas + e − na apresentação)
tq <- function(k) theme(text = element_text(size = 15 * k))

# ---------------------------------------------------------------- formatação pt-BR
fmt  <- function(x, d = 2) formatC(x, format = "f", digits = d, decimal.mark = ",", big.mark = ".")
fmtp <- function(p) ifelse(p < 1e-4, "&lt; 0,0001", fmt(p, 4))
pct  <- function(x, d = 0) paste0(fmt(100 * x, d), "%")
lab_br <- scales::label_number(decimal.mark = ",", big.mark = ".")
pcls <- function(p, a = 0.05) ifelse(p < a, "sig", "ns")

# ---------------------------------------------------------------- simulações (replicar.R)
read_chunks <- function(file) {
  l <- readLines(file, encoding = "UTF-8"); i <- grep("^## ---- (.+) ----$", l)
  e <- c(i[-1] - 1, length(l))
  setNames(lapply(seq_along(i), \(k) trimws(paste(l[(i[k] + 1):e[k]], collapse = "\n"))),
           sub("^## ---- (.+) ----$", "\\1", l[i]))
}
CH <- read_chunks("replicar.R")
cache <- "cache/resultados.rds"
if (file.exists(cache) && file.mtime(cache) > file.mtime("replicar.R")) {
  R <- readRDS(cache)
} else {
  message("Rodando as simulações de replicar.R (só na primeira vez)...")
  base <- new.env(); eval(parse(text = CH$setup), envir = base)
  grDevices::pdf(NULL)
  R <- lapply(CH[names(CH) != "setup"], function(code) {
    env <- new.env(parent = base); utils::capture.output(eval(parse(text = code), envir = env)); as.list(env)
  })
  grDevices::dev.off()
  dir.create("cache", showWarnings = FALSE); saveRDS(R, cache)
}

# ---------------------------------------------------------------- componentes
qtable <- function(df, num = NULL, class = NULL, row_class = NULL) {
  num <- if (is.null(num)) rep(FALSE, ncol(df)) else names(df) %in% num
  tags$table(class = paste("qtable", class),
    tags$thead(tags$tr(lapply(seq_along(df), \(j) tags$th(class = if (num[j]) "num", HTML(names(df)[j]))))),
    tags$tbody(lapply(seq_len(nrow(df)), \(i) tags$tr(class = row_class[i],
      lapply(seq_along(df), \(j) tags$td(class = if (num[j]) "num", HTML(as.character(df[i, j]))))))))
}
code_box <- function(chunk, extra = NULL)
  tags$details(class = "code", tags$summary("Código R para replicar"),
               tags$pre(tags$code(paste0("library(pwr)\n\n", CH[[chunk]], if (!is.null(extra)) paste0("\n\n", extra)))))
notes <- function(...) div(class = "notes", HTML(paste0(...)))

slide <- function(id, sec, num, title, ..., tag = NULL, cls = NULL)
  div(class = paste("slide", cls), id = id, `data-sec` = sec,
      div(class = "slide-head", if (!is.null(num)) span(class = "num", num), h2(HTML(title)),
          if (!is.null(tag)) span(class = "tag", tag)),
      div(class = "slide-body", ...))

# ---------------------------------------------------------------- estrutura (menu lateral)
SECOES <- list(
  list(id = "s0", t = "Abertura", time = "",
       sub = list(c("titulo", "O p-valor além do 0,05"), c("intro", "O que aconteceu com ele?"))),
  list(id = "s1", t = "1 · Aquecimento", time = "3 min · 0:03", sub = list(c("quiz", "O que significa p = 0,03?"))),
  list(id = "s2", t = "2 · O que é o p-valor", time = "6 min · 0:09", sub = list(c("definicao", "Definição e caudas"))),
  list(id = "s3", t = "3 · O limiar e a evidência", time = "6 min · 0:15",
       sub = list(c("escala", "A escala de evidência"),
                  c("vigen", "Evidência de quê?"), c("contexto", "O limiar depende do contexto"),
                  c("salmao", "O salmão morto"))),
  list(id = "s4", t = "4 · p é função de n", time = "10 min · 0:25",
       sub = list(c("formulas", "Olhe as fórmulas"), c("hb", "Mesma diferença, n diferente"),
                  c("pvsn", "Como p cai com n"), c("simulador", "Simulador"))),
  list(id = "s5", t = "5 · Erros e poder", time = "11 min · 0:36",
       sub = list(c("erros", "Duas formas de errar"), c("feijao", "Poder: o exemplo do feijão"),
                  c("quantos", "Quantos animais eu preciso?"), c("curvas", "Curvas de poder"),
                  c("convencao", "Fisher × Neyman–Pearson"), c("maldicao", "A maldição do vencedor"))),
  list(id = "s6", t = "6 · Meta-análise", time = "4 min · 0:40",
       sub = list(c("meta", "Estudos fracos que se somam"), c("meta-quando", "Quando ajuda, quando engana"))),
  list(id = "s7", t = "7 · Mesmos dados, resultados diferentes", time = "5 min · 0:45",
       sub = list(c("equipes-metodo", "O estudo das 29 equipes"), c("equipes", "29 equipes, 29 respostas"),
                  c("hack", "Hackeie a ciência"), c("phacking", "Escolhas inocentes"))),
  list(id = "s8", t = "8 · A posição da ASA", time = "1 min · 0:46", sub = list(c("asa", "Seis princípios"))),
  list(id = "s9", t = "9 · E então?", time = "4 min · 0:50",
       sub = list(c("fazer", "O que fazer"), c("refs", "Referências"), c("fim", "Estatística está em todo lugar")))
)
toc <- div(class = "toc",
  div(class = "toc-brand", tags$img(src = "img/simbolo-cor.svg", alt = ""), span("O p-valor", tags$br(), "além do 0,05")),
  lapply(SECOES, \(s) div(class = "toc-sec", `data-sec` = s$id,
    a(href = "#", `data-target` = s$sub[[1]][1], span(s$t), span(class = "t", s$time)),
    if (length(s$sub) > 1) div(class = "toc-sub", lapply(s$sub, \(x) a(href = "#", `data-target` = x[1], x[2]))))))

# ---------------------------------------------------------------- slides
S <- list()

# ===== abertura
S$titulo <- div(class = "slide title-slide", id = "titulo", `data-sec` = "s0",
  p(class = "eyebrow", "Seminários · Pós-Graduação em Parasitologia, Patologia e Microbiologia – UFPR"),
  h1("O p-valor além do 0,05"), div(class = "grad-bar"),
  p(class = "sub", "O que o p-valor diz, o que ele não diz, e por que ele depende tanto do n"),
  p(class = "who", "João Muzzi, Ph.D"), p(class = "when", "Outubro 2026"),
  tags$img(class = "logo", src = "img/horizontal-cor.svg", alt = "Quantum Data Science"))

S$intro <- slide("intro", "s0", NULL, "O que aconteceu com ele?",
  tags$p(class = "small", style = "color:#7B8798", "[Imagem de terceiros omitida no repositório público: meme “What happened to him? — P > 0.05”]"),
  notes("O meme brinca com a ideia de que um resultado com p > 0,05 \"morreu\": foi descartado, ficou na gaveta ou foi lido como prova de que não há efeito. ",
        "A palestra discute por que essa leitura em preto e branco (significativo ou não) esconde a maior parte da informação que os dados trazem."))

# ===== 1
S$quiz <- slide("quiz", "s1", "1", "O que significa <i>p</i> = 0,03?", tag = "3 min · até 0:03",
  p(class = "lead", "Um laboratório compara a carga parasitária entre camundongos tratados e não tratados e relata ",
    tags$b("p = 0,03"), ". Quais afirmações estão corretas? ", tags$i("(mãos para cima, uma de cada vez)")),
  tags$ol(class = "quiz",
    tags$li(`data-ok` = "0", "A probabilidade de a hipótese nula ser verdadeira é de 3%."),
    tags$li(`data-ok` = "0", "Há 97% de probabilidade de o tratamento realmente funcionar."),
    tags$li(`data-ok` = "0", "Se repetíssemos o experimento, obteríamos um resultado significativo em 97% das vezes."),
    tags$li(`data-ok` = "0", "A probabilidade de o resultado ser fruto apenas do acaso é de 3%."),
    tags$li(`data-ok` = "1", "Se a hipótese nula fosse verdadeira (e as premissas do modelo valessem), uma diferença pelo menos tão grande quanto esta apareceria em 3% dos experimentos.")),
  tags$button(id = "revelar", class = "btn btn-outline-primary", "Revelar"),
  div(id = "revelado", style = "display:none", class = "callout",
      "Só a afirmação 5 está correta. Em Haller & Krauss (2002), ", tags$b("todos"), " os estudantes de psicologia e ",
      tags$b("80% dos professores de estatística"), " endossaram pelo menos uma afirmação falsa desse tipo."),
  notes("<b>Por que 1, 2 e 4 estão erradas:</b> o p-valor é calculado <i>supondo</i> que H₀ é verdadeira. Ele não pode, ao mesmo tempo, dizer qual a probabilidade de H₀ (ou de H1) ser verdadeira. ",
        "\"Acaso\" é justamente o modelo H₀, então a afirmação 4 é a 1 com outras palavras. ",
        "<b>Por que a 3 está errada:</b> a chance de repetir um resultado significativo é o <i>poder</i> do estudo, que depende do efeito real e do n. ",
        "Mesmo se o efeito verdadeiro fosse exatamente o observado, um p = 0,03 seria replicado só em cerca de 58% das vezes. ",
        "<b>A 5 está correta:</b> o p descreve quão incomum seria o resultado num mundo em que H₀ vale."))

# ===== 2
S$definicao <- slide("definicao", "s2", "2.1", "O que o p-valor é — e o que ele não é", tag = "6 min · até 0:09",
  p(class = "big", "p = P( resultado pelo menos tão extremo | H₀ e as premissas do modelo são verdadeiras )"),
  div(class = "cols cols-2-3 cols-eq",
    div(
      p("Exemplo genérico: a altura média de homens adultos é ", tags$b("1,73 m"), " (DP = 7 cm). ",
        "Medimos ", tags$b("25 homens"), " de uma região e a média da amostra foi maior."),
      p(tags$b("H₀:"), " a média dessa região também é 1,73 m."),
      div(class = "controls",
        sliderInput("media_obs", "Média observada na amostra (m)", min = 1.60, max = 1.80, value = 1.76, step = 0.01, sep = "", ticks = FALSE, width = "260px")),
      uiOutput("p_altura"),
      uiOutput("leitura_altura")),
    div(class = "fill-col", plotOutput("plot_altura", height = "100%"))),
  code_box("altura"),
  notes("<b>Unicaudal</b> responde: <i>a média dessa região é MAIOR que 1,73 m?</i> Só desvios num sentido contam como evidência; o p é a área de uma cauda. ",
        "<b>Bicaudal</b> responde: <i>a média dessa região é DIFERENTE de 1,73 m, para mais ou para menos?</i> Desvios nos dois sentidos contam; o p é a soma das duas caudas, o dobro do unicaudal. ",
        "O sentido do teste unicaudal tem de ser justificado e fixado <i>antes</i> de ver os dados. Escolhê-lo depois, porque o bicaudal \"não deu\", dobra a chance de falso positivo. ",
        "Com a média observada acima de 1,73 m, o p bicaudal é sempre o dobro do unicaudal: a mesma amostra pode ser \"significativa\" num teste e não no outro. ",
        "<br><b>Onde o p-valor vive:</b> não na distribuição dos indivíduos (em cima), e sim na distribuição das médias de amostras (embaixo), cuja largura é σ/√n. ",
        "Quanto maior o n, mais estreita essa curva, e por isso o p depende tanto do tamanho da amostra (seção 4). ",
        "Se H₀ for verdadeira, os p-valores se distribuem de forma uniforme entre 0 e 1: 5% dos experimentos dão p < 0,05 por puro acaso."))

# ===== 3
escala <- data.frame(
  `p-valor` = c("&gt; 0,10", "0,05 a 0,10", "0,01 a 0,05", "&lt; 0,01"),
  `Evidência contra H₀` = c("quase nenhuma", "fraca", "forte", "muito forte"), check.names = FALSE)
S$escala <- slide("escala", "s3", "3.1", "A escala de evidência", tag = "6 min · até 0:15",
  p(class = "lead", "Uma conversão mental comum de p-valor para força de evidência. É uma regra prática, não uma lei."),
  tags$table(class = "qtable", style = "max-width:720px",
    tags$thead(tags$tr(tags$th("p-valor"), tags$th("Evidência contra H₀"))),
    tags$tbody(
      tags$tr(style = "background:#F5F7FB", tags$td("&gt; 0,10" |> HTML()), tags$td("quase nenhuma")),
      tags$tr(style = "background:#D6EEF6", tags$td("0,05 a 0,10"), tags$td("fraca")),
      tags$tr(style = "background:#8FD0E6", tags$td("0,01 a 0,05"), tags$td(tags$b("forte"))),
      tags$tr(style = "background:#1A7FCB;color:#fff", tags$td(HTML("&lt; 0,01")), tags$td(tags$b("muito forte"))))),
  p(class = "small muted", "Adaptado de P. Rigollet, ", tags$i("Fundamentals of Statistics"), " (MITx 18.6501x), Unidade 4, \"The evidence scale\"."),
  div(class = "callout", "Ainda existe uma classificação para p < 0,001 como evidência ", tags$b("\"indiscutível\""),
      ". Será que existe evidência indiscutível? E evidência ", tags$i("de quê"), "?"),
  notes("A escala é uma regra prática para traduzir o p em força de evidência. Ela reforça que o p é contínuo: ",
        "p = 0,049 e p = 0,051 trazem praticamente a mesma evidência, embora caiam em lados opostos do 0,05. ",
        "A pergunta que fica: evidência de quê? O p mede incompatibilidade dos dados com um modelo, não a verdade de uma hipótese científica."))

S$vigen <- slide("vigen", "s3", "3.2", "Evidência forte… de quê?",
  div(class = "cols cols-3-2",
    tags$figure(tags$img(src = "img/vigen_willsmith_kosovo.png", alt = "Filmes de Will Smith × geração de eletricidade no Kosovo"),
      tags$figcaption(HTML('Tyler Vigen, <i>Spurious Correlations</i>, <a href="https://www.tylervigen.com/spurious/correlation/5860_the-number-of-movies-will-smith-appeared-in_correlates-with_electricity-generation-in-kosovo" target="_blank">correlação #5860</a>. Licença CC BY 4.0. Fontes: The Movie DB e Energy Information Administration.'))),
    div(
      p(class = "big", "r = 0,85 · p = 0,0001"),
      p("Número de filmes com Will Smith × eletricidade gerada no Kosovo, 2008–2021 (n = 14 anos)."),
      p("p < 0,001: pela escala completa do curso, evidência ", tags$b("\"indiscutível\""), " contra H₀ (\"não há correlação\")."),
      div(class = "callout warn", "O p-valor só responde se os dados são compatíveis com ", tags$b("aquele modelo"),
          ". Ele não diz se a relação é causal, plausível ou importante, nem quantas outras correlações foram testadas até achar esta."),
      p(class = "small", "Explore mais em ", a(href = "https://www.tylervigen.com/spurious-correlations", target = "_blank", "tylervigen.com/spurious-correlations")))),
  notes("O p exato vem do teste da correlação de Pearson: t = r√(n−2)/√(1−r²) = 5,55 com 12 graus de liberdade, p = 0,00012. ",
        "Tyler Vigen cruzou milhares de séries temporais públicas e exibe as que, por acaso, andam juntas. ",
        "Com tantas comparações, correlações fortes e \"significativas\" aparecem inevitavelmente. ",
        "Séries curtas e com tendência no tempo (ambas variando ao longo dos anos) facilitam ainda mais correlações altas. ",
        "Correlação não implica causa, e um p pequeno não diz nada sobre plausibilidade."))

S$contexto <- slide("contexto", "s3", "3.3", "O limiar deveria depender do contexto",
  qtable(data.frame(
    Contexto = c("Exploratório / geração de hipóteses", "Estudo confirmatório convencional", "Afirmações rigorosas, decisões caras",
                 "\"Novas descobertas\" (Benjamin et al., 2018)", "Estudos de associação genômica (GWAS)", "Física de partículas (\"5σ\")"),
    `α típico` = c("0,10", "0,05", "0,01", "0,005", "5 × 10⁻⁸", "≈ 3 × 10⁻⁷"),
    `Por quê` = c("Perder uma pista custa mais que um alarme falso", "Convenção de Fisher", "Consequências clínicas ou regulatórias",
                  "0,05 dá evidência fraca quando a chance prévia da hipótese é baixa", "~1 milhão de testes independentes (Bonferroni)",
                  "Afirmações extraordinárias, espaço de busca enorme"), check.names = FALSE)),
  p(class = "lead", "Repare nas duas últimas linhas: o limiar fica mais rígido quanto ", tags$b("mais testes"), " se faz."),
  notes("Com m testes independentes a α = 0,05, a chance de pelo menos um falso positivo é 1 − 0,95<sup>m</sup>: 40% com 10 testes, 64% com 20. ",
        "A correção de Bonferroni divide α pelo número de testes; o limiar de 5 × 10⁻⁸ dos GWAS é 0,05 / 1.000.000. ",
        "Benjamin et al. (2018) argumentam que, quando a hipótese testada é pouco provável a priori, p = 0,05 corresponde a uma evidência fraca, e propõem 0,005 para \"novas descobertas\"."))

sal <- R$salmao$voxels
S$salmao <- slide("salmao", "s3", "3.4", "O salmão morto que \"pensava\"",
  div(class = "cols",
    div(
      tags$figure(tags$p(class = "small", style = "color:#7B8798", "[Imagem de terceiros omitida no repositório público: figura do salmão de Bennett et al. (2010)]"),
        tags$figcaption("Em vermelho, as regiões \"ativas\" no cérebro do salmão morto. Bennett CM, Baird AA, Miller MB, Wolford GL, pôster no Human Brain Mapping 2009; J Serendipitous Unexpected Results 1(1):1–5, 2010. Ig Nobel de Neurociência, 2012.")),
      p("Os pesquisadores usaram ", tags$b("ressonância magnética funcional"), " para procurar sinais de ativação em regiões do cérebro de um ",
        tags$b("salmão-do-atlântico morto"), " enquanto ele era \"confrontado\" com fotos de pessoas em situações sociais.")),
    div(
      div(class = "callout warn", "O cérebro foi dividido em ", tags$b("milhares de pontos"), ", e cada ponto foi testado separadamente. ",
          "Sem corrigir para tantos testes, ", tags$b("alguns pontos do salmão morto \"acenderam\""), ". Com a correção, nenhum."),
      p(tags$b("Simulação: 130.000 pontos"), " (um exame típico) ", tags$b("sem nenhum efeito real")),
      qtable(data.frame(
        Critério = c("p &lt; 0,05, sem correção", "p &lt; 0,001, sem correção", "Com correção para múltiplos testes (Bonferroni)"),
        `Pontos "ativos"` = fmt(sal[c("sem_correcao_005", "sem_correcao_0001", "bonferroni")], 0),
        check.names = FALSE), num = 'Pontos "ativos"', row_class = c("", "", "sep")))),
  code_box("salmao"),
  notes("No estudo, cada ponto do cérebro recebeu um teste comparando o sinal durante as fotos com o sinal em repouso. ",
        "Com o limiar usado na época (p < 0,001 por ponto, sem correção), 16 pontos apareceram \"ativos\" dentro da cavidade cerebral do peixe. ",
        "O sinal vem de ruído do aparelho: com milhares de testes, alguns passam do limiar por acaso. ",
        "A mesma lógica vale para painéis de qPCR, citocinas, RNA-seq ou qualquer estudo com muitos desfechos: quanto mais testes, mais falsos positivos, a menos que o limiar seja corrigido."))

# ===== 4
S$formulas <- slide("formulas", "s4", "4.1", "O p-valor é função de <i>n</i>: olhe as fórmulas", tag = "10 min · até 0:25",
  qtable(data.frame(
    Teste = c("<i>z</i> para uma amostra", "<i>t</i> para uma amostra", "<i>t</i> para duas amostras (<i>n</i> iguais)", "Correlação de Pearson", "χ² em tabela 2×2", "Mann–Whitney (<i>n</i> grande)"),
    Estatística = c("\\(z = \\dfrac{\\bar x - \\mu_0}{\\sigma / \\sqrt{n}}\\)", "\\(t = \\dfrac{\\bar x - \\mu_0}{s / \\sqrt{n}}\\)",
                    "\\(t = \\dfrac{\\bar x_1 - \\bar x_2}{s_p \\sqrt{2/n}}\\)", "\\(t = \\dfrac{r\\sqrt{n-2}}{\\sqrt{1-r^2}}\\)",
                    "\\(\\chi^2 = n\\,\\phi^2\\)", "\\(z = \\dfrac{U - n_1 n_2/2}{\\sqrt{n_1 n_2 (n_1+n_2+1)/12}}\\)"),
    `Onde está o n` = c("\\(\\sqrt{n}\\) no numerador", "\\(\\sqrt{n}\\) e os graus de liberdade (n − 1)", "\\(\\sqrt{n/2}\\) e gl = 2n − 2",
                        "\\(\\sqrt{n-2}\\)", "o próprio \\(n\\)", "via U e sua variância"), check.names = FALSE), class = "compact"),
  div(class = "cols",
    div(class = "formula", p(class = "big", style = "margin:0", "estatística do teste = tamanho do efeito × tamanho do estudo"),
        p(class = "small muted", style = "margin:0", "(Rosenthal, 1991)")),
    div(class = "formula",
        "\\(t = d \\times \\sqrt{n/2}\\), com \\(d = \\dfrac{\\bar x_1 - \\bar x_2}{s_p}\\) (o ", tags$i("d"), " de Cohen)",
        p(class = "small", style = "margin:.3rem 0 0",
          tags$i("d"), " é a distância entre as médias dos dois grupos medida em desvios-padrão (", tags$i("s"), tags$sub("p"),
          " = desvio-padrão combinado das amostras). O ", tags$i("t"), " é proporcional a essa distância padronizada vezes ", tags$b("√n"),
          ": com mais animais, a mesma distância vira um t maior e um p menor."))),
  notes("Em todas as fórmulas o n aparece multiplicando o efeito: a estatística do teste cresce com √n. ",
        "Consequência: com n grande o bastante, qualquer diferença diferente de zero, por menor que seja, fica \"significativa\". ",
        "Por isso o p sozinho não informa se um efeito é importante; é preciso olhar o tamanho do efeito (como o d de Cohen) e seu intervalo de confiança."))

hb <- R$hemoglobina$cenarios
S$hb <- slide("hb", "s4", "4.2", "Mesma diferença, <i>n</i> diferente",
  p(class = "lead", "Hemoglobina em dois grupos (média 14 g/dL, DP = 1,2 g/dL). Uma diferença ", tags$b("grande"), " (1,5 g/dL) e uma ",
    tags$b("clinicamente irrelevante"), " (0,1 g/dL), cada uma com n pequeno, médio e grande."),
  qtable(data.frame(
    `Diferença verdadeira` = paste(fmt(hb$diferenca, 1), "g/dL"),
    `d de Cohen` = fmt(hb$d, 2),
    `n por grupo` = fmt(hb$n, 0),
    `p (um experimento)` = sprintf('<span class="%s">%s</span>', pcls(hb$p_um_exp), fmtp(hb$p_um_exp)),
    `Experimentos com p &lt; 0,05 (de 1.000)` = pct(hb$poder),
    check.names = FALSE), num = c("d de Cohen", "n por grupo", "p (um experimento)", "Experimentos com p &lt; 0,05 (de 1.000)"),
    row_class = c("", "", "", "sep", "", "")),
  div(class = "cols",
    div(class = "callout warn", tags$b("Diferença grande, n = 5:"), " na maior parte dos experimentos o efeito real ", tags$b("não aparece"), "."),
    div(class = "callout warn", tags$b("Diferença irrelevante, n = 5.000:"), " o p fica minúsculo. ", tags$b("Significativo não é importante."))),
  div(class = "formula", style = "max-width:640px",
      "\\(d = \\dfrac{\\bar x_1 - \\bar x_2}{s_p}, \\qquad s_p = \\sqrt{\\dfrac{s_1^2 + s_2^2}{2}}\\)",
      p(class = "small", style = "margin:.3rem 0 0", "Ex.: 1,5 g/dL ÷ 1,2 g/dL = ", tags$b("d = 1,25"), " (a diferença vale 1,25 desvio-padrão).")),
  code_box("hemoglobina"),
  notes("A última coluna é o <b>poder estatístico</b> (seção 5): a fração dos experimentos que detecta o efeito. ",
        "Com n = 5 por grupo, um efeito grande (d = 1,25) só aparece como significativo em cerca de 4 de cada 10 experimentos. ",
        "Com n = 5.000, uma diferença de 0,1 g/dL, sem nenhuma relevância clínica, é significativa em quase todos. ",
        "O d de Cohen usa o desvio-padrão combinado (s<sub>p</sub>) para expressar a diferença numa escala sem unidade, comparável entre estudos."))

nc <- ceiling(R$p_vs_n$n_cruza)
S$pvsn <- slide("pvsn", "s4", "4.3", "Como <i>p</i> cai com <i>n</i>",
  plotOutput("plot_pvsn", height = "60vh"),
  p(class = "small", tags$b("Como ler:"), " teste t para duas amostras. ", tags$i("d"), " é a distância entre as médias de duas populações com desvio-padrão = 1. ",
    "Para cada n (por grupo), a curva mostra o p-valor obtido se a diferença observada for exatamente a verdadeira. ",
    "Os pontos marcam o n a partir do qual p < 0,05."),
  code_box("p_vs_n"),
  notes("As curvas mostram o p-valor esperado se a diferença observada for exatamente a verdadeira. ",
        "Para um efeito grande (d = 1,2), 7 animais por grupo já bastam; para um efeito médio (d = 0,5), 32; para um efeito pequeno (d = 0,1), cerca de 770. ",
        "Na prática o p de cada experimento oscila em torno dessas curvas, como mostra o simulador a seguir."))

S$simulador <- slide("simulador", "s4", "4.4", "Simulador: mude o <i>n</i> e a diferença",
  div(class = "cols cols-2-3",
    div(
      div(class = "formula",
          "\\(t = \\dfrac{\\bar x_T - \\bar x_C}{s_p\\,\\sqrt{2/n}}\\)",
          tags$ul(class = "small", style = "margin:.4rem 0 0",
            tags$li("\\(\\Delta\\): diferença ", tags$b("verdadeira"), " entre as médias das populações, em desvios-padrão (DP = 1)"),
            tags$li("\\(\\bar x_T, \\bar x_C\\): médias ", tags$b("observadas"), " nos grupos tratado e controle"),
            tags$li("\\(s_p\\): desvio-padrão combinado das duas amostras"),
            tags$li("\\(n\\): número de animais (ou réplicas) por grupo"))),
      div(class = "controls",
        sliderInput("sim_n", "n por grupo", min = 2, max = 200, value = 10, step = 1, ticks = FALSE, width = "220px"),
        sliderInput("sim_d", "Diferença verdadeira Δ (DP)", min = 0, max = 2, value = 0.5, step = 0.05, ticks = FALSE, width = "220px"),
        selectInput("sim_a", "α", c("0,10" = 0.10, "0,05" = 0.05, "0,01" = 0.01), selected = 0.05, width = "90px")),
      div(style = "display:flex;gap:.6rem;margin-bottom:.6rem",
        actionButton("sim_um", "▶ 1 experimento", class = "btn-primary"),
        actionButton("sim_mil", "▶▶ 1.000 experimentos", class = "btn-outline-primary"))),
    div(plotlyOutput("plot_sim_a", height = "30vh"), plotlyOutput("plot_sim_b", height = "30vh"), uiOutput("sim_txt"))),
  code_box("simulador"),
  notes("<b>1 experimento:</b> em cima, os dados dos dois grupos e as médias; embaixo, onde o t observado cai na distribuição t esperada se não houvesse efeito. A área azul é o p-valor. ",
        "Rodando várias vezes com os mesmos parâmetros, o p muda bastante de um experimento para outro: ele é uma estatística aleatória, como a média. ",
        "<b>1.000 experimentos:</b> as barras mostram os t obtidos; a linha é a distribuição t teórica sem efeito. Quanto mais as barras se deslocam para fora da linha, maior o poder. ",
        "Com Δ = 0 os p-valores ficam uniformes e cerca de 5% caem abaixo de 0,05 (erro tipo I). Com Δ = 0,5 e n = 10, o poder fica perto de 18%; com n = 100, perto de 94%."))

# ===== 5
S$erros <- slide("erros", "s5", "5.1", "Duas formas de errar", tag = "11 min · até 0:36",
  qtable(data.frame(
    ` ` = c("<b>p &lt; α → \"significativo\"</b>", "<b>p ≥ α → \"não significativo\"</b>"),
    `H₀ verdadeira (sem efeito)` = c("❌ <b>Erro tipo I</b> — falso positivo (α)", "✅ Verdadeiro negativo"),
    `H₀ falsa (efeito real)` = c("✅ Verdadeiro positivo — <b>poder = 1 − β</b>", "❌ <b>Erro tipo II</b> — falso negativo (β)"),
    check.names = FALSE)),
  p(class = "big", "Escolher α = 0,05 controla só a coluna da esquerda."),
  p(class = "lead", "Nada nessa escolha protege você de β. Quem controla β é o ", tags$b("tamanho da amostra"), " (e o tamanho do efeito, que não escolhemos)."),
  notes("<b>α</b> é a probabilidade de declarar um efeito que não existe; <b>β</b>, a de não detectar um efeito que existe. <b>Poder = 1 − β</b>. ",
        "A convenção mais usada, de Cohen, é α = 0,05 e poder de 80% (β = 0,20): um falso positivo é tratado como quatro vezes mais grave que um falso negativo. ",
        "Essa proporção é uma escolha, não uma lei, e pode não fazer sentido numa triagem, em que perder um candidato custa caro."))

S$feijao <- slide("feijao", "s5", "5.2", "Poder: quem come mais feijão é mais alto?",
  plotOutput("plot_feijao", height = "115vh"),
  div(class = "cols", style = "margin-top:.8rem",
    div(
      p(tags$b("Em cima:"), " as alturas ", tags$i("individuais"), ". Linha cheia: quem não come feijão, 1,73 m (DP = 7 cm). ",
        "Tracejada: supomos que H1 é verdadeira e quem come mais feijão mede, em média, ", tags$b("5,6 cm a mais"), " (d = 0,8)."),
      p(tags$b("Embaixo:"), " a distribuição da ", tags$b("diferença entre as médias dos dois grupos"), " se repetíssemos o estudo muitas vezes. ",
        "Linha cheia: sob H₀ (diferença 0). Tracejada: sob H1 (diferença 5,6 cm). ",
        tags$b("Linha pontilhada:"), " o valor crítico para α = 0,05; diferenças à direita dela dão p < 0,05.")),
    div(
      p("A área azul é o ", tags$b("poder"), ": a fração dos estudos que chegaria a p < 0,05. A área laranja é β. ",
        "Com n = 10 por grupo, o poder é de ", tags$b(pct(R$feijao$poder_feijao[2])), ": em ", pct(1 - R$feijao$poder_feijao[2]),
        " dos estudos ", tags$b("não rejeitaríamos H₀"), " mesmo com a diferença sendo real."),
      div(class = "callout", "Com mais n as curvas de baixo ficam mais estreitas, se sobrepõem menos e o poder sobe."))),
  code_box("feijao"),
  notes("Na vida real não conhecemos a distribuição verdadeira: o slide é um exercício de \"e se H1 fosse verdade?\". ",
        "As curvas de baixo não são a população: são a distribuição das diferenças entre as médias dos dois grupos, se o estudo fosse repetido muitas vezes. ",
        "A largura delas é o erro-padrão da diferença, σ√(2/n), e diminui com o n. ",
        "Com n = 10 por grupo, em 60% das repetições o estudo não rejeitaria H₀ mesmo com a diferença sendo real: controlar o erro tipo I não garante nada sobre o tipo II."))

pt_ <- R$poder_tabela
S$quantos <- slide("quantos", "s5", "5.3", "Quantos animais eu preciso?",
  p(class = "small muted", "Teste t bicaudal para dois grupos, α = 0,05. ", tags$b("d:"), " diferença entre as médias em desvios-padrão. ",
    tags$b("Poder:"), " probabilidade de obter p < α quando o efeito existe (1 − β). ", tags$b("n:"), " animais ou réplicas biológicas por grupo."),
  div(class = "cols",
    div(p(tags$b("n por grupo para 80% de poder")),
        qtable(data.frame(d = fmt(c(0.2, 0.5, 0.8, 1.2, 2), 1),
                          `Tamanho do efeito (Cohen)` = c("pequeno", "médio", "grande", "muito grande", "enorme"),
                          `n por grupo` = fmt(pt_$n_80, 0), check.names = FALSE), num = c("d", "n por grupo"))),
    div(p(tags$b("E com o n típico da bancada?")),
        qtable(data.frame(`n por grupo` = c(3, 5, 10),
                          `d = 0,5` = pct(pt_$poder_n[, 1]), `d = 0,8` = pct(pt_$poder_n[, 2]),
                          `d = 1,2` = pct(pt_$poder_n[, 3]), `d = 2` = pct(pt_$poder_n[, 4]),
                          `Menor d com 80% de poder` = fmt(pt_$d_min, 1), check.names = FALSE),
               num = c("n por grupo", "d = 0,5", "d = 0,8", "d = 1,2", "d = 2", "Menor d com 80% de poder")))),
  div(class = "callout warn", tags$b("Triplicata (n = 3):"), " só há 80% de poder para diferenças de ~", fmt(pt_$d_min[1], 1),
      " desvios-padrão. Com n = 3, \"não houve diferença\" geralmente quer dizer ", tags$b("\"não conseguimos saber\"."),
      " Ausência de evidência não é evidência de ausência."),
  code_box("poder_tabela"),
  notes("O cálculo de poder deve ser feito <i>antes</i> do experimento, com um efeito mínimo que seria relevante (biológica ou clinicamente), e não com o efeito observado depois. ",
        "Com n = 3 por grupo, só diferenças de cerca de 3 desvios-padrão têm boa chance de aparecer. ",
        "Réplicas técnicas (o mesmo animal ou a mesma cultura medidos várias vezes) não aumentam o n: o n do teste é o número de unidades biológicas independentes."))

S$curvas <- slide("curvas", "s5", "5.4", "Curvas de poder",
  p(class = "small muted", "Use os botões ou arraste para dar zoom. Passe o mouse para ver os valores."),
  plotlyOutput("plot_curvas", height = "62vh"),
  code_box("curvas_poder"),
  notes("A linha tracejada marca o poder de 80%, a convenção mais usada. ",
        "Na faixa de n entre 2 e 10, típica de triplicatas e de experimentos com camundongos, o poder é baixo mesmo para efeitos grandes: com d = 1,2, só passa de 80% a partir de 13 animais por grupo."))

S$convencao <- slide("convencao", "s5", "5.5", "Por que 0,05? Uma convenção, não uma lei da natureza",
  div(class = "cols",
    div(class = "card", h4("Fisher (1925)"),
        p("Sugeriu p = 0,05 como um limite ", tags$i("conveniente"), ": corresponde a ≈ 2 desvios-padrão (1,96) numa distribuição normal."),
        p("O p-valor era uma medida contínua de evidência, para ser interpretada junto com o resto do conhecimento.")),
    div(class = "card", h4("Neyman & Pearson (1933)"),
        p("Outro arcabouço: fixar α ", tags$b("e"), " β antes do experimento e tomar uma decisão (rejeitar ou não H₀)."),
        p("Não existe p-valor \"quase significativo\": ou passou do limiar, ou não passou."))),
  div(class = "callout warn", "O que a maioria dos artigos faz hoje é um ", tags$b("híbrido"),
      " desconfortável dos dois: usa o limiar fixo de Neyman–Pearson, mas interpreta o p como a evidência de Fisher, sem nunca calcular β."),
  notes("Fisher (1925) chamou 0,05 de um ponto \"conveniente\" para julgar se um desvio merece atenção, e não de uma fronteira entre verdade e falsidade. ",
        "Neyman e Pearson (1933) criaram um procedimento de decisão, com α e β fixados antes, pensado para controlar erros no longo prazo. ",
        "O uso atual mistura os dois: aplica o limiar fixo, mas lê o p como medida de evidência e quase nunca calcula β. ",
        "Gigerenzer (2004) chama essa mistura de \"ritual da hipótese nula\"."))

mc <- R$maldicao$sims; mc_sig <- mc[, "p"] < 0.05
S$maldicao <- slide("maldicao", "s5", "5.6", "A maldição do vencedor",
  div(class = "cols cols-eq",
    div(class = "fill-col", plotOutput("plot_maldicao", height = "100%")),
    div(
      p("20.000 experimentos com efeito verdadeiro ", tags$b("d = 0,5"), paste0(" e n = 10 por grupo (poder ≈ ", pct(mean(mc_sig)), ").")),
      qtable(data.frame(` ` = c("Efeito verdadeiro", "Média de todos os experimentos", "Média só dos significativos"),
                        `Diferença estimada` = fmt(c(0.5, mean(mc[, "dif"]), mean(mc[mc_sig, "dif"])), 2),
                        check.names = FALSE), num = "Diferença estimada", class = "compact"),
      p("Com pouco poder, só chega a p < 0,05 quem, por sorte, sorteou amostras da ", tags$b("cauda"),
        " da distribuição. Esses experimentos ", tags$b(paste0("superestimam o efeito ~", fmt(mean(mc[mc_sig, "dif"]) / 0.5, 1), "×."))))),
  div(class = "callout warn", tags$b("Impacto na reprodutibilidade:"),
      " se a literatura publica sobretudo os resultados significativos, ela acumula efeitos inflados. ",
      "Quem tenta replicar planeja o n para o efeito publicado e raramente observa uma diferença daquele tamanho. ",
      "Com d = 0,5 e n = 10, seriam necessários em média ", tags$b(paste0(fmt(1 / R$maldicao$poder_real, 1), " experimentos")),
      " para obter um único resultado significativo. Se o replicador calcular o n a partir do efeito publicado (d ≈ ", fmt(R$maldicao$d_publicado, 1),
      "), usará ", R$maldicao$n_planejado, " animais por grupo e terá só ", tags$b(pct(R$maldicao$poder_replicacao)), " de poder: cerca de ",
      fmt(1 / R$maldicao$poder_replicacao, 1), " tentativas por sucesso."),
  p(class = "small muted", "Button et al. (2013, ", tags$i("Nat Rev Neurosci"), "): replicações tendem a mostrar efeitos menores que o estudo original, ",
    "e cálculos de tamanho amostral baseados em efeitos inflados pela maldição do vencedor são otimistas demais, o que dificulta a replicação."),
  code_box("maldicao"),
  notes("Com pouco poder, só os experimentos que, por sorte, sortearam amostras com diferença grande passam do limiar. ",
        "Se a literatura publica principalmente esses, os efeitos publicados ficam inflados; Gelman e Carlin (2014) chamam esse exagero de <b>erro tipo M</b> (de magnitude). ",
        "Button et al. (2013) estimaram que o poder mediano em neurociência estava perto de 20%, o que ajuda a explicar a dificuldade em replicar resultados. ",
        "O número de tentativas para obter um resultado significativo é, em média, 1 / poder."))

# ===== 6
me <- rbind(R$meta$estudos, R$meta$combinado); mf <- R$meta_freq$reps
S$meta <- slide("meta", "s6", "6.1", "Quando vários estudos fracos se somam", tag = "4 min · até 0:40",
  p(class = "lead", "Seis estudos pequenos (n = 10 por grupo) do ", tags$b("mesmo efeito verdadeiro"), " (d = 0,5). Cada um tem pouco poder."),
  div(class = "cols cols-eq", style = "grid-template-columns:1fr 1.25fr",
    div(class = "fill-col", plotOutput("plot_meta", height = "100%")),
    div(qtable(data.frame(Estudo = me$estudo, `Diferença (DP)` = fmt(me$est, 2),
                          `IC 95%` = paste0("[", fmt(me$lo, 2), "; ", fmt(me$hi, 2), "]"),
                          p = sprintf('<span class="%s">%s</span>', pcls(me$p), fmt(me$p, 3)),
                          Poder = pct(c(rep(pwr.t.test(n = 10, d = 0.5)$power, 6), pwr.t.test(n = 60, d = 0.5)$power)), check.names = FALSE),
               num = c("Diferença (DP)", "p", "Poder"), class = "compact", row_class = c(rep("", 6), "sep")),
        p(class = "small", "Repetindo o cenário 2.000 vezes: o combinado foi significativo em ", tags$b(pct(mean(mf["comb_sig", ]))),
          " das vezes, e em ", tags$b(pct(mean(mf["n_indiv_sig", ] <= 1))), " no máximo 1 dos 6 estudos era significativo."))),
  p("O combinado é significativo ", tags$b("só"), " porque o n total é maior. A biologia não mudou; mudou a ", tags$b("informação"),
    ". Por isso \"contar votos\" de estudos significativos numa revisão engana."),
  code_box("meta", CH$meta_freq),
  notes("O poder de cada estudo é calculado para o efeito verdadeiro (d = 0,5) com n = 10 por grupo; o do combinado equivale a um estudo com 60 animais por grupo. ",
        "A meta-análise de efeito fixo pondera cada estudo pelo inverso da sua variância: estudos mais precisos pesam mais. ",
        "Se o autor de um desses estudos tivesse concluído \"o tratamento não funciona\", estaria errado: o resultado dele era só inconclusivo. ",
        "A simulação usa uma semente que mostra o caso típico, e a frequência abaixo da tabela mostra quão comum ele é."))

S[["meta-quando"]] <- slide("meta-quando", "s6", "6.2", "Meta-análise: quando ajuda, quando engana",
  div(class = "cols",
    div(class = "card", h4("Quando se justifica"),
      tags$ul(
        tags$li("Pergunta bem definida e estudos ", tags$b("comparáveis"), " em população, intervenção, desfecho e desenho."),
        tags$li("Dentro de uma ", tags$b("revisão sistemática"), " com protocolo registrado (ex.: PROSPERO) e busca exaustiva, inclusive literatura cinzenta."),
        tags$li("Heterogeneidade avaliada (I², τ²) e modelo de ", tags$b("efeitos aleatórios"), " quando os estudos diferem."),
        tags$li("Risco de viés de cada estudo e viés de publicação avaliados (gráfico de funil, teste de Egger)."))),
    div(class = "card", h4("Quando engana"),
      tags$ul(
        tags$li(tags$b("Maçãs com laranjas:"), " combinar estudos que respondem perguntas diferentes (Eysenck, 1978)."),
        tags$li(tags$b("Lixo entra, lixo sai:"), " estudos enviesados produzem uma estimativa combinada precisa… e errada."),
        tags$li(tags$b("Viés de publicação:"), " em AVC experimental em animais, estudos não publicados inflaram a eficácia estimada em cerca de um terço (Sena et al., 2010)."),
        tags$li("Meta-análises mostraram efeitos ", tags$b("quase 3× maiores"), " que replicações multicêntricas pré-registradas das mesmas hipóteses (Kvarven et al., 2020)."),
        tags$li("Produção em massa de meta-análises redundantes ou com conflito de interesse (Ioannidis, 2016).")))),
  div(class = "callout", "A meta-análise é uma ferramenta legítima e, bem feita, está no topo da hierarquia de evidências. ",
      "O problema é tratar o número combinado como verdade: ", tags$b("a estimativa combinada nunca é melhor que os estudos que a compõem.")),
  notes("<b>Sena et al. (2010, PLoS Biology)</b> reuniram revisões sistemáticas de estudos em animais sobre AVC isquêmico experimental: 525 publicações, com cerca de 1.360 experimentos. ",
        "Só 2% das publicações não relatavam nenhum efeito significativo, um sinal de que resultados negativos ficavam sem publicar. ",
        "Com o método trim-and-fill, estimaram que cerca de 16% dos experimentos não foram publicados. ",
        "Incluindo esses experimentos estimados, a eficácia média das intervenções caía de 31,3% para 23,8%: cerca de um terço do efeito era produto do viés de publicação. ",
        "Em pré-clínico a heterogeneidade costuma ser alta e o viés de publicação comum, por isso a estimativa combinada deve ser lida como um teto, e não como o valor verdadeiro."))

# ===== 7
S[["equipes-metodo"]] <- slide("equipes-metodo", "s7", "7.1", "Mesmos dados, resultados diferentes: o estudo", tag = "5 min · até 0:45",
  div(class = "cols",
    div(
      p(class = "big", "Árbitros de futebol dão mais cartões vermelhos a jogadores de pele mais escura?"),
      tags$ul(
        tags$li(tags$b("Dados:"), " 2.053 jogadores das primeiras divisões da Inglaterra, Alemanha, França e Espanha na temporada 2012–2013, ligados a 3.147 árbitros: 146.028 pares jogador–árbitro, com o número de jogos e de cartões de cada par."),
        tags$li(tags$b("Cor da pele:"), " avaliada em fotos por dois avaliadores independentes numa escala de 5 pontos (muito clara a muito escura)."),
        tags$li(tags$b("Analistas:"), " 29 equipes, 61 analistas de diferentes países, áreas e estágios de carreira."))),
    div(
      tags$ol(
        tags$li("Cada equipe escolheu livremente sua estratégia de análise."),
        tags$li("As estratégias circularam entre as equipes para avaliação por pares, ", tags$b("sem mostrar os resultados"), "."),
        tags$li("As equipes puderam revisar a análise e entregaram o resultado final."),
        tags$li("Discussão coletiva e artigo conjunto.")),
      div(class = "callout", "Resultado: razões de chances de 0,89 a 2,93 (mediana 1,31). ", tags$b("20 equipes (69%)"),
          " acharam efeito significativo e 9 (31%) não. Foram usadas 21 combinações diferentes de covariáveis."))),
  p(class = "small muted", "Silberzahn R et al. (2018). Many analysts, one data set. ", tags$i("Adv Methods Pract Psychol Sci"), " 1(3):337–356."),
  notes("O estudo é um experimento sobre o processo de análise: a pergunta e os dados eram os mesmos para todos, e só a análise variava. ",
        "As diferenças vieram de escolhas legítimas, como o tipo de modelo (logístico, Poisson, multinível), quais covariáveis incluir e como tratar a dependência entre observações do mesmo árbitro ou jogador."))

S$equipes <- slide("equipes", "s7", "7.2", "29 equipes, 29 respostas",
  div(class = "fig-zoom", tags$img(src = "img/mesmos_dados_29_equipes.svg", alt = "Estimativas das 29 equipes")),
  p(class = "small muted", style = "text-align:center", "Figura adaptada de ",
    a(href = "https://fivethirtyeight.com/features/science-isnt-broken/", target = "_blank", "\"Science Isn't Broken\""),
    " (Aschwanden, FiveThirtyEight, 2015), com os dados da Figura 2 de Silberzahn et al. (2018)."),
  p("As equipes não trapacearam. Fizeram ", tags$b("escolhas diferentes e defensáveis"), ": família do modelo, covariáveis, como tratar o agrupamento por árbitro e por jogador."),
  notes("Cada ponto é a razão de chances estimada por uma equipe e a barra, seu intervalo de confiança de 95%. ",
        "A maioria das estimativas aponta na mesma direção (OR acima de 1), mas o veredito \"significativo ou não\" muda conforme a análise. ",
        "Olhar a distribuição das estimativas é mais informativo do que contar quantas passaram do 0,05."))

S$hack <- slide("hack", "s7", "7.3", "Agora é com vocês: hackeie seu caminho até a glória científica",
  p(class = "big", "👉 ", a(href = "https://stats.andrewheiss.com/hack-your-way/", target = "_blank", "stats.andrewheiss.com/hack-your-way")),
  p(class = "lead", "Pergunta: ", tags$i("a economia dos EUA vai melhor quando os Republicanos ou os Democratas estão no poder?")),
  p("Escolha o partido, a definição de \"estar no poder\", a medida econômica e se exclui ou não as recessões. ",
    tags$b("Consiga p < 0,05 para os dois partidos.")),
  p(class = "small muted", "Recriação, por Andrew Heiss, do interativo do FiveThirtyEight em ",
    a(href = "https://fivethirtyeight.com/features/science-isnt-broken/", target = "_blank", "\"Science Isn't Broken\""), " (Aschwanden, 2015)."),
  notes("O simulador usa dados reais da economia americana. Mudando escolhas aparentemente inocentes (quais cargos contam como \"estar no poder\", qual indicador econômico usar, se recessões entram ou não), ",
        "é possível obter p < 0,05 tanto para \"os Republicanos melhoram a economia\" quanto para \"os Democratas melhoram a economia\". ",
        "É a flexibilidade analítica em ação, mesmo sem nenhuma má intenção."))

ph <- R$phacking
S$phacking <- slide("phacking", "s7", "7.4", "Quanto algumas escolhas inocentes inflam os falsos positivos?",
  p(class = "lead", tags$b("Não existe efeito nenhum."), " O analista testa (i) dois desfechos ou a média deles, (ii) com e sem remover \"outliers\" (> 2 DP) e ",
    "(iii) acrescenta 10 animais por grupo se a primeira olhada não der significativo. Depois relata o melhor p."),
  qtable(data.frame(Análise = c("Um teste, planejado antes", "Escolhas flexíveis (melhor p entre as combinações)"),
                    `Taxa de falsos positivos (5.000 estudos sem efeito)` = c(pct(ph$honesto, 1), pct(ph$flexivel, 1)),
                    check.names = FALSE), num = "Taxa de falsos positivos (5.000 estudos sem efeito)"),
  p(paste0("Cada escolha parece razoável isoladamente. Juntas, multiplicam a taxa de falsos positivos por ~", fmt(ph$flexivel / 0.05, 0),
    ". Simmons, Nelson & Simonsohn (2011) chegaram a ~60% combinando mais escolhas.")),
  code_box("phacking"),
  notes("Simmons, Nelson e Simonsohn (2011) chamaram essas escolhas de <b>graus de liberdade do pesquisador</b>. ",
        "Cada uma, isoladamente, parece razoável e é comum em artigos. O problema surge quando são escolhidas depois de ver os dados, guiadas pelo p. ",
        "O pré-registro do plano de análise elimina esse problema, porque as escolhas ficam fixadas antes."))

# ===== 8
S$asa <- slide("asa", "s8", "8", "O que disse a Associação Americana de Estatística", tag = "1 min · até 0:46",
  p(class = "muted", style = "margin-top:-.2rem", "American Statistical Association, 2016: a primeira vez que a ASA se posicionou oficialmente sobre uma prática estatística específica."),
  div(class = "asa-grid",
    lapply(list(
      c("Incompatibilidade, não verdade", "O p-valor indica o quão incompatíveis os dados são com um modelo estatístico especificado."),
      c("Não é P(H₀ verdadeira)", "Não é a probabilidade de a hipótese ser verdadeira, nem de os dados terem surgido só por acaso."),
      c("Sem linhas mágicas", "Conclusões e decisões não devem depender apenas de o p cruzar um limiar."),
      c("Transparência total", "Inferência adequada exige relatar todas as análises feitas, não só as significativas."),
      c("Não é tamanho de efeito", "O p-valor não mede o tamanho de um efeito nem a importância de um resultado."),
      c("Não é evidência sozinho", "Isoladamente, o p-valor não é uma boa medida de evidência sobre um modelo ou hipótese.")),
      \(x) div(class = "asa-item", h4(x[1]), p(x[2])))),
  div(class = "asa-quote", tags$i("\u201c…taken by itself offers only weak evidence against the null hypothesis\u201d"),
      span(class = "muted", " — sobre um p-valor próximo de 0,05, Wasserstein & Lazar (2016)")),
  p(class = "small muted", "Princípios parafraseados de Wasserstein & Lazar (2016), The American Statistician 70(2):129–133."),
  p(class = "small", "Em 2019, um comentário na ", tags$i("Nature"), " assinado por mais de 800 pesquisadores defendeu aposentar a própria ideia de \"significância estatística\" (Amrhein, Greenland & McShane, 2019)."),
  notes("Foi a primeira vez que a American Statistical Association publicou uma posição oficial sobre uma prática estatística específica. ",
        "A declaração não pede o abandono do p-valor: pede que ele seja interpretado com cuidado, junto com o desenho do estudo, o tamanho do efeito, a qualidade dos dados e o conhecimento prévio."))

# ===== 9
S$fazer <- slide("fazer", "s9", "9", "E então, o que fazer?", tag = "4 min · até 0:50",
  div(class = "todo-grid",
    lapply(list(
      c("📏", "Tamanho do efeito", "Relate <b>quanto</b>, com intervalo de confiança, e não só <i>se</i>."),
      c("🔋", "Poder antes", "Calcule o n antes do experimento. Estudo pequeno sem efeito = <b>inconclusivo</b>."),
      c("🎚️", "α conforme o contexto", "Defina antes de ver os dados. Exploratório ≠ confirmatório."),
      c("📝", "Pré-registro", "Plano de análise fixado antes, ou análises exploratórias declaradas."),
      c("🧮", "Múltiplos testes", "Corrija: Bonferroni/Holm ou Benjamini–Hochberg."),
      c("📂", "Relate tudo", "Inclusive as análises que \"não deram certo\"."),
      c("🔁", "Replique", "Descoberta é um efeito que <b>se repete</b>. Combine estudos numa meta-análise bem feita."),
      c("🎲", "Pense bayesiano", "Se a pergunta é \"qual a chance de H1?\", use posterior ou fator de Bayes.")),
      \(x) div(class = "todo-card", div(class = "todo-ico", x[1]), h4(x[2]), p(HTML(x[3]))))),
  notes("Nenhum desses itens exige abandonar o p-valor. A ideia é colocá-lo no contexto: quanto (tamanho do efeito), com que precisão (intervalo de confiança), ",
        "com que chance de detectar (poder), quantas análises foram feitas (transparência) e se o resultado se repete (replicação)."))

refs <- c(
  "Amrhein V, Greenland S, McShane B (2019). Scientists rise up against statistical significance. <i>Nature</i> 567:305–307.",
  "Aschwanden C (2015). Science isn't broken. <i>FiveThirtyEight</i>.",
  "Benjamin DJ et al. (2018). Redefine statistical significance. <i>Nat Hum Behav</i> 2:6–10.",
  "Bennett CM, Baird AA, Miller MB, Wolford GL (2009). Pôster, Human Brain Mapping. prefrontal.org/files/posters/Bennett-Salmon-2009.pdf",
  "Bennett CM, Baird AA, Miller MB, Wolford GL (2010). Neural correlates of interspecies perspective taking in the post-mortem Atlantic salmon. <i>J Serendipitous Unexpected Results</i> 1(1):1–5.",
  "Button KS et al. (2013). Power failure: why small sample size undermines the reliability of neuroscience. <i>Nat Rev Neurosci</i> 14:365–376.",
  "Egger M et al. (1997). Bias in meta-analysis detected by a simple, graphical test. <i>BMJ</i> 315:629–634.",
  "Eysenck HJ (1978). An exercise in mega-silliness. <i>Am Psychol</i> 33(5):517.",
  "Fisher RA (1925). <i>Statistical Methods for Research Workers</i>. Oliver & Boyd.",
  "Gelman A, Carlin J (2014). Beyond power calculations: type S and type M errors. <i>Perspect Psychol Sci</i> 9(6):641–651.",
  "Greenland S et al. (2016). Statistical tests, P values, confidence intervals, and power. <i>Eur J Epidemiol</i> 31:337–350.",
  "Haller H, Krauss S (2002). Misinterpretations of significance. <i>Methods Psychol Res Online</i> 7(1):1–20.",
  "Heiss A. Hack your way to scientific glory. stats.andrewheiss.com/hack-your-way",
  "Ioannidis JPA (2016). The mass production of redundant, misleading, and conflicted systematic reviews and meta-analyses. <i>Milbank Q</i> 94(3):485–514.",
  "Kvarven A, Strømland E, Johannesson M (2020). Comparing meta-analyses and preregistered multiple-laboratory replication projects. <i>Nat Hum Behav</i> 4:423–434.",
  "Neyman J, Pearson ES (1933). On the problem of the most efficient tests of statistical hypotheses. <i>Phil Trans R Soc A</i> 231:289–337.",
  "Rigollet P. <i>Fundamentals of Statistics</i> (MITx 18.6501x), Unidade 4.",
  "Rosenthal R (1991). <i>Meta-Analytic Procedures for Social Research</i>. Sage.",
  "Sena ES et al. (2010). Publication bias in reports of animal stroke studies leads to major overstatement of efficacy. <i>PLoS Biol</i> 8(3):e1000344.",
  "Silberzahn R et al. (2018). Many analysts, one data set. <i>Adv Methods Pract Psychol Sci</i> 1(3):337–356.",
  "Simmons JP, Nelson LD, Simonsohn U (2011). False-positive psychology. <i>Psychol Sci</i> 22(11):1359–1366.",
  "Vigen T. Spurious correlations. tylervigen.com/spurious-correlations (CC BY 4.0).",
  "Wasserstein RL, Lazar NA (2016). The ASA statement on p-values. <i>Am Stat</i> 70(2):129–133.")
S$refs <- slide("refs", "s9", NULL, "Referências",
  tags$ul(class = "small", style = "columns:2;column-gap:2rem", lapply(refs, \(r) tags$li(HTML(r)))))

S$fim <- slide("fim", "s9", NULL, "Estatística está em todo lugar", cls = "slide-fim",
  div(class = "fim-row",
    tags$figure(class = "fim-img",
      tags$p(class = "small", style = "color:#7B8798", "[Imagem de terceiros omitida no repositório público: foto de DataInterview.com]"),
      tags$figcaption("Imagem: DataInterview.com")),
    div(class = "card fim-card",
        p(class = "big", style = "margin:0 0 .8rem", "Obrigado!"),
        tags$img(class = "fim-qr", src = "img/qr-palestra.svg", alt = "QR code para quantumds.tech/pt/palestras/p-valor"),
        p(class = "small", style = "margin:.6rem 0 .2rem", "Material, simulações e referências:"),
        p(style = "margin:0 0 .9rem;font-weight:600", a(href = "https://quantumds.tech/pt/palestras/p-valor/", target = "_blank", "quantumds.tech/pt/palestras/p-valor")),
        p(style = "margin:0;font-family:var(--font-h);font-weight:600;color:var(--navy)", "João Muzzi, Ph.D"),
        p(style = "margin:0", a(href = "mailto:jmuzzi@quantumds.tech", "jmuzzi@quantumds.tech"))),
    tags$iframe(id = "video-fim", class = "fim-video", src = "about:blank",
                `data-src` = "https://www.youtube.com/embed/TwctT3Ncm1w?autoplay=1&loop=1&playlist=TwctT3Ncm1w&rel=0&playsinline=1",
                allow = "accelerometer; autoplay; clipboard-write; encrypted-media; gyroscope; picture-in-picture", allowfullscreen = NA))
)

# ---------------------------------------------------------------- UI
# versão dos arquivos estáticos (evita CSS/JS antigos em cache no navegador)
VERSAO <- format(max(file.mtime(c("www/styles.css", "www/slides.js"))), "%Y%m%d%H%M%S")
ui <- bslib::page(
  lang = "pt-BR",
  theme = bslib::bs_theme(version = 5, primary = NAVY, "font-family-base" = "Inter, system-ui, sans-serif"),
  title = "O p-valor além do 0,05",
  tags$head(tags$link(rel = "stylesheet", href = paste0("styles.css?v=", VERSAO)), tags$script(src = paste0("slides.js?v=", VERSAO)),
            tags$link(rel = "stylesheet", href = "https://cdn.jsdelivr.net/npm/katex@0.16.11/dist/katex.min.css",
                      integrity = "sha384-nB0miv6/jRmo5UMMR1wu3Gz6NLsoTkbqJghGIsx//Rlm+ZU03BU6SQNC66uf4l5+", crossorigin = "anonymous"),
            tags$script(defer = NA, src = "https://cdn.jsdelivr.net/npm/katex@0.16.11/dist/katex.min.js",
                        integrity = "sha384-7zkQWkzuo3B5mTepMUcHkMB5jZaolc2xDwL6VFqjFALcbeS9Ggm/Yr2r3Dy4lfFg", crossorigin = "anonymous"),
            tags$script(defer = NA, src = "https://cdn.jsdelivr.net/npm/katex@0.16.11/dist/contrib/auto-render.min.js",
                        integrity = "sha384-43gviWU0YVjaDtb/GhzOouOXtZMP/7XUzwPTstBeZFe/+rCMvRwr4yROQP43s0Xk", crossorigin = "anonymous",
                        onload = "renderMathInElement(document.body, {delimiters: [{left: '\\\\(', right: '\\\\)', display: false}]});"),
            tags$link(rel = "icon", href = "img/simbolo-cor.svg")),
  div(class = "deck", toc, div(class = "stage", S)),
  uiOutput("fila_ui"),
  div(id = "counter"), div(id = "keys", "← → navegar · + − fonte · T menu · N notas · F tela cheia"),
  div(id = "timer", title = "clique: iniciar/pausar · duplo clique: zerar")
)

# ---------------------------------------------------------------- fila de acesso
# Cada processo R atende até MAX_SESSOES pessoas ao mesmo tempo; as demais esperam numa fila
# e entram sozinhas quando vagar. Sessões paradas há mais de INATIVO_MIN minutos liberam a vaga
# se houver alguém esperando.
MAX_SESSOES <- as.integer(Sys.getenv("MAX_SESSOES", "15"))
INATIVO_MIN <- as.numeric(Sys.getenv("INATIVO_MIN", "10"))
FILA <- new.env(); FILA$ativos <- character(); FILA$espera <- character()

# ---------------------------------------------------------------- server
server <- function(input, output, session) {
  esc <- reactive(input$escala %||% 1)

  # --- fila
  tok <- session$token
  liberado <- reactiveVal(FALSE)
  entrar <- function() {
    FILA$ativos <- union(FILA$ativos, tok); FILA$espera <- setdiff(FILA$espera, tok); liberado(TRUE)
  }
  if (length(FILA$ativos) < MAX_SESSOES && length(FILA$espera) == 0) entrar() else FILA$espera <- c(FILA$espera, tok)
  observe({
    if (liberado()) return()
    invalidateLater(3000)
    if (identical(FILA$espera[1], tok) && length(FILA$ativos) < MAX_SESSOES) entrar()
  })
  session$onSessionEnded(function() {
    FILA$ativos <- setdiff(FILA$ativos, tok); FILA$espera <- setdiff(FILA$espera, tok)
  })
  output$fila_ui <- renderUI({
    if (liberado()) return(NULL)
    invalidateLater(3000)
    pos <- match(tok, FILA$espera)
    div(class = "fila", div(class = "fila-card",
      tags$img(src = "img/simbolo-cor.svg", alt = "", width = 56, height = 56),
      h2("Muita gente acessando agora"),
      p(class = "big", if (is.na(pos)) "Entrando…" else paste0("Você está na fila: posição ", pos)),
      p("A apresentação abre sozinha assim que houver vaga. Não feche nem recarregue esta página."),
      div(class = "fila-spin")))
  })
  # atividade: mudar de slide ou mexer em qualquer controle conta como uso
  ultimo <- Sys.time()
  observe({ reactiveValuesToList(input); ultimo <<- Sys.time() })
  observe({
    invalidateLater(60000)
    if (isolate(liberado()) && length(FILA$espera) > 0 && difftime(Sys.time(), ultimo, units = "mins") > INATIVO_MIN) {
      session$sendCustomMessage("inativo", list())
      session$close()
    }
  })

  # 2.1 altura
  alt <- R$altura
  z_alt <- reactive((input$media_obs - alt$mu0) / (alt$sigma / sqrt(alt$n)))
  p_uni <- reactive(pnorm(z_alt(), lower.tail = FALSE))
  p_bi  <- reactive(2 * pnorm(-abs(z_alt())))
  output$p_altura <- renderUI({
    req(liberado())
    pu <- p_uni(); pb <- p_bi()
    caixa <- function(rot, pergunta, pv) div(class = "pbox",
      div(class = "small muted", rot), div(class = "small muted", pergunta),
      div(class = "pbig", style = paste0("color:", if (pv < 0.05) BLUE else MUTED), HTML(paste("p =", fmtp(pv)))))
    div(div(class = "pboxes", caixa("Unicaudal", "a média é maior?", pu), caixa("Bicaudal", "a média é diferente?", pb)),
        div(class = "small muted", HTML(sprintf("z = %s · erro-padrão = σ/√n = %s cm", fmt(z_alt(), 2), fmt(100 * alt$sigma / sqrt(alt$n), 1)))))
  })
  output$leitura_altura <- renderUI({
    req(liberado())
    xo <- input$media_obs; acima <- xo >= alt$mu0
    div(class = "callout", tags$b("Leitura correta: "),
        "se H₀ for verdadeira, em ", tags$b(pct(p_uni(), 1)), " das amostras de 25 homens que eu poderia ter coletado a média ficaria ",
        tags$b("acima de ", fmt(xo, 2), " m"), " (unicaudal), e em ", tags$b(pct(p_bi(), 1)), " ficaria ",
        tags$b("tão longe de 1,73 m quanto ", fmt(xo, 2), " m, para mais ou para menos"), " (bicaudal). ",
        "O p fala de ", tags$b("amostras hipotéticas"), ", e não de uma porcentagem dos indivíduos.")
  })
  output$plot_altura <- renderPlot({
    req(liberado())
    se <- alt$sigma / sqrt(alt$n); xo <- input$media_obs; d <- abs(xo - alt$mu0)
    g1 <- ggplot(data.frame(x = alt$alturas), aes(x)) +
      geom_histogram(aes(y = after_stat(density)), binwidth = 0.01, fill = NS, colour = "white") +
      stat_function(fun = dnorm, args = list(alt$mu0, alt$sigma), colour = NAVY, linewidth = 1) +
      geom_vline(xintercept = xo, colour = BLUE, linewidth = 1) +
      scale_x_continuous(labels = lab_br, limits = c(1.45, 2.01)) +
      labs(title = "Indivíduos: 10.000 homens", subtitle = "linha azul = média observada", x = "altura (m)", y = NULL) +
      theme(axis.text.y = element_blank())
    xmin <- min(alt$mu0 - 4.5 * se, xo - 0.01); xmax <- max(alt$mu0 + 4.5 * se, xo + 0.01)
    xs <- seq(xmin, xmax, length.out = 800)
    den <- data.frame(x = xs, y = dnorm(xs, alt$mu0, se)); ymax <- max(den$y)
    bi_hi <- subset(den, x >= alt$mu0 + d); bi_lo <- subset(den, x <= alt$mu0 - d); uni <- subset(den, x >= xo)
    g2 <- ggplot(data.frame(x = alt$medias), aes(x)) +
      geom_histogram(aes(y = after_stat(density)), binwidth = 0.002, fill = "#DCE3EC", colour = "white") +
      geom_line(data = den, aes(x, y), colour = NAVY, linewidth = 1) +
      geom_area(data = bi_lo, aes(x, y), fill = "#6FB2E6") +
      geom_area(data = bi_hi, aes(x, y), fill = "#6FB2E6") +
      geom_area(data = uni, aes(x, y), fill = NAVY, alpha = .85) +
      geom_vline(xintercept = xo, colour = BLUE, linewidth = 1) +
      scale_x_continuous(labels = lab_br) +
      labs(title = "Médias de 25 homens, sob H₀",
           subtitle = paste0("unicaudal p = ", fmt(p_uni(), 3), " (azul-escuro)\nbicaudal p = ", fmt(p_bi(), 3), " (azul-claro, 2 caudas)"),
           x = "média da amostra (m)", y = NULL) +
      theme(axis.text.y = element_blank())
    (g1 / g2 + plot_layout(heights = c(1, 1.5))) & tq(esc())
  }, res = 88)

  # 4.3 p vs n
  output$plot_pvsn <- renderPlot({
    req(liberado())
    g <- R$p_vs_n$grade; rot <- c("d = 0,1 (pequeno)", "d = 0,5 (médio)", "d = 1,2 (grande)")
    g$efeito <- factor(rot[match(g$d, c(0.1, 0.5, 1.2))], levels = rot); g$p <- pmax(g$p, 1e-9)
    cr <- data.frame(n = R$p_vs_n$n_cruza, p = 0.05, efeito = factor(rot, levels = rot))
    ggplot(g, aes(n, p, colour = efeito)) +
      geom_hline(yintercept = 0.05, linetype = 2, colour = INK) +
      annotate("text", x = 5000, y = 0.05, label = "α = 0,05", vjust = -0.5, hjust = 1, family = "Inter", size = 5) +
      geom_line(linewidth = 1.4) +
      geom_point(data = cr, size = 4.5, colour = "white") + geom_point(data = cr, size = 3.2) +
      geom_label(data = cr, aes(label = paste0("n ≥ ", ceiling(n))), vjust = 1.4, family = "Inter", size = 4.6,
                 colour = INK, fill = "white", show.legend = FALSE) +
      scale_x_log10(breaks = c(3, 10, 30, 100, 300, 1000, 5000), labels = lab_br) +
      scale_y_log10(labels = scales::label_log(), breaks = 10^(0:-8), expand = expansion(0)) +
      coord_cartesian(ylim = c(1e-8, 1)) +
      scale_colour_manual(values = c(RAMP[1], RAMP[3], RAMP[4]), name = NULL) +
      labs(title = "Mesmo efeito, n diferente → veredito diferente",
           subtitle = "Teste t para duas amostras; populações com DP = 1; p calculado no efeito verdadeiro",
           x = "n por grupo (escala log)", y = "p-valor (escala log)") + tq(esc())
  }, res = 88)

  # 4.4 simulador
  st <- reactiveValues(modo = "um", x = NULL, y = NULL, jx = NULL, jy = NULL, t = NULL, p = NULL, ts = NULL, ps = NULL, n = 10, d = 0.5)
  rodar_um <- function() {
    n <- input$sim_n %||% 10; d <- input$sim_d %||% 0.5
    x <- rnorm(n); y <- rnorm(n, d); sp <- sqrt((var(x) + var(y)) / 2); t <- (mean(y) - mean(x)) / (sp * sqrt(2 / n))
    # jitter sorteado junto com o experimento: o render não pode mexer no RNG global (set.seed lá congelava os sorteios seguintes)
    st$jx <- runif(n, -.18, .18); st$jy <- runif(n, -.18, .18)
    st$modo <- "um"; st$x <- x; st$y <- y; st$t <- t; st$p <- 2 * pt(-abs(t), 2 * n - 2); st$n <- n; st$d <- d
  }
  observeEvent(input$sim_um, rodar_um(), ignoreNULL = FALSE)
  observeEvent(input$sim_mil, {
    n <- input$sim_n; d <- input$sim_d; R_ <- 1000
    X <- matrix(rnorm(n * R_), n); Y <- matrix(rnorm(n * R_, d), n)
    sp <- sqrt((apply(X, 2, var) + apply(Y, 2, var)) / 2)
    t <- (colMeans(Y) - colMeans(X)) / (sp * sqrt(2 / n))
    st$modo <- "mil"; st$ts <- t; st$ps <- 2 * pt(-abs(t), 2 * n - 2); st$n <- n; st$d <- d
  })
  # layout comum dos gráficos plotly
  ply <- function(p, titulo, xlab, ylab = NULL, legenda = TRUE) {
    layout(p, title = list(text = titulo, x = 0, xanchor = "left", y = 0.99, yanchor = "top", font = list(family = "Montserrat", size = 15 * esc(), color = NAVY)),
           font = list(family = "Inter", color = TEXT, size = 12.5 * esc()), separators = ",.",
           xaxis = list(title = xlab, gridcolor = LINE, zeroline = FALSE),
           yaxis = list(title = ylab, gridcolor = LINE, zeroline = FALSE),
           showlegend = legenda, legend = list(orientation = "h", x = 0, y = 1, yanchor = "bottom", font = list(size = 11.5 * esc())),
           margin = list(l = 50, r = 10, t = if (legenda) 64 else 36, b = 10), plot_bgcolor = "white", paper_bgcolor = "white",
           bargap = 0.05, hoverlabel = list(font = list(family = "Inter"))) |>
      config(displaylogo = FALSE, modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d"))
  }
  hist_bins <- function(v, breaks) {
    h <- hist(v, breaks = breaks, plot = FALSE)
    data.frame(x = h$mids, lo = head(h$breaks, -1), hi = h$breaks[-1], n = h$counts, w = diff(h$breaks))
  }
  output$plot_sim_a <- renderPlotly({
    req(liberado())
    if (st$modo == "um") {
      jx <- st$jx; jy <- st$jy
      dobs <- mean(st$y) - mean(st$x)
      plot_ly() |>
        add_markers(x = st$x, y = 0 + jx, name = "controle", marker = list(color = NS, size = if (st$n > 60) 6 else 10, opacity = .8),
                    hovertemplate = "controle: %{x:.2f}<extra></extra>") |>
        add_markers(x = st$y, y = 1 + jy, name = "tratado", marker = list(color = BLUE, size = if (st$n > 60) 6 else 10, opacity = .8),
                    hovertemplate = "tratado: %{x:.2f}<extra></extra>") |>
        add_segments(x = mean(st$x), xend = mean(st$x), y = -.35, yend = .35, name = "média", line = list(color = INK, width = 4),
                     hovertemplate = paste0("média controle: ", fmt(mean(st$x), 2), "<extra></extra>")) |>
        add_segments(x = mean(st$y), xend = mean(st$y), y = .65, yend = 1.35, showlegend = FALSE, line = list(color = INK, width = 4),
                     hovertemplate = paste0("média tratado: ", fmt(mean(st$y), 2), "<extra></extra>")) |>
        ply(paste0("Os dados · Δ observado = ", fmt(dobs, 2), " DP (verdadeiro: ", fmt(st$d, 2), ")"), "valor (DP)", legenda = FALSE) |>
        layout(yaxis = list(tickvals = c(0, 1), ticktext = c("controle", "tratado"), range = c(-.6, 1.6), title = NULL))
    } else {
      a <- as.numeric(input$sim_a); gl <- 2 * st$n - 2; crit <- qt(1 - a / 2, gl)
      lim <- min(max(abs(st$ts), 5) + .5, 15)
      b <- hist_bins(pmax(pmin(st$ts, lim), -lim), seq(-lim, lim, length.out = 51)); b$sig <- abs(b$x) >= crit
      xs <- seq(-lim, lim, length.out = 400); escala <- length(st$ts) * b$w[1]
      plot_ly() |>
        add_bars(data = subset(b, !sig), x = ~x, y = ~n, width = ~w * .95, name = "t dos experimentos (p ≥ α)", marker = list(color = NS),
                 customdata = ~paste0(fmt(lo, 2), " a ", fmt(hi, 2)), hovertemplate = "t entre %{customdata}<br><b>%{y} experimentos</b><extra></extra>") |>
        add_bars(data = subset(b, sig), x = ~x, y = ~n, width = ~w * .95, name = "t dos experimentos (p < α)", marker = list(color = BLUE),
                 customdata = ~paste0(fmt(lo, 2), " a ", fmt(hi, 2)), hovertemplate = "t entre %{customdata}<br><b>%{y} experimentos</b><extra></extra>") |>
        add_lines(x = xs, y = dt(xs, gl) * escala, name = "distribuição t esperada sem efeito (H₀)", line = list(color = NAVY, width = 2.5),
                  hoverinfo = "skip") |>
        ply("t de 1.000 experimentos vs. o esperado sem efeito", "t", "experimentos") |>
        layout(barmode = "overlay")
    }
  })
  output$plot_sim_b <- renderPlotly({
    req(liberado())
    a <- as.numeric(input$sim_a); gl <- 2 * st$n - 2; crit <- qt(1 - a / 2, gl)
    if (st$modo == "um") {
      to <- st$t; lim <- min(max(5, abs(to) + .5), 15)
      xs <- seq(-lim, lim, length.out = 600); y <- dt(xs, gl)
      tail_hi <- xs >= abs(to); tail_lo <- xs <= -abs(to)
      plot_ly() |>
        add_lines(x = xs, y = y, name = "distribuição t sob H₀", line = list(color = NAVY, width = 2.5), hoverinfo = "skip") |>
        add_lines(x = c(abs(to), xs[tail_hi]), y = c(0, y[tail_hi]), fill = "tozeroy", fillcolor = "rgba(26,127,203,.75)",
                  line = list(width = 0), name = "p-valor (área)", hoverinfo = "skip") |>
        add_lines(x = c(xs[tail_lo], -abs(to)), y = c(y[tail_lo], 0), fill = "tozeroy", fillcolor = "rgba(26,127,203,.75)",
                  line = list(width = 0), showlegend = FALSE, hoverinfo = "skip") |>
        add_segments(x = to, xend = to, y = 0, yend = max(y), name = paste0("t observado = ", fmt(to, 2)),
                     line = list(color = BLUE, width = 3), hovertemplate = paste0("t observado = ", fmt(to, 2), "<extra></extra>")) |>
        add_segments(x = c(-crit, crit), xend = c(-crit, crit), y = 0, yend = max(y), name = "valor crítico",
                     line = list(color = MUTED, width = 1.5, dash = "dot"), hovertemplate = paste0("valor crítico ±", fmt(crit, 2), "<extra></extra>")) |>
        ply("Onde o t observado cai, se não houvesse efeito", "t") |>
        layout(yaxis = list(showticklabels = FALSE, title = NULL))
    } else {
      b <- hist_bins(st$ps, seq(0, 1, 0.05)); b$sig <- b$hi <= a + 1e-9
      plot_ly(b, x = ~x, y = ~n, type = "bar", width = 0.05 * .95, marker = list(color = ifelse(b$sig, BLUE, NS)),
              customdata = ~paste0(fmt(lo, 2), " a ", fmt(hi, 2)),
              hovertemplate = "p entre %{customdata}<br><b>%{y} experimentos</b><extra></extra>") |>
        ply("p-valores dos 1.000 experimentos", "p-valor", "experimentos", legenda = FALSE) |>
        layout(xaxis = list(range = c(-0.01, 1.01)))
    }
  })
  output$sim_txt <- renderUI({
    req(liberado())
    a <- as.numeric(input$sim_a)
    if (st$modo == "um") {
      sig <- st$p < a
      div(class = "result", style = "display:flex;gap:1.2rem;align-items:baseline;flex-wrap:wrap;margin-top:.3rem",
          span(class = "pbig", style = paste0("color:", if (sig) BLUE else MUTED), HTML(paste("p =", fmtp(st$p)))),
          span(HTML(sprintf("Δ observado = <b>%s DP</b> · t = %s", fmt(mean(st$y) - mean(st$x), 2), fmt(st$t, 2)))),
          span(if (sig) "✅ \"significativo\"" else "⬜ \"não significativo\"", HTML(paste(" a α =", fmt(a, 2)))))
    } else {
      share <- mean(st$ps < a)
      div(class = "result", style = "display:flex;gap:1.2rem;align-items:baseline;flex-wrap:wrap;margin-top:.3rem",
          span(class = "pbig", style = paste0("color:", BLUE), pct(share, 1)),
          span(HTML(paste0("dos 1.000 experimentos (n = ", st$n, " por grupo, Δ = ", fmt(st$d, 2), ") tiveram p &lt; ", fmt(a, 2), " → ",
                           if (st$d == 0) "<b>taxa de erro tipo I</b> (≈ α)" else
                             paste0("<b>poder empírico</b> (teórico: ", pct(pwr.t.test(n = st$n, d = st$d, sig.level = a)$power, 1), ")")))))
    }
  })

  # 5.2 feijão
  output$plot_feijao <- renderPlot({
    req(liberado())
    s <- 0.07; ef <- 0.8 * s; mu <- 1.73
    xs <- seq(1.45, 2.05, length.out = 500)
    hs <- c("H₀: não come feijão", "H1: come mais feijão")
    pop <- rbind(data.frame(x = xs, y = dnorm(xs, mu, s), h = hs[1]),
                 data.frame(x = xs, y = dnorm(xs, mu + ef, s), h = hs[2]))
    pop$h <- factor(pop$h, levels = hs); ytop <- dnorm(mu, mu, s)
    g1 <- ggplot(pop, aes(x, y, linetype = h)) + geom_line(linewidth = 1, colour = NAVY) +
      geom_segment(data = data.frame(x = c(mu, mu + ef), h = factor(hs, levels = hs)), aes(x = x, xend = x, y = 0, yend = ytop),
                   colour = NAVY, linewidth = .7) +
      annotate("label", x = mu, y = ytop * 1.08, label = "média 1,73 m", hjust = 1.05, family = "Inter", size = 4, colour = NAVY, label.size = 0) +
      annotate("label", x = mu + ef, y = ytop * 1.08, label = paste0("média ", fmt(mu + ef, 3), " m"), hjust = -0.05, family = "Inter",
               size = 4, colour = NAVY, label.size = 0) +
      scale_x_continuous(labels = lab_br) + scale_y_continuous(expand = expansion(c(0, .15))) +
      scale_linetype_manual(values = setNames(c("solid", "dashed"), hs), name = NULL) +
      labs(title = "Alturas individuais", x = "altura (m)", y = NULL) + theme(axis.text.y = element_blank())
    ns <- c(5, 10, 25, 50)
    dd <- do.call(rbind, lapply(ns, function(n) {
      se <- s * sqrt(2 / n); gl <- 2 * n - 2; crit <- qt(.975, gl) * se
      x <- seq(-0.09, 0.15, length.out = 500)
      rbind(data.frame(n = n, x = x, y = dt(x / se, gl) / se, h = "H₀", crit = crit),
            data.frame(n = n, x = x, y = dt(x / se, gl, ncp = ef / se) / se, h = "H1", crit = crit))
    }))
    pw <- data.frame(n = ns, poder = sapply(ns, \(n) pwr.t.test(n = n, d = 0.8)$power))
    dd$painel <- factor(paste0("n = ", dd$n, " por grupo · poder = ", pct(pw$poder[match(dd$n, pw$n)])),
                        levels = paste0("n = ", ns, " por grupo · poder = ", pct(pw$poder)))
    h1 <- subset(dd, h == "H1")
    g2 <- ggplot(dd, aes(x, y)) +
      geom_area(data = subset(h1, x < crit), fill = REDF, alpha = .9) +
      geom_area(data = subset(h1, x >= crit), fill = BLUE, alpha = .55) +
      geom_line(aes(linetype = h), linewidth = .9, colour = NAVY) +
      geom_vline(aes(xintercept = crit), linetype = 3, colour = INK, linewidth = .8) +
      facet_wrap(~painel, ncol = 2, scales = "free_x") +
      scale_linetype_manual(values = c(`H₀` = "solid", H1 = "dashed"), guide = "none") +
      scale_x_continuous(labels = lab_br, breaks = c(-0.05, 0, 0.05, 0.10), limits = c(-0.09, 0.15)) +
      labs(title = "Diferença entre as médias dos grupos", subtitle = "pontilhado = valor crítico (α = 0,05)",
           x = "diferença de altura entre os grupos (m)", y = NULL) +
      theme(axis.text.y = element_blank(), legend.position = "none", panel.spacing = unit(1.2, "lines"))
    (g1 / g2 + plot_layout(heights = c(1, 3))) & tq(esc())
  }, res = 88)

  # 5.4 curvas (plotly)
  output$plot_curvas <- renderPlotly({
    req(liberado())
    cv <- R$curvas_poder$curvas; cv$lab <- paste("d =", sub("\\.", ",", cv$d))
    cols <- setNames(RAMP, paste("d =", c("0,5", "0,8", "1,2", "2")))
    p <- plot_ly()
    for (k in names(cols)) {
      s <- cv[cv$lab == k, ]
      p <- add_lines(p, data = s, x = ~n, y = ~poder, name = k, line = list(color = cols[[k]], width = 3),
                     hovertemplate = paste0("<b>n = %{x}</b><br>", k, " · poder = %{y:.0%}<extra></extra>"))
    }
    eixo <- list(nticks = 20, gridcolor = LINE, zeroline = FALSE, showspikes = TRUE, spikemode = "across", spikethickness = 1,
                 spikecolor = MUTED, spikedash = "dot")
    layout(p, font = list(family = "Inter", color = TEXT, size = 15 * esc()),
      xaxis = c(eixo, list(title = "n por grupo", range = c(2, 80))),
      yaxis = c(eixo, list(title = "poder", tickformat = ".0%", range = c(0, 1.02))),
      shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = .8, y1 = .8, line = list(dash = "dash", color = INK, width = 1.5))),
      legend = list(orientation = "h", y = 1.1), separators = ",.", hovermode = "closest",
      hoverlabel = list(font = list(family = "Inter", size = 14 * esc())),
      updatemenus = list(list(type = "buttons", direction = "right", x = 1, xanchor = "right", y = 1.18, buttons = list(
        list(label = "n de 2 a 10 (bancada)", method = "relayout", args = list(list(xaxis.range = c(2, 10), yaxis.range = c(0, 1.02)))),
        list(label = "n de 2 a 80", method = "relayout", args = list(list(xaxis.range = c(2, 80), yaxis.range = c(0, 1.02)))))))) |>
      config(displaylogo = FALSE)
  })

  # 5.5 maldição
  output$plot_maldicao <- renderPlot({
    req(liberado())
    df <- data.frame(dif = mc[, "dif"], sig = ifelse(mc_sig, "p < 0,05 (publicável)", "p ≥ 0,05"))
    ggplot(df, aes(dif, fill = sig)) + geom_histogram(binwidth = 0.05, colour = "white") +
      geom_vline(xintercept = 0.5, linewidth = 1, colour = INK) +
      geom_vline(xintercept = mean(mc[mc_sig, "dif"]), linewidth = 1, linetype = 2, colour = BLUE) +
      scale_fill_manual(values = c("p ≥ 0,05" = NS, "p < 0,05 (publicável)" = BLUE), name = NULL) +
      scale_x_continuous(labels = lab_br) +
      labs(title = "20.000 experimentos",
           subtitle = paste0("preta: efeito real (0,50)\nazul: média dos signif. (",
                             fmt(mean(mc[mc_sig, "dif"]), 2), ")"),
           x = "diferença estimada (DP)", y = "experimentos") + tq(esc())
  }, res = 88)

  # 6.1 meta
  output$plot_meta <- renderPlot({
    req(liberado())
    fp <- me; fp$estudo <- factor(fp$estudo, levels = rev(fp$estudo)); fp$sig <- fp$p < 0.05
    fp$comb <- grepl("Combinado", fp$estudo)
    ggplot(fp, aes(est, estudo)) +
      geom_vline(xintercept = 0, linewidth = 1, colour = INK) +
      geom_vline(xintercept = 0.5, linetype = 3, colour = MUTED) +
      geom_errorbarh(aes(xmin = lo, xmax = hi), height = .25, colour = "#8A95A6") +
      geom_point(aes(colour = sig, size = comb, shape = comb)) +
      scale_colour_manual(values = c(`FALSE` = NS, `TRUE` = BLUE), guide = "none") +
      scale_size_manual(values = c(3.5, 6.5), guide = "none") + scale_shape_manual(values = c(16, 18), guide = "none") +
      scale_x_continuous(labels = lab_br) +
      labs(title = "Um a um × combinado", subtitle = "pontilhado = efeito real\nazul = p < 0,05", x = "diferença (DP)", y = NULL) + tq(esc())
  }, res = 88)
}

shinyApp(ui, server)
