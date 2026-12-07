# =============================================================================
# O p-valor além do 0,05 — código para replicar todas as simulações
# João Muzzi, Ph.D · Pós-Graduação em Parasitologia, Patologia e Microbiologia – UFPR
#
# Cada bloco "## ---- nome ----" é independente depois do bloco "setup".
# O app Shiny lê este arquivo, executa os blocos e mostra o código de cada um.
# =============================================================================

## ---- setup ----
library(pwr)   # cálculos de poder (Champely, 2020)

## ---- altura ----
# Exemplo genérico: altura de homens adultos
mu0   <- 1.73    # média populacional sob H0 (m)
sigma <- 0.07    # desvio-padrão populacional (m)
n     <- 25      # homens na amostra

set.seed(10)
alturas <- rnorm(10000, mu0, sigma)                              # 10.000 indivíduos
medias  <- replicate(10000, mean(rnorm(n, mu0, sigma)))          # 10.000 amostras de 25 homens

# p-valor de uma média observada (teste z, sigma conhecido)
p_valor <- function(media_obs, caudas = c("unicaudal", "bicaudal")) {
  caudas <- match.arg(caudas)
  z <- (media_obs - mu0) / (sigma / sqrt(n))
  if (caudas == "bicaudal") 2 * pnorm(-abs(z)) else pnorm(z, lower.tail = FALSE)
}
p_valor(1.7563, "unicaudal")   # ≈ 0,03 : a média é MAIOR que 1,73 m?
p_valor(1.7563, "bicaudal")    # ≈ 0,06 : a média é DIFERENTE de 1,73 m?

## ---- hemoglobina ----
# Mesma diferença, n diferente: hemoglobina (g/dL) em dois grupos
set.seed(2026)
hb_media <- 14; hb_dp <- 1.2
cenarios <- expand.grid(n = c(5, 50, 5000), diferenca = c(1.5, 0.1))
cenarios <- cenarios[, c("diferenca", "n")]

uma_sim <- function(dif, n) t.test(rnorm(n, hb_media, hb_dp), rnorm(n, hb_media + dif, hb_dp))$p.value
cenarios$d        <- cenarios$diferenca / hb_dp
cenarios$p_um_exp <- mapply(uma_sim, cenarios$diferenca, cenarios$n)
cenarios$poder    <- mapply(function(dif, n) mean(replicate(1000, uma_sim(dif, n)) < 0.05),
                            cenarios$diferenca, cenarios$n)
cenarios

## ---- p_vs_n ----
# p-valor "esperado" (calculado no efeito verdadeiro) em função de n, teste t para duas amostras
p_no_efeito <- function(n, d) 2 * pt(-d * sqrt(n / 2), df = 2 * n - 2)
grade <- expand.grid(n = round(10^seq(log10(3), log10(5000), length.out = 200)), d = c(0.1, 0.5, 1.2))
grade$p <- mapply(p_no_efeito, grade$n, grade$d)

# n a partir do qual p < 0,05 para cada d
n_cruza <- sapply(c(0.1, 0.5, 1.2), function(d)
  uniroot(function(n) p_no_efeito(n, d) - 0.05, c(2.01, 1e5))$root)
setNames(ceiling(n_cruza), c("d = 0,1", "d = 0,5", "d = 1,2"))

## ---- simulador ----
# Um experimento: dois grupos normais com DP = 1, médias separadas por delta
experimento <- function(n, delta) {
  controle <- rnorm(n, 0, 1)
  tratado  <- rnorm(n, delta, 1)
  tt <- t.test(tratado, controle, var.equal = TRUE)   # t = (média_T - média_C) / (s_p * sqrt(2/n))
  c(dif = mean(tratado) - mean(controle), t = unname(tt$statistic), p = tt$p.value)
}
set.seed(1)
experimento(n = 10, delta = 0.5)

# 1.000 experimentos: fração com p < 0,05 = poder empírico (ou erro tipo I, se delta = 0)
res <- t(replicate(1000, experimento(n = 10, delta = 0.5)))
mean(res[, "p"] < 0.05)
hist(res[, "p"], breaks = 20, main = "p-valores de 1.000 experimentos", xlab = "p-valor")

## ---- feijao ----
# Quem come mais feijão é mais alto? H1 verdadeira: +0,8 DP = +5,6 cm
sigma_alt <- 0.07; efeito <- 0.8 * sigma_alt
poder_feijao <- sapply(c(5, 10, 25, 50), function(n)
  pwr.t.test(n = n, d = efeito / sigma_alt, sig.level = 0.05)$power)
setNames(round(poder_feijao, 2), paste("n =", c(5, 10, 25, 50)))

## ---- poder_tabela ----
# (a) n por grupo para 80% de poder, teste t bicaudal, alfa = 0,05
n_80 <- sapply(c(0.2, 0.5, 0.8, 1.2, 2), function(d)
  ceiling(pwr.t.test(d = d, power = 0.8, sig.level = 0.05)$n))
# (b) poder com n fixo, típico de bancada
poder_n <- outer(c(3, 5, 10), c(0.5, 0.8, 1.2, 2), Vectorize(function(n, d)
  pwr.t.test(n = n, d = d, sig.level = 0.05)$power))
d_min <- sapply(c(3, 5, 10), function(n) pwr.t.test(n = n, power = 0.8, sig.level = 0.05)$d)
n_80; round(poder_n, 2); round(d_min, 2)

## ---- curvas_poder ----
curvas <- expand.grid(n = 2:80, d = c(0.5, 0.8, 1.2, 2))
curvas$poder <- mapply(function(n, d) pwr.t.test(n = n, d = d)$power, curvas$n, curvas$d)
head(curvas)

## ---- maldicao ----
# Maldição do vencedor: efeito verdadeiro d = 0,5 com n = 10 por grupo
set.seed(3)
sims <- t(replicate(20000, {
  a <- rnorm(10); b <- rnorm(10, 0.5)
  c(dif = mean(b) - mean(a), p = t.test(b, a)$p.value)
}))
sig <- sims[, "p"] < 0.05
c(poder = mean(sig), media_todos = mean(sims[, "dif"]), media_significativos = mean(sims[sig, "dif"]))

# Quantos experimentos seriam necessários para replicar um resultado significativo?
poder_real <- pwr.t.test(n = 10, d = 0.5)$power             # poder com o efeito verdadeiro
d_publicado <- mean(sims[sig, "dif"])                        # efeito "publicado" (inflado)
n_planejado <- ceiling(pwr.t.test(d = d_publicado, power = 0.8)$n)   # n que o replicador planejaria
poder_replicacao <- pwr.t.test(n = n_planejado, d = 0.5)$power       # poder real dessa replicação
c(tentativas_n10 = 1 / poder_real, n_planejado = n_planejado,
  poder_replicacao = poder_replicacao, tentativas_replicacao = 1 / poder_replicacao)

## ---- meta ----
# Seis estudos pequenos do mesmo efeito verdadeiro (d = 0,5), n = 10 por grupo
set.seed(2)
estudos <- do.call(rbind, lapply(1:6, function(i) {
  a <- rnorm(10); b <- rnorm(10, 0.5); tt <- t.test(b, a)
  data.frame(estudo = paste("Estudo", i), est = mean(b) - mean(a),
             lo = tt$conf.int[1], hi = tt$conf.int[2], p = tt$p.value, se = tt$stderr)
}))
# Meta-análise de efeito fixo (inverso da variância)
w <- 1 / estudos$se^2
comb_est <- sum(w * estudos$est) / sum(w); comb_se <- sqrt(1 / sum(w))
combinado <- data.frame(estudo = "Combinado (efeito fixo)", est = comb_est,
                        lo = comb_est - 1.96 * comb_se, hi = comb_est + 1.96 * comb_se,
                        p = 2 * pnorm(-abs(comb_est / comb_se)), se = comb_se)
rbind(estudos, combinado)

## ---- meta_freq ----
# Quão típico é esse resultado? Repetir o cenário inteiro 2.000 vezes
set.seed(99)
reps <- replicate(2000, {
  r <- sapply(1:6, function(i) { a <- rnorm(10); b <- rnorm(10, 0.5); tt <- t.test(b, a)
    c(est = mean(b) - mean(a), se = tt$stderr, p = tt$p.value) })
  w <- 1 / r["se", ]^2; z <- sum(w * r["est", ]) / sum(w) / sqrt(1 / sum(w))
  c(n_indiv_sig = sum(r["p", ] < 0.05), comb_sig = 2 * pnorm(-abs(z)) < 0.05)
})
c(comb_significativo = mean(reps["comb_sig", ]), no_max_1_indiv_sig = mean(reps["n_indiv_sig", ] <= 1))

## ---- salmao ----
# Um cérebro sem sinal nenhum: 130.000 voxels, cada um testado separadamente
set.seed(2009)
m <- 130000
z <- rnorm(m)                    # nenhum voxel tem efeito real
p <- 2 * pnorm(-abs(z))
voxels <- c(
  sem_correcao_005   = sum(p < 0.05),
  sem_correcao_0001  = sum(p < 0.001),
  bonferroni         = sum(p.adjust(p, "bonferroni") < 0.05),
  holm               = sum(p.adjust(p, "holm") < 0.05),
  benjamini_hochberg = sum(p.adjust(p, "BH") < 0.05)
)
voxels

## ---- phacking ----
# Sem efeito nenhum. O analista testa 2 desfechos ou a média deles, com e sem remover
# "outliers" (> 2 DP), e acrescenta 10 animais por grupo se não der significativo.
set.seed(11)
um_estudo <- function(n = 20, extra = 10) {
  gera <- function(k) { z <- rnorm(k); cbind(y1 = z + rnorm(k), y2 = z + rnorm(k)) }
  g1 <- gera(n + extra); g2 <- gera(n + extra)
  melhor_p <- function(a, b) {
    ya <- list(a[, 1], a[, 2], rowMeans(a)); yb <- list(b[, 1], b[, 2], rowMeans(b))
    tira_outlier <- function(v) v[abs(scale(v)) < 2]
    min(sapply(1:3, function(j) c(t.test(ya[[j]], yb[[j]])$p.value,
                                  t.test(tira_outlier(ya[[j]]), tira_outlier(yb[[j]]))$p.value)))
  }
  p1 <- melhor_p(g1[1:n, ], g2[1:n, ])
  if (p1 < 0.05) p1 else min(p1, melhor_p(g1, g2))
}
honesto  <- mean(replicate(5000, t.test(rnorm(20), rnorm(20))$p.value < 0.05))
flexivel <- mean(replicate(5000, um_estudo() < 0.05))
c(honesto = honesto, flexivel = flexivel)
