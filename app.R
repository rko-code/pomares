# Delineamentos para Pomares - Higa
# Autores: Rafael Kuster de Oliveira e Antonio R. Higa.
# Licenca MIT (arquivo LICENSE). Codigo-fonte: https://github.com/rko-code/pomares
# Rodar com shiny::runApp("caminho/para/a/pasta").
# Requer shiny >= 1.6.0 e ggplot2 >= 3.4.0.
library(shiny)
library(ggplot2)
library(openxlsx)
library(shinythemes)
library(RColorBrewer)
library(colorspace)
library(shinycssloaders)
library(shinyFeedback)
library(hover)

# Versao mostrada no rodape. Atualizar junto com CITATION.cff e README.md a
# cada nova versao publicada.
VERSAO_APP <- "1.0.0"
URL_CODIGO <- "https://github.com/rko-code/pomares"

# Limite de arvores por delineamento. Acima disso o desenho do mapa demora
# demais e trava o app para os outros usuarios.
MAX_ARVORES <- 100000L
MAX_POSICOES_SOMBREADAS <- 20000L

# Resolucao do mapa na tela (pixels por polegada) e menor texto que ainda se
# le na tela: 5 pixels de altura, em milimetros.
RES_TELA <- 93
MIN_TEXTO_TELA_MM <- 5 / RES_TELA * 25.4

inteiro_entre <- function(x, lo, hi) {
  is.numeric(x) && length(x) == 1L && is.finite(x) &&
    x == floor(x) && x >= lo && x <= hi
}

# Tamanho efetivo no plantio ----
# Pomar por mudas (PSM): F familias de polinizacao aberta, uma planta por bloco
# em B blocos e coancestria "theta" entre plantas da mesma familia:
#   Ne = F * B / (1 + 2 * (B - 1) * theta)
# Com theta = 1/8 (meios-irmaos) isso e 4 * F * B / (B + 3), a formula de
# Vencovsky (1987) com controle gametico feminino e n = F * B plantas.
# Pomar clonal (PCS): os rametes de um clone sao geneticamente identicos,
# entao Ne = numero de clones.
# Nos dois casos supoe matrizes ou clones nao aparentados e nao endogamicos e
# todas as arvores vivas; por isso e um valor maximo.
THETA_MEIOS_IRMAOS <- 0.125
THETA_MAX <- 0.5
TIPOS_POMAR <- c(psm = "Por mudas (PSM)", pcs = "Clonal (PCS)")

theta_valida <- function(theta) {
  is.numeric(theta) && length(theta) == 1L && is.finite(theta) &&
    theta >= THETA_MEIOS_IRMAOS && theta <= THETA_MAX
}

tamanho_efetivo <- function(tratamentos, blocos, tipo = "psm",
                            theta = THETA_MEIOS_IRMAOS) {
  if (identical(tipo, "pcs")) return(tratamentos)
  tratamentos * blocos / (1 + 2 * (blocos - 1) * theta)
}

# Como o Ne e calculado: tipo de pomar e coancestria dentro das familias.
# Campo em branco usa 0,125. Um valor digitado fora da faixa NAO e trocado
# pelo padrao: a coancestria fica NA e o Ne deixa de ser calculado, para que
# um erro de digitacao nao vire uma estimativa maior nos arquivos.
config_ne <- function(tipo = "psm", theta = THETA_MEIOS_IRMAOS) {
  em_branco <- is.null(theta) || length(theta) != 1L || is.na(theta)
  list(tipo = if (identical(tipo, "pcs")) "pcs" else "psm",
       theta = if (em_branco) {
         THETA_MEIOS_IRMAOS
       } else if (theta_valida(theta)) {
         theta
       } else {
         NA_real_
       },
       theta_informada = if (em_branco) NA_real_ else theta)
}

# O Ne so falta no pomar por mudas com coancestria invalida.
ne_disponivel <- function(cfg) cfg$tipo == "pcs" || !is.na(cfg$theta)

# Faixa do Ne em relacao as referencias de 75 e 150.
faixa_ne <- function(ne) {
  if (ne >= 150) "150 ou mais" else if (ne >= 75) "75 ou mais" else "abaixo de 75"
}

# "familias" no pomar por mudas, "clones" no pomar clonal.
nome_tratamento <- function(cfg, forma = "plural") {
  clonal <- cfg$tipo == "pcs"
  switch(forma,
    plural = if (clonal) "clones" else "famílias",
    titulo = if (clonal) "Clones" else "Famílias",
    coluna = if (clonal) "Clone" else "Familia"
  )
}

# Delineamento ----
# Cada bloco recebe uma copia de cada familia. Se houver menos familias do que
# posicoes no bloco, as posicoes restantes ficam vazias (NA). A distancia e
# medida em posicoes da grade (distancia de Chebyshev com diagonal_exclusion).
# Os blocos sao numerados da esquerda para a direita e de cima para baixo.
higa <- function(rows, columns, block_rows = 2L, block_cols = 2L,
                 families = rows * columns, distance = 2L,
                 diagonal_exclusion = TRUE, seed = NULL,
                 max_sweeps = 100L, max_restarts = 3L, timeout = 20) {
  if (!inteiro_entre(rows, 4, 200) || !inteiro_entre(columns, 4, 200))
    stop("Linhas e colunas por bloco devem ser inteiros entre 4 e 200.")
  if (!inteiro_entre(block_rows, 1, 20) || !inteiro_entre(block_cols, 1, 20))
    stop("Blocos na horizontal e na vertical devem ser inteiros entre 1 e 20.")
  if (!inteiro_entre(families, 2, rows * columns))
    stop(sprintf("O número de famílias ou clones deve ser um inteiro entre 2 e %d (linhas × colunas do bloco).",
                 as.integer(rows * columns)))
  if (rows * columns * block_rows * block_cols > MAX_ARVORES)
    stop(sprintf("O delineamento teria %s posições; o limite é %s. Reduza os blocos ou as dimensões.",
                 format(rows * columns * block_rows * block_cols, big.mark = ".", decimal.mark = ","),
                 format(MAX_ARVORES, big.mark = ".", decimal.mark = ",")))
  if (!inteiro_entre(distance, 1, 2)) stop("O raio de exclusão deve ser 1 ou 2.")
  if (!inteiro_entre(max_sweeps, 1, 10000) || !inteiro_entre(max_restarts, 1, 100))
    stop("Limites de tentativas inválidos.")
  if (length(timeout) != 1L || !is.finite(timeout) || timeout <= 0)
    stop("O tempo limite deve ser positivo.")
  if (!is.null(seed)) {
    if (!inteiro_entre(seed, 1, .Machine$integer.max))
      stop("O código do sorteio deve ser um inteiro positivo.")
    set.seed(as.integer(seed))
  }

  r <- as.integer(rows)
  co <- as.integer(columns)
  bv <- as.integer(block_rows)
  bh <- as.integer(block_cols)
  B <- bv * bh
  nf <- as.integer(families)
  N <- r * co
  nr <- r * bv
  nc <- co * bh
  deadline <- proc.time()[[3L]] + timeout
  check_time <- function() {
    if (proc.time()[[3L]] > deadline)
      stop("Tempo limite atingido. Tente novamente ou ajuste os parâmetros.")
  }
  offsets <- expand.grid(dr = -distance:distance, dc = -distance:distance)
  offsets <- offsets[offsets$dr != 0 | offsets$dc != 0, , drop = FALSE]
  if (!diagonal_exclusion)
    offsets <- offsets[offsets$dr == 0 | offsets$dc == 0, , drop = FALSE]
  forward <- offsets[offsets$dc > 0 |
                       (offsets$dc == 0 & offsets$dr > 0), , drop = FALSE]

  block_cells <- lapply(seq_len(B), function(id) {
    i <- (id - 1L) %/% bh
    j <- (id - 1L) %% bh
    as.vector(outer(i * r + seq_len(r),
                    (j * co + seq_len(co) - 1L) * nr, "+"))
  })
  block_id <- integer(nr * nc)
  for (id in seq_len(B)) block_id[block_cells[[id]]] <- id
  # Valores 1..nf sao familias; nf+1..N marcam posicoes vazias e nunca
  # entram em conflito.
  grid <- matrix(0L, nr, nc)

  neighbours <- function(p) {
    rr <- (p - 1L) %% nr + 1L + offsets$dr
    cc <- (p - 1L) %/% nr + 1L + offsets$dc
    keep <- rr >= 1L & rr <= nr & cc >= 1L & cc <= nc
    q <- rr[keep] + (cc[keep] - 1L) * nr
    # Uma permutacao nao conflita consigo mesma dentro do proprio bloco.
    q[block_id[q] != block_id[p]]
  }
  iguais <- function(cells, value) {
    if (value > nf) 0L else sum(grid[cells] == value)
  }
  conflicts <- function() {
    pairs <- lapply(seq_len(nrow(forward)), function(k) {
      check_time()
      dr <- forward$dr[k]
      dc <- forward$dc[k]
      rr <- seq.int(max(1L, 1L - dr), min(nr, nr - dr))
      cc <- seq.int(max(1L, 1L - dc), min(nc, nc - dc))
      a <- grid[rr, cc, drop = FALSE]
      hit <- which(a == grid[rr + dr, cc + dc, drop = FALSE] & a <= nf,
                   arr.ind = TRUE)
      p <- rr[hit[, 1L]] + (cc[hit[, 2L]] - 1L) * nr
      cbind(p = p, q = p + dr + dc * nr)
    })
    do.call(rbind, pairs)
  }
  solved <- FALSE
  for (attempt in seq_len(max_restarts)) {
    check_time()
    for (id in seq_len(B)) grid[block_cells[[id]]] <- sample.int(N)
    for (sweep in seq_len(max_sweeps)) {
      bad <- conflicts()
      if (!nrow(bad)) {
        solved <- TRUE
        break
      }
      for (k in sample.int(nrow(bad))) {
        check_time()
        ends <- bad[k, ]
        if (grid[ends[1L]] != grid[ends[2L]]) next
        # Tenta qualquer uma das pontas; troca apenas dentro do proprio bloco.
        for (p in ends[sample.int(2L)]) {
          np <- neighbours(p)
          old_p <- grid[p]
          candidates <- setdiff(block_cells[[block_id[p]]], p)
          candidates <- candidates[sample.int(length(candidates),
                                               min(40L, length(candidates)))]
          changed <- FALSE
          neutral <- integer(0)
          for (q in candidates) {
            nq <- neighbours(q)
            old_q <- grid[q]
            before <- iguais(np, old_p) + iguais(nq, old_q)
            after <- iguais(np, old_q) + iguais(nq, old_p)
            if (after == before) neutral <- c(neutral, q)
            if (after < before) {
              grid[p] <- old_q
              grid[q] <- old_p
              changed <- TRUE
              break
            }
          }
          # Trocas de mesma pontuacao escapam de platos sem criar conflitos.
          if (!changed && length(neutral)) {
            q <- neutral[sample.int(length(neutral), 1L)]
            grid[p] <- grid[q]
            grid[q] <- old_p
            changed <- TRUE
          }
          if (changed) break
        }
      }
    }
    if (solved || !nrow(conflicts())) {
      solved <- TRUE
      break
    }
  }
  if (!solved)
    stop("Não foi possível encontrar um delineamento válido. Tente novamente ou aumente as dimensões dos blocos.")

  grid[grid > nf] <- NA_integer_
  list(grid = grid, r = r, co = co, bv = bv, bh = bh, B = B, nf = nf,
       nr = nr, nc = nc, distance = as.integer(distance),
       seed = if (is.null(seed)) NA_integer_ else as.integer(seed))
}

# Tabelas ----
# Rotulos mostrados no mapa. Codigos longos nao cabem na celula e, por
# definirem o tamanho do texto, apagariam todos os rotulos; nesse caso o mapa
# mostra o numero de cada familia (a posicao na lista de codigos) e a chave
# numero-codigo vai na caderneta e na planilha.
MAX_CARACTERES_MAPA <- 8L

mapa_usa_numeros <- function(codigos = NULL) {
  length(codigos) > 0L && max(nchar(codigos)) > MAX_CARACTERES_MAPA
}

rotulos_mapa <- function(x, codigos = NULL) {
  if (length(codigos) && !mapa_usa_numeros(codigos)) {
    codigos
  } else {
    as.character(seq_len(x$nf))
  }
}

# Chave entre o numero da familia e o codigo informado.
tabela_codigos <- function(codigos, cfg = config_ne()) {
  chave <- data.frame(Numero = seq_along(codigos), Codigo = codigos,
                      stringsAsFactors = FALSE)
  names(chave)[2L] <- nome_tratamento(cfg, "coluna")
  chave
}

# Mapa: uma celula da planilha por posicao do pomar.
tabela_mapa <- function(x, codigos = NULL) {
  valores <- x$grid
  if (length(codigos)) {
    valores <- matrix(codigos[x$grid], x$nr, x$nc)
  }
  mapa <- data.frame(Linha = seq_len(x$nr), valores, check.names = FALSE,
                     stringsAsFactors = FALSE)
  names(mapa)[-1L] <- paste0("C", seq_len(x$nc))
  mapa
}

# Caderneta de campo: uma linha da tabela por posicao do pomar.
tabela_caderneta <- function(x, codigos = NULL, cfg = config_ne()) {
  linha <- as.vector(row(x$grid))
  coluna <- as.vector(col(x$grid))
  bloco_linha <- (linha - 1L) %/% x$r
  bloco_coluna <- (coluna - 1L) %/% x$co
  fam <- as.vector(x$grid)
  cad <- data.frame(
    Bloco = bloco_linha * x$bh + bloco_coluna + 1L,
    Linha = linha,
    Coluna = coluna,
    Linha_no_bloco = (linha - 1L) %% x$r + 1L,
    Coluna_no_bloco = (coluna - 1L) %% x$co + 1L,
    Numero = fam,
    Familia = if (length(codigos)) codigos[fam] else fam,
    stringsAsFactors = FALSE
  )
  # Sem codigos, o numero e a propria familia: uma coluna basta.
  if (!length(codigos)) cad$Numero <- NULL
  names(cad)[names(cad) == "Familia"] <- nome_tratamento(cfg, "coluna")
  cad <- cad[order(cad$Bloco, cad$Linha, cad$Coluna), ]
  rownames(cad) <- NULL
  cad
}

# Ne do delineamento x, ja formatado: uma casa decimal no pomar por mudas e
# numero inteiro no clonal.
texto_ne <- function(x, cfg = config_ne()) {
  if (!ne_disponivel(cfg)) return("não calculado (coancestria inválida)")
  casas <- if (cfg$tipo == "pcs") 0 else 1
  format(round(tamanho_efetivo(x$nf, x$B, cfg$tipo, cfg$theta), casas),
         nsmall = casas, decimal.mark = ",", big.mark = ".")
}

formatar_theta <- function(theta) {
  format(theta, nsmall = 3, decimal.mark = ",")
}

tabela_parametros <- function(x, cfg = config_ne(), gerado_em = Sys.time()) {
  clonal <- cfg$tipo == "pcs"
  nomes <- c("Tipo de pomar", "Linhas por bloco", "Colunas por bloco",
             "Blocos na horizontal", "Blocos na vertical", "Total de blocos",
             nome_tratamento(cfg, "titulo"), "Posições vazias por bloco",
             "Total de árvores",
             "Raio de exclusão (posições, inclui diagonais)", "Código do sorteio",
             "Coancestria dentro das famílias", "Ne máximo no plantio",
             "Fórmula do Ne", "Premissas do Ne", "Gerado em")
  valores <- c(
    TIPOS_POMAR[[cfg$tipo]],
    as.character(c(x$r, x$co, x$bh, x$bv, x$B, x$nf, x$r * x$co - x$nf,
                   x$nf * x$B, x$distance, x$seed)),
    if (clonal) {
      "não se aplica"
    } else if (is.na(cfg$theta)) {
      sprintf("inválida (informada: %s; use de 0,125 a 0,5)",
              format(cfg$theta_informada, decimal.mark = ","))
    } else {
      formatar_theta(cfg$theta)
    },
    texto_ne(x, cfg),
    if (clonal) {
      "Ne = número de clones, porque os rametes de um clone são geneticamente idênticos."
    } else {
      paste("Ne = F x B / (1 + 2 x (B - 1) x coancestria), com F famílias e B blocos.",
            "Com coancestria 0,125 (meios-irmãos) equivale a 4 x F x B / (B + 3),",
            "de Vencovsky (1987).")
    },
    if (clonal) {
      paste("Clones não aparentados e não endogâmicos, com o mesmo número de",
            "rametes vivos. O Ne das sementes colhidas tende a ser menor.")
    } else {
      paste("Matrizes não aparentadas e não endogâmicas e todas as árvores vivas.",
            "O Ne das sementes colhidas tende a ser menor.")
    },
    format(gerado_em, "%d/%m/%Y %H:%M %Z")
  )
  tab <- data.frame(nomes, valores, stringsAsFactors = FALSE)
  names(tab) <- c("Parâmetro", "Valor")
  tab
}

nome_base <- function(x) {
  sprintf("pomar_%dx%d_%dx%dblocos_raio%d_sorteio%d", x$r, x$co, x$bv, x$bh,
          x$distance, x$seed)
}

# CSV com ponto e virgula e marca UTF-8, que e o que o Excel em portugues abre
# direto em colunas e com os acentos certos.
escrever_csv <- function(df, file) {
  linhas <- utils::capture.output(
    utils::write.table(df, sep = ";", dec = ",", na = "", row.names = FALSE,
                       quote = TRUE, qmethod = "double")
  )
  con <- file(file, open = "wb")
  on.exit(close(con))
  writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)
  writeBin(charToRaw(enc2utf8(paste0(paste(linhas, collapse = "\r\n"), "\r\n"))),
           con)
}

escrever_excel <- function(file, x, codigos = NULL, cfg = config_ne(),
                           gerado_em = Sys.time()) {
  wb <- createWorkbook()
  cabecalho <- createStyle(textDecoration = "bold")
  addWorksheet(wb, "Mapa")
  writeData(wb, "Mapa", tabela_mapa(x, codigos), headerStyle = cabecalho)
  # Blocos alternados em xadrez para que os limites aparecam na planilha.
  # Em planilhas muito grandes o sombreamento dobra o tempo de gravacao, e
  # durante esse tempo o app nao atende outros usuarios; por isso e omitido.
  sombra <- createStyle(fgFill = "#E3EEDC")
  sombrear <- x$nr * x$nc <= MAX_POSICOES_SOMBREADAS
  for (i in seq_len(x$bv)) for (j in seq_len(x$bh)) {
    if (sombrear && (i + j) %% 2L == 1L) {
      addStyle(wb, "Mapa", sombra,
               rows = 1L + (i - 1L) * x$r + seq_len(x$r),
               cols = 1L + (j - 1L) * x$co + seq_len(x$co),
               gridExpand = TRUE, stack = TRUE)
    }
  }
  freezePane(wb, "Mapa", firstRow = TRUE, firstCol = TRUE)
  addWorksheet(wb, "Caderneta")
  writeData(wb, "Caderneta", tabela_caderneta(x, codigos, cfg),
            headerStyle = cabecalho)
  freezePane(wb, "Caderneta", firstRow = TRUE)
  if (length(codigos)) {
    addWorksheet(wb, "Códigos")
    writeData(wb, "Códigos", tabela_codigos(codigos, cfg),
              headerStyle = cabecalho)
    freezePane(wb, "Códigos", firstRow = TRUE)
  }
  addWorksheet(wb, "Parâmetros")
  writeData(wb, "Parâmetros", tabela_parametros(x, cfg, gerado_em),
            headerStyle = cabecalho)
  setColWidths(wb, "Parâmetros", cols = 1:2, widths = c(44, 110))
  saveWorkbook(wb, file, overwrite = TRUE)
}

# Mapa ----
TEMAS <- c("Serrapilheira", "Brasil", "BrBG", "Spectral", "PiYG", "RdGy",
           "RdBu", "Classic")

paleta_tema <- function(tema) {
  verde <- c(
    "cornsilk2", "cornsilk3", "wheat", "burlywood2", "burlywood", "burlywood3",
    "burlywood4", "wheat3", "wheat4", "#488361", "chartreuse4",
    "darkolivegreen1", "darkolivegreen2", "darkolivegreen3", "darkolivegreen4",
    "darkseagreen1", "darkseagreen2", "darkseagreen3", "darkseagreen4",
    "olivedrab1", "olivedrab3", "olivedrab4", "palegreen2", "palegreen3",
    "palegreen4", "chartreuse2", "chartreuse3", "springgreen1", "springgreen3",
    "springgreen4", "green1", "green2", "green3", "green4", "darkgreen",
    "darkcyan", "yellowgreen", "lawngreen"
  )
  brasil <- c(
    "springgreen3", "springgreen4", "palegreen3", "chartreuse", "chartreuse2",
    "chartreuse3", "yellow1", "yellow2", "yellow3", "gold", "gold2", "gold3"
  )
  switch(tema,
    Serrapilheira = list(cor = verde, borda = "#F72119"),
    Brasil = list(cor = brasil, borda = "#4D4DFF"),
    Classic = list(cor = diverging_hcl(15, palette = "Blue-Red2"),
                   borda = "black"),
    list(cor = brewer.pal(11, tema), borda = "black")
  )
}

cores_familias <- function(cor, nf) {
  rampa <- grDevices::colorRamp(cor, space = "Lab")
  m <- rampa(if (nf > 1L) (seq_len(nf) - 1) / (nf - 1) else 0.5)
  grDevices::rgb(m[, 1L], m[, 2L], m[, 3L], maxColorValue = 255)
}

# Preto ou branco, o que tiver mais contraste com o fundo da celula.
texto_contraste <- function(cores) {
  m <- grDevices::col2rgb(cores) / 255
  lin <- ifelse(m <= 0.03928, m / 12.92, ((m + 0.055) / 1.055)^2.4)
  lum <- 0.2126 * lin[1L, ] + 0.7152 * lin[2L, ] + 0.0722 * lin[3L, ]
  ifelse(lum > 0.179, "black", "white")
}

# Tamanho do texto (mm) dentro de uma celula de cell_mm de lado. O controle
# "fonte" vai de 1 a 10 (5 = padrao). O texto nunca passa da largura da celula.
tamanho_texto <- function(rotulos, fonte, cell_mm) {
  proporcao <- min(0.45, 0.06 * fonte)
  largura <- max(nchar(rotulos), 1L) * 0.64
  min(proporcao * cell_mm, 0.9 * cell_mm / largura)
}

# Lado da celula (mm) no grafico da tela, a partir do tamanho em pixels.
celula_na_tela <- function(x, largura_px, altura_px, res = RES_TELA) {
  px <- min((largura_px - 50) / (x$nc + 0.3), (altura_px - 50) / (x$nr + 0.3))
  max(px, 0.5) / res * 25.4
}

# Dimensoes da imagem exportada. As celulas tem pelo menos 0,3 pol. (7,6 mm) e
# crescem o necessario para que o maior rotulo saia com cerca de 1,8 mm (5 pt);
# o lado maior fica limitado a 47 pol. para caber em PDF e PNG. A largura
# minima garante espaco para a legenda em mapas estreitos.
LARGURA_MINIMA_POL <- 5
LEGENDA_PT <- 9

dimensoes_exportacao <- function(x, rotulos = as.character(x$nf),
                                 linhas_legenda = 1L) {
  n <- max(x$nr, x$nc)
  rotulo_pol <- 1.8 * 0.64 * max(nchar(rotulos), 1L) / 0.9 / 25.4
  cel_pol <- min(max(0.3, 10 / n, rotulo_pol), 47 / n)
  largura <- max(x$nc * cel_pol + 0.9, LARGURA_MINIMA_POL)
  # Em mapas estreitos o desenho fica centralizado na pagina e a legenda
  # comeca na borda esquerda dele, nao na da pagina; sobra menos largura.
  list(cell_mm = cel_pol * 25.4,
       largura = largura,
       largura_legenda = (largura + x$nc * cel_pol) / 2 - 0.2,
       altura = x$nr * cel_pol + 1.0 + 0.17 * linhas_legenda)
}

# Junta as partes da legenda em linhas que cabem na largura disponivel.
quebrar_legenda <- function(partes, largura_pol, pt = LEGENDA_PT) {
  cabem <- max(20L, floor(largura_pol * 72 / (pt * 0.6)))
  linhas <- character(0)
  atual <- ""
  for (parte in partes) {
    junto <- if (nzchar(atual)) paste(atual, parte, sep = " | ") else parte
    if (nchar(junto) <= cabem || !nzchar(atual)) {
      atual <- junto
    } else {
      linhas <- c(linhas, atual)
      atual <- parte
    }
  }
  unlist(lapply(c(linhas, atual), strwrap, width = cabem))
}

passo_eixo <- function(n, cell_mm, eixo_pt) {
  precisa <- nchar(as.character(n)) * 0.64 * eixo_pt / 2.845 + 1.5
  passos <- c(1, 2, 5, 10, 20, 25, 50, 100, 200, 250, 500, 1000)
  passo <- passos[passos * cell_mm >= precisa][1L]
  if (is.na(passo)) passo <- 1000
  if (passo == 1) {
    seq_len(n)
  } else if (passo > n) {
    n
  } else {
    seq.int(passo, n, by = passo)
  }
}

# Partes da legenda dos mapas exportados; quebrar_legenda() monta as linhas.
legenda_delineamento <- function(x, cfg = config_ne(), codigos = NULL) {
  coancestria <- if (cfg$tipo == "psm" && !is.na(cfg$theta) &&
                     cfg$theta != THETA_MEIOS_IRMAOS) {
    sprintf(" (coancestria %s)", formatar_theta(cfg$theta))
  } else {
    ""
  }
  c(TIPOS_POMAR[[cfg$tipo]],
    sprintf("%d x %d por bloco", x$r, x$co),
    sprintf("%d blocos (%d na horizontal x %d na vertical)", x$B, x$bh, x$bv),
    sprintf("%d %s", x$nf, nome_tratamento(cfg)),
    sprintf("raio de exclusão %d", x$distance),
    sprintf("sorteio %d", x$seed),
    paste0("Ne máximo no plantio: ", texto_ne(x, cfg), coancestria),
    if (mapa_usa_numeros(codigos)) {
      "os números do mapa seguem a ordem da lista de códigos (chave na caderneta e na aba Códigos do Excel)"
    })
}

desenhar_mapa <- function(x, codigos = NULL, tema = "Serrapilheira", fonte = 5,
                          espessura = 1, cell_mm = 10, min_texto_mm = 1.4,
                          fundo = "gray95", legenda = NULL) {
  pal <- paleta_tema(tema)
  cores <- cores_familias(pal$cor, x$nf)
  rotulos <- rotulos_mapa(x, codigos)
  fam <- as.vector(x$grid)
  celulas <- data.frame(
    coluna = as.vector(col(x$grid)),
    linha = as.vector(row(x$grid)),
    preenchimento = ifelse(is.na(fam), "#FFFFFF", cores[fam]),
    texto = texto_contraste(cores)[fam],
    rotulo = rotulos[fam],
    stringsAsFactors = FALSE
  )
  pos_v <- seq.int(0L, x$nc, by = x$co) + 0.5
  pos_h <- seq.int(0L, x$nr, by = x$r) + 0.5
  bordas <- rbind(
    data.frame(x0 = pos_v, x1 = pos_v, y0 = 0.5, y1 = x$nr + 0.5),
    data.frame(x0 = 0.5, x1 = x$nc + 0.5, y0 = pos_h, y1 = pos_h)
  )
  eixo_pt <- max(6, min(10, cell_mm * 0.9))

  gg <- ggplot(celulas, aes(coluna, linha)) +
    geom_tile(aes(fill = preenchimento)) +
    scale_fill_identity()
  # Posicoes vazias ganham contorno para aparecerem tambem em fundo branco.
  if (anyNA(fam)) {
    gg <- gg + geom_tile(data = celulas[is.na(fam), , drop = FALSE],
                         fill = "white", colour = "gray70", linewidth = 0.2)
  }

  texto_mm <- tamanho_texto(rotulos, fonte, cell_mm)
  mostra_numeros <- texto_mm >= min_texto_mm
  if (mostra_numeros) {
    gg <- gg +
      geom_text(aes(label = rotulo, colour = texto),
                data = celulas[!is.na(fam), , drop = FALSE], size = texto_mm) +
      scale_colour_identity()
  }

  gg <- gg +
    geom_segment(aes(x = x0, xend = x1, y = y0, yend = y1), data = bordas,
                 inherit.aes = FALSE, colour = pal$borda,
                 linewidth = espessura, lineend = "round")

  # Etiqueta de cada bloco no canto superior esquerdo.
  if (x$B > 1L) {
    etiqueta_mm <- if (mostra_numeros) {
      0.22 * cell_mm
    } else {
      min(0.12 * min(x$r, x$co) * cell_mm, 0.2 * x$co * cell_mm)
    }
    if (etiqueta_mm >= 0.8 * min_texto_mm) {
      blocos <- expand.grid(j = seq_len(x$bh), i = seq_len(x$bv))
      blocos$rotulo <- paste0("B", (blocos$i - 1L) * x$bh + blocos$j)
      blocos$x0 <- (blocos$j - 1L) * x$co + 0.5
      blocos$y0 <- (blocos$i - 1L) * x$r + 0.5
      blocos$w <- (0.7 + 0.64 * (nchar(blocos$rotulo) - 1L) + 0.5) *
        etiqueta_mm / cell_mm
      blocos$h <- 1.3 * etiqueta_mm / cell_mm
      gg <- gg +
        geom_rect(aes(xmin = x0, xmax = x0 + w, ymin = y0, ymax = y0 + h),
                  data = blocos, inherit.aes = FALSE, fill = "white",
                  colour = pal$borda, linewidth = 0.25) +
        geom_text(aes(x = x0 + w / 2, y = y0 + h / 2, label = rotulo),
                  data = blocos, inherit.aes = FALSE, size = etiqueta_mm,
                  fontface = "bold", colour = "black")
    }
  }

  gg +
    scale_x_continuous(position = "top", expand = expansion(add = 0.15),
                       breaks = passo_eixo(x$nc, cell_mm, eixo_pt)) +
    scale_y_reverse(expand = expansion(add = 0.15),
                    breaks = passo_eixo(x$nr, cell_mm, eixo_pt)) +
    coord_fixed(clip = "off") +
    labs(x = NULL, y = NULL,
         caption = if (length(legenda)) paste(legenda, collapse = "\n")) +
    theme(
      axis.text = element_text(size = eixo_pt, colour = "gray30"),
      axis.ticks = element_blank(),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      panel.background = element_rect(fill = fundo, colour = fundo),
      plot.background = element_rect(fill = fundo, colour = fundo),
      plot.caption = element_text(size = LEGENDA_PT, hjust = 0,
                                  lineheight = 1.1, colour = "gray30"),
      plot.caption.position = "plot",
      plot.margin = margin(6, 8, 6, 6)
    )
}

ler_codigos <- function(texto) {
  if (is.null(texto)) return(character(0))
  v <- trimws(unlist(strsplit(texto, "[\r\n\t;]+")))
  v[nzchar(v)]
}


# ui.R ----
ajuda <- function(...) tags$p(..., class = "parameter-help")
rotulo_campo <- function(texto) h5(texto, class = "shadowed-title")

ui <- fluidPage(
  title = "Delineamentos para Pomares",
  lang = "pt-BR",
  theme = shinytheme("superhero"),
  useShinyFeedback(),
  use_hover(popback = FALSE),

  tags$head(tags$style(HTML("
    .irs--shiny .irs-bar, .irs--shiny .irs-from, .irs--shiny .irs-to,
    .irs--shiny .irs-single { background: #F72119; border-color: #F72119; }
    h1.title {
      font-size: 32px;
      margin: 10px 0 4px;
      text-shadow: 2px 2px 4px rgba(77, 77, 255, 0.2);
    }
    .subtitle {
      text-shadow: 2px 2px 4px rgba(77, 77, 255, 0.2);
      font-size: 27px;
      margin-top: 12px;
    }
    .shadowed-title { font-size: 16px; margin: 0; }
    .parameter-help {
      color: #d9e2ec;
      font-size: 13px;
      line-height: 1.4;
      margin: -5px 0 14px;
    }
    .generate-button {
      width: 100%;
      height: 56px;
      border: none;
      border-radius: 10px;
      background-color: #F72119;
      color: #fff;
      font-size: 20px;
      font-weight: bold;
      box-shadow: 0 2px 4px rgba(0, 0, 0, 0.4);
      margin: 4px 0 16px;
    }
    .generate-button:hover, .generate-button:focus {
      background-color: #d81a13;
      color: #fff;
    }
    .generate-button .fa-play { margin-right: 10px; }
    details.advanced { margin-bottom: 16px; }
    details.advanced > summary {
      cursor: pointer;
      font-size: 16px;
      margin-bottom: 12px;
    }
    .download-button-image, .download-button-table {
      min-width: 150px;
      padding: 0 12px;
      height: 40px;
      border-radius: 5px;
      box-shadow: 0 2px 4px rgba(0, 0, 0, 0.1);
      margin: 2px 12px 10px 0;
      font-size: 16px;
      color: #fff;
    }
    .download-button-image { background-color: #4D4DFF; }
    .download-button-table { background-color: #DB3EB1; }
    .half-hr { height: 1px; }
    input[type='radio'] {
      appearance: none;
      -webkit-appearance: none;
      border: 1px solid #d9e2ec;
      border-radius: 20%;
      width: 15px;
      height: 15px;
      margin-top: 4.5px;
      transform: scale(1.5);
    }
    input[type='radio']:checked { background-color: #F72119; }
    input[type='radio']:focus-visible { outline: 2px solid #fff; outline-offset: 2px; }
    .summary-chips {
      display: flex;
      flex-wrap: wrap;
      gap: 8px;
      justify-content: center;
      margin: 6px 0 10px;
    }
    .chip {
      background: rgba(255, 255, 255, 0.1);
      border-radius: 6px;
      padding: 4px 10px;
      font-size: 14px;
      text-align: left;
    }
    .chip b { font-size: 17px; }
    .chip-ne-baixo { background: #8a5a00; }
    .chip-ne-medio { background: #2f6f4f; }
    .chip-ne-alto { background: #1f7a3d; }
    .chip-ne-indisponivel { background: transparent; border: 1px dashed #d9e2ec; }
    .aviso {
      border-radius: 6px;
      padding: 8px 12px;
      margin: 0 0 10px;
      font-size: 14px;
      line-height: 1.4;
      text-align: left;
      color: #fff;
    }
    .aviso-pendente { background: #8a5a00; }
    .aviso-erro { background: #9c1c14; }
    .plot-note { color: #d9e2ec; font-size: 13px; margin-top: 8px; }
    #myPlot {
      max-width: 100%;
      overflow: auto;
      height: clamp(420px, calc(100vh - 115px), 760px) !important;
    }
    #myPlot img { display: block; max-width: none; }
    @media (max-width: 767px) {
      #myPlot { height: 95vw !important; }
    }
    details.about { max-width: 920px; margin: 28px auto 0; }
    details.about > summary { cursor: pointer; font-size: 18px; }
    details.about h3 { font-size: 18px; margin: 18px 0 8px; }
    details.about li, details.about p {
      color: #d9e2ec;
      font-size: 14px;
      line-height: 1.5;
    }
    .developer-credit {
      color: #d9e2ec;
      font-size: 14px;
      margin-top: 28px;
      padding: 16px 0;
      border-top: 1px solid rgba(255, 255, 255, 0.2);
      text-align: center;
    }
  "))),

  fluidRow(column(12, h1("Delineamentos para Pomares", class = "title"))),
  fluidRow(
    column(
      3,
      h2("Parâmetros", class = "subtitle"),
      fluidRow(
        column(6, numericInput("r", rotulo_campo("Linhas por bloco"), min = 4,
                               max = 200, step = 1, value = 5)),
        column(6, numericInput("c", rotulo_campo("Colunas por bloco"), min = 4,
                               max = 200, step = 1, value = 5))
      ),
      ajuda("Posições de plantio em cada bloco (4 a 200 em cada sentido)."),
      fluidRow(
        column(6, numericInput("bh", rotulo_campo("Blocos na horizontal"), min = 1,
                               max = 20, step = 1, value = 2)),
        column(6, numericInput("bv", rotulo_campo("Blocos na vertical"), min = 1,
                               max = 20, step = 1, value = 2))
      ),
      ajuda("Quantos blocos lado a lado e quantos empilhados (1 a 20 cada). ",
            "Exemplo: 3 e 2 formam 6 blocos."),
      radioButtons(
        inputId = "par",
        label = rotulo_campo("Raio de exclusão (posições)"),
        choiceValues = c("1", "2"), selected = "2",
        choiceNames = list(
          tags$span(style = "font-size: 16px;margin-left:7px;", "1"),
          tags$span(style = "font-size: 16px;margin-left:7px;", "2")
        )
      ),
      ajuda("A mesma família (ou o mesmo clone) não se repete dentro desse raio, ",
            "em qualquer direção, inclusive na diagonal. Com raio 2, a repetição ",
            "mais próxima fica a 3 posições; com raio 1, a 2."),
      hover_action_button("simulate", "Gerar delineamento",
                          class = "generate-button",
                          icon = shiny::icon("play"),
                          button_animation = "shrink",
                          icon_animation = "grow"),
      radioButtons(
        inputId = "tipo",
        label = rotulo_campo("Tipo de pomar"),
        choiceValues = names(TIPOS_POMAR), selected = "psm",
        choiceNames = lapply(unname(TIPOS_POMAR), function(nome) {
          tags$span(style = "font-size: 16px;margin-left:7px;", nome)
        })
      ),
      ajuda("Define o cálculo do Ne e se as tabelas falam em famílias ou clones. ",
            "Vale na hora, sem novo sorteio."),
      tags$details(
        class = "advanced",
        tags$summary("Opções avançadas"),
        numericInput("fam", rotulo_campo("Número de famílias ou clones (opcional)"),
                     value = NULL, min = 2, step = 1),
        ajuda("Em branco, usa linhas × colunas. Se for menor, as posições que ",
              "sobram em cada bloco ficam vazias no mapa."),
        textAreaInput("codes", rotulo_campo("Códigos das famílias ou clones (opcional)"),
                      rows = 4, resize = "vertical",
                      placeholder = "Um código por linha"),
        ajuda("Cole a lista de matrizes ou clones para que o mapa e as tabelas ",
              "usem os códigos no lugar dos números. Códigos com mais de 8 ",
              "caracteres não cabem no mapa: nele aparece o número de cada ",
              "família ou clone, e a chave vai nas tabelas."),
        numericInput("seed", rotulo_campo("Código do sorteio (opcional)"),
                     value = NULL, min = 1, step = 1),
        ajuda("Cada delineamento recebe um código, mostrado acima do mapa. ",
              "Digite aqui o código de um sorteio anterior, com os mesmos ",
              "parâmetros, para obter de novo o mesmo delineamento. Em branco, ",
              "o app faz um sorteio novo."),
        conditionalPanel(
          condition = "input.tipo == 'psm'",
          numericInput("theta", rotulo_campo("Coancestria dentro das famílias"),
                       value = THETA_MEIOS_IRMAOS, min = THETA_MEIOS_IRMAOS,
                       max = THETA_MAX, step = 0.005),
          ajuda("Entra só no cálculo do Ne. 0,125 corresponde a meios-irmãos; ",
                "se houver estimativa da espécie com marcadores, use-a (de ",
                "0,125 a 0,5). Valores maiores reduzem o Ne. Em branco, usa 0,125.")
        )
      )
    ),
    column(
      6, align = "center",
      uiOutput("resumo"),
      uiOutput("aviso_mapa"),
      withSpinner(
        plotOutput("myPlot", height = "650px"),
        type = 2,
        color = "#F72119",
        color.background = "#4D4DFF",
        size = 2
      ),
      uiOutput("nota"),
      uiOutput("nota_ne")
    ),
    column(
      3,
      h2("Imagem", class = "subtitle"),
      sliderInput("font", rotulo_campo("Tamanho da fonte"), min = 1, max = 10,
                  step = 0.25, value = 5),
      ajuda("Tamanho dos números em relação à célula."),
      sliderInput("thickness", rotulo_campo("Espessura da borda"), min = 0.5,
                  max = 3, step = 0.25, value = 1),
      ajuda("Espessura das linhas que delimitam os blocos."),
      selectInput("color", rotulo_campo("Tema"), choices = TEMAS),
      ajuda("Paleta de cores das células e das bordas."),
      sliderInput("zoom", rotulo_campo("Zoom do mapa na tela"), min = 1, max = 4,
                  step = 0.5, value = 1),
      ajuda("Amplia o mapa na tela; use as barras de rolagem para percorrer. ",
            "Não muda os arquivos baixados."),
      hr(class = "half-hr"),
      h2("Baixar", class = "subtitle"),
      conditionalPanel(
        condition = "output.temDelineamento",
        uiOutput("aviso_baixar"),
        hover_download_button("saveButton", "Imagem PDF",
                              class = "download-button-image",
                              button_animation = "shrink"),
        hover_download_button("download2", "Imagem PNG",
                              class = "download-button-image",
                              button_animation = "shrink"),
        br(),
        hover_download_button("download", "Tabela Excel",
                              class = "download-button-table",
                              button_animation = "shrink"),
        br(),
        hover_download_button("download3", "Mapa CSV",
                              class = "download-button-table",
                              button_animation = "shrink"),
        hover_download_button("download4", "Caderneta CSV",
                              class = "download-button-table",
                              button_animation = "shrink"),
        ajuda(style = "margin-top: 6px;",
              "O Excel traz o mapa, a caderneta de campo e os parâmetros. ",
              "Os CSV usam ponto e vírgula.")
      ),
      conditionalPanel(
        condition = "!output.temDelineamento",
        ajuda(style = "margin-top: 6px;",
              "Gere um delineamento válido para liberar os downloads.")
      )
    )
  ),
  tags$details(
    class = "about",
    tags$summary("Sobre este app: método, premissas e limites"),
    h3("Como o sorteio é feito"),
    tags$ul(
      tags$li("Cada bloco recebe uma árvore de cada família (ou clone), em ",
              "posição sorteada. É um delineamento em blocos completos com uma ",
              "planta por parcela."),
      tags$li("Duas árvores da mesma família nunca ficam dentro do raio de ",
              "exclusão escolhido (1 ou 2 posições), em qualquer direção, ",
              "inclusive na diagonal e entre blocos vizinhos. Com raio 2, a ",
              "repetição mais próxima fica a 3 posições."),
      tags$li("Se houver menos famílias do que posições no bloco, as posições ",
              "que sobram ficam vazias."),
      tags$li("O código do sorteio, com os mesmos parâmetros, reproduz ",
              "exatamente o mesmo delineamento.")
    ),
    h3("Como o Ne é calculado"),
    tags$ul(
      tags$li(HTML(paste(
        "Pomar por mudas: Ne = F·B / (1 + 2·(B&minus;1)·&theta;), com F famílias,",
        "B blocos e coancestria &theta; dentro das famílias. Com &theta; = 0,125",
        "(meios-irmãos) é a fórmula de Vencovsky (1987) com controle gamético",
        "feminino."
      ))),
      tags$li("Pomar clonal: Ne = número de clones, porque os rametes de um ",
              "clone são geneticamente idênticos."),
      tags$li("O valor é um máximo no plantio. Supõe matrizes ou clones não ",
              "aparentados e não endogâmicos, todas as árvores vivas e o mesmo ",
              "número de árvores por família ou clone. Mortalidade, desbaste e ",
              "parentesco entre matrizes reduzem o Ne."),
      tags$li("Não é o Ne das sementes colhidas, que depende também das ",
              "diferenças de florescimento e de produção entre as árvores e do ",
              "pólen vindo de fora do pomar (Lindgren e Mullin, 1998)."),
      tags$li("As faixas de 75 e 150 vêm de Vencovsky (1987), que analisa um ",
              "loco por vez. Ne = 75 dá boa margem de segurança contra a perda ",
              "de um alelo com frequência de 5%. Para um alelo a 1%, seriam ",
              "necessários Ne de 150 ou mesmo 250, conforme a segurança ",
              "desejada.")
    ),
    h3("O que o app não faz"),
    tags$ul(
      tags$li("Não considera parentesco entre famílias diferentes nem ",
              "procedências."),
      tags$li(HTML(paste(
        "Não equilibra as vizinhanças entre famílias. Para pomares com clones",
        "aparentados ou de gerações avançadas existem métodos próprios, como o",
        "MI (Lstib&#367;rek e El-Kassaby, 2010) e o ONA (Chaloupková et al., 2016)."
      ))),
      tags$li("Só trabalha com blocos retangulares e iguais, com uma planta ",
              "por parcela."),
      tags$li("Não avalia o local. Isolamento contra pólen externo, ",
              "espaçamento, relevo e manejo ficam por conta de quem planeja o ",
              "pomar.")
    ),
    h3("Referências"),
    tags$p(HTML(paste(
      "Chaloupková, K.; Stejskal, J.; El-Kassaby, Y. A.; Lstib&#367;rek, M. (2016).",
      "Optimum neighborhood seed orchard design. Tree Genetics &amp; Genomes,",
      "12(6), 105."
    ))),
    tags$p("Lindgren, D.; Mullin, T. J. (1998). Relatedness and status number ",
           "in seed orchard crops. Canadian Journal of Forest Research, 28(2), ",
           "276-283."),
    tags$p(HTML(paste(
      "Lstib&#367;rek, M.; El-Kassaby, Y. A. (2010). Minimum-inbreeding seed",
      "orchard design. Forest Science, 56(6), 603-608."
    ))),
    tags$p("Vencovsky, R. (1987). Tamanho efetivo populacional na coleta e ",
           "preservação de germoplasmas de espécies alógamas. IPEF, n. 35, ",
           "p. 79-84.")
  ),
  tags$footer(
    "Desenvolvido por Rafael Kuster de Oliveira e Antonio R. Higa.",
    tags$br(),
    paste0("Versão ", VERSAO_APP, " · "),
    tags$a("Código-fonte e como citar", href = URL_CODIGO, target = "_blank",
           rel = "noopener"),
    " · Licença MIT",
    class = "developer-credit"
  )
)

# server.R ----
server <- function(input, output, session) {
  lapply(c("r", "c"), function(id) {
    observeEvent(input[[id]], {
      feedbackWarning(id, show = !inteiro_entre(input[[id]], 4, 200),
                      text = "Inteiro entre 4 e 200.")
    }, ignoreNULL = FALSE)
  })
  lapply(c("bh", "bv"), function(id) {
    observeEvent(input[[id]], {
      feedbackWarning(id, show = !inteiro_entre(input[[id]], 1, 20),
                      text = "Inteiro entre 1 e 20.")
    }, ignoreNULL = FALSE)
  })

  observeEvent(input$theta, {
    informada <- length(input$theta) == 1L && !is.na(input$theta)
    feedbackWarning("theta", show = informada && !theta_valida(input$theta),
                    text = "Use um valor de 0,125 a 0,5. Enquanto o valor for inválido, o Ne não é calculado.")
  }, ignoreNULL = FALSE)

  # Tipo de pomar e coancestria so mudam o Ne e os nomes; valem na hora, sem
  # novo sorteio.
  cfg_ne <- reactive(config_ne(input$tipo, input$theta))

  # Ultimo delineamento valido. Ele continua em exibicao quando uma nova
  # tentativa falha, para que nao se perca um sorteio cujo codigo nao foi
  # anotado; "erro" guarda a mensagem da tentativa que falhou.
  delineamento <- reactiveVal(NULL)
  erro <- reactiveVal(NULL)

  # Entradas que definem o sorteio, em forma comparavel.
  entradas_atuais <- reactive({
    numero <- function(v) {
      if (is.null(v) || length(v) != 1L || is.na(v)) NA_real_ else as.numeric(v)
    }
    list(r = numero(input$r), co = numero(input$c), bh = numero(input$bh),
         bv = numero(input$bv), raio = as.character(input$par),
         familias = numero(input$fam), codigos = ler_codigos(input$codes),
         semente = numero(input$seed))
  })

  # A mensagem de erro vale ate o usuario mexer nas entradas.
  observeEvent(entradas_atuais(), erro(NULL), ignoreInit = TRUE)

  # TRUE quando as entradas ja nao sao as do delineamento em exibicao.
  pendente <- reactive({
    d <- delineamento()
    if (is.null(d)) return(FALSE)
    agora <- entradas_atuais()
    # Digitar o codigo do proprio sorteio em exibicao nao e uma alteracao.
    if (is.na(d$entradas$semente) &&
        identical(agora$semente, as.numeric(d$x$seed))) {
      agora$semente <- NA_real_
    }
    !identical(agora, d$entradas)
  })

  # Confere as entradas e devolve os argumentos de higa() ou lanca um erro
  # com a mensagem para o usuario.
  ler_parametros <- function() {
    if (!inteiro_entre(input$r, 4, 200) || !inteiro_entre(input$c, 4, 200))
      stop("Linhas e colunas por bloco devem ser inteiros entre 4 e 200.")
    if (!inteiro_entre(input$bh, 1, 20) || !inteiro_entre(input$bv, 1, 20))
      stop("Blocos na horizontal e na vertical devem ser inteiros entre 1 e 20.")
    posicoes <- input$r * input$c
    codigos <- ler_codigos(input$codes)
    familias <- input$fam
    sem_familias <- is.null(familias) || length(familias) != 1L || is.na(familias)
    if (length(codigos)) {
      repetidos <- unique(codigos[duplicated(codigos)])
      if (length(repetidos))
        stop("Há códigos repetidos: ",
             paste(utils::head(repetidos, 5), collapse = ", "), ".")
      if (sem_familias) {
        familias <- length(codigos)
      } else if (familias != length(codigos)) {
        stop(sprintf("O número de famílias ou clones (%s) é diferente da quantidade de códigos (%d).",
                     format(familias), length(codigos)))
      }
    } else if (sem_familias) {
      familias <- posicoes
    }
    if (!inteiro_entre(familias, 2, posicoes))
      stop(sprintf("O número de famílias ou clones deve ser um inteiro entre 2 e %d (linhas × colunas do bloco).",
                   as.integer(posicoes)))
    semente <- input$seed
    if (is.null(semente) || length(semente) != 1L || is.na(semente)) {
      # Semente aleatoria tirada do relogio, para nao depender das anteriores.
      # Na interface ela aparece como "codigo do sorteio", para nao ser
      # confundida com sementes de arvores.
      semente <- as.integer((as.numeric(Sys.time()) * 1000 + Sys.getpid()) %%
                              999999) + 1L
    } else if (!inteiro_entre(semente, 1, .Machine$integer.max)) {
      stop("O código do sorteio deve ser um inteiro positivo.")
    }
    list(args = list(rows = input$r, columns = input$c, block_rows = input$bv,
                     block_cols = input$bh, families = familias,
                     distance = as.numeric(input$par),
                     diagonal_exclusion = TRUE, seed = semente),
         codigos = if (length(codigos)) codigos else NULL)
  }

  # So o botao gera um novo delineamento; estilo e downloads reaproveitam o
  # mesmo resultado. Gera uma vez tambem na abertura do app.
  observeEvent(input$simulate, {
    resultado <- tryCatch({
      p <- ler_parametros()
      x <- withProgress(message = "Gerando delineamento...", value = 0.5,
                        do.call(higa, p$args))
      list(x = x, codigos = p$codigos, gerado_em = Sys.time(),
           entradas = entradas_atuais())
    }, error = function(e) e)
    if (inherits(resultado, "error")) {
      message("Falha ao gerar delineamento: ", conditionMessage(resultado))
      erro(conditionMessage(resultado))
    } else {
      erro(NULL)
      delineamento(resultado)
    }
  }, ignoreNULL = FALSE)

  output$temDelineamento <- reactive(!is.null(delineamento()))
  outputOptions(output, "temDelineamento", suspendWhenHidden = FALSE)

  output$resumo <- renderUI({
    d <- delineamento()
    if (is.null(d)) return(NULL)
    x <- d$x
    cfg <- cfg_ne()
    chip <- function(valor, texto, classe = NULL, dica = NULL) {
      div(class = paste("chip", classe), title = dica, tags$b(valor), " ", texto)
    }
    chip_ne <- if (ne_disponivel(cfg)) {
      ne <- tamanho_efetivo(x$nf, x$B, cfg$tipo, cfg$theta)
      classe <- if (ne >= 150) {
        "chip-ne-alto"
      } else if (ne >= 75) {
        "chip-ne-medio"
      } else {
        "chip-ne-baixo"
      }
      chip(paste("Ne máximo", texto_ne(x, cfg)), faixa_ne(ne), classe,
           dica = "Ne máximo no plantio. As premissas estão abaixo do mapa.")
    } else {
      chip("Ne não calculado", "coancestria inválida", "chip-ne-indisponivel",
           dica = paste("Corrija a coancestria em Opções avançadas ou deixe o",
                        "campo em branco para usar 0,125."))
    }
    div(
      class = "summary-chips",
      chip(format(x$nf, big.mark = ".", decimal.mark = ","),
           nome_tratamento(cfg)),
      chip(x$B, sprintf("blocos (%d × %d)", x$bh, x$bv)),
      chip(format(x$nf * x$B, big.mark = ".", decimal.mark = ","), "árvores"),
      chip_ne,
      chip(paste("Sorteio nº", x$seed), "", dica = paste(
        "Código deste sorteio. Digite-o em Opções avançadas, com os mesmos",
        "parâmetros, para gerar de novo o mesmo delineamento."
      ))
    )
  })

  # Aviso de que o mapa e os arquivos nao refletem as entradas atuais: ou a
  # ultima tentativa falhou, ou ha alteracoes ainda nao aplicadas.
  aviso <- reactive({
    d <- delineamento()
    if (is.null(d)) return(NULL)
    sorteio <- d$x$seed
    if (!is.null(erro())) {
      return(list(classe = "aviso-erro", texto = paste0(
        "Não foi possível gerar um novo delineamento: ", erro(),
        " O mapa e os arquivos continuam sendo os do último delineamento ",
        "válido, sorteio nº ", sorteio, "."
      )))
    }
    if (!pendente()) return(NULL)
    agora <- entradas_atuais()
    antes <- d$entradas
    estrutura <- c("r", "co", "bh", "bv", "raio")
    familias_agora <- if (!is.na(agora$familias)) {
      agora$familias
    } else if (length(agora$codigos)) {
      length(agora$codigos)
    } else {
      agora$r * agora$co
    }
    mesma_estrutura <- identical(agora[estrutura], antes[estrutura]) &&
      isTRUE(familias_agora == d$x$nf)
    list(classe = "aviso-pendente", texto = paste0(
      "Há alterações ainda não aplicadas. O mapa e os arquivos são do sorteio nº ",
      sorteio, ", gerado antes delas. Clique em Gerar delineamento para aplicar.",
      if (mesma_estrutura && !identical(agora$semente, as.numeric(sorteio))) {
        paste0(" Para aplicar mantendo este mesmo sorteio, informe antes o código ",
               sorteio, " em Opções avançadas.")
      }
    ))
  })
  caixa_aviso <- function() {
    a <- aviso()
    if (is.null(a)) return(NULL)
    div(class = paste("aviso", a$classe), role = "alert", a$texto)
  }
  output$aviso_mapa <- renderUI(caixa_aviso())
  output$aviso_baixar <- renderUI(caixa_aviso())

  # Tamanho do grafico na tela em pixels: a area visivel vezes o zoom, com a
  # imagem limitada a cerca de 16 megapixels.
  tamanho_tela <- reactive({
    largura <- session$clientData$output_myPlot_width
    altura <- session$clientData$output_myPlot_height
    req(largura, altura)
    zoom <- if (is.null(input$zoom)) 1 else input$zoom
    razao <- session$clientData$pixelratio
    if (is.null(razao)) razao <- 1
    zoom <- min(zoom, max(1, sqrt(16e6 / (largura * altura * razao^2))))
    list(largura = largura * zoom, altura = altura * zoom)
  })

  celula_tela <- reactive({
    d <- delineamento()
    req(d)
    tela <- tamanho_tela()
    celula_na_tela(d$x, tela$largura, tela$altura)
  })

  output$myPlot <- renderPlot({
    d <- delineamento()
    validate(need(
      !is.null(d),
      if (is.null(erro())) "Clique em Gerar delineamento." else erro()
    ))
    desenhar_mapa(d$x, d$codigos, tema = input$color, fonte = input$font,
                  espessura = input$thickness, cell_mm = celula_tela(),
                  min_texto_mm = MIN_TEXTO_TELA_MM)
  }, width = function() tamanho_tela()$largura,
  height = function() tamanho_tela()$altura, res = RES_TELA, bg = "#F2F2F2")

  output$nota <- renderUI({
    d <- delineamento()
    if (is.null(d)) return(NULL)
    texto_mm <- tamanho_texto(rotulos_mapa(d$x, d$codigos), input$font,
                              celula_tela())
    tagList(
      if (mapa_usa_numeros(d$codigos)) {
        tags$p(class = "plot-note", sprintf(paste(
          "Há códigos com mais de %d caracteres, que não cabem nas células.",
          "O mapa mostra o número de cada família ou clone, na ordem da lista",
          "de códigos. A chave está na caderneta e na aba Códigos do Excel."
        ), MAX_CARACTERES_MAPA))
      },
      if (texto_mm < MIN_TEXTO_TELA_MM) {
        tags$p(class = "plot-note",
               "Neste tamanho os rótulos não cabem na tela. Aumente o zoom do ",
               "mapa ou use o PDF, o PNG ou as tabelas.")
      }
    )
  })

  output$nota_ne <- renderUI({
    if (is.null(delineamento())) return(NULL)
    cfg <- cfg_ne()
    referencia <- paste(
      "Referências de Vencovsky (1987), por loco: Ne = 75 dá boa margem de",
      "segurança contra a perda de um alelo com frequência de 5%; para um",
      "alelo a 1%, seriam necessários Ne de 150 ou mesmo 250."
    )
    texto <- if (!ne_disponivel(cfg)) {
      paste("O Ne não foi calculado porque a coancestria informada está fora da",
            "faixa de 0,125 a 0,5. Corrija o valor em Opções avançadas ou deixe",
            "o campo em branco para usar 0,125.")
    } else if (cfg$tipo == "pcs") {
      paste("Ne máximo no plantio = número de clones, porque os rametes de um",
            "clone são geneticamente idênticos. Supõe clones não aparentados,",
            "com o mesmo número de rametes vivos; o Ne das sementes colhidas",
            "tende a ser menor.")
    } else {
      sprintf(paste("Ne máximo no plantio = F·B / (1 + 2·(B&minus;1)·&theta;), para F",
                    "famílias com uma planta por bloco em B blocos e coancestria",
                    "&theta; = %s dentro das famílias%s. Supõe matrizes não",
                    "aparentadas e todas as árvores vivas; o Ne das sementes",
                    "colhidas tende a ser menor."),
              formatar_theta(cfg$theta),
              if (cfg$theta == THETA_MEIOS_IRMAOS) {
                " (meios-irmãos; é a fórmula de Vencovsky, 1987)"
              } else {
                ""
              })
    }
    tags$p(class = "plot-note", HTML(paste(texto, referencia)))
  })

  salvar_imagem <- function(file, tipo) {
    d <- delineamento()
    req(d)
    cfg <- cfg_ne()
    rotulos <- rotulos_mapa(d$x, d$codigos)
    dims <- dimensoes_exportacao(d$x, rotulos)
    legenda <- quebrar_legenda(legenda_delineamento(d$x, cfg, d$codigos),
                               dims$largura_legenda)
    dims <- dimensoes_exportacao(d$x, rotulos, length(legenda))
    dpi <- min(300, floor(5000 / max(dims$largura, dims$altura)))
    min_texto <- if (tipo == "png") max(0.35, 4 / dpi * 25.4) else 0.35
    grafico <- desenhar_mapa(d$x, d$codigos, tema = input$color,
                             fonte = input$font, espessura = input$thickness,
                             cell_mm = dims$cell_mm, min_texto_mm = min_texto,
                             fundo = "white", legenda = legenda)
    if (tipo == "png") {
      ggsave(file, plot = grafico, device = "png", width = dims$largura,
             height = dims$altura, units = "in", dpi = dpi, bg = "white",
             limitsize = FALSE)
    } else {
      # cairo_pdf aceita qualquer caractere nos codigos das familias.
      dispositivo <- if (isTRUE(capabilities("cairo"))) grDevices::cairo_pdf else "pdf"
      ggsave(file, plot = grafico, device = dispositivo, width = dims$largura,
             height = dims$altura, units = "in", bg = "white",
             limitsize = FALSE)
    }
  }

  nome_arquivo <- function(sufixo) {
    function() {
      d <- delineamento()
      req(d)
      paste0(nome_base(d$x), sufixo)
    }
  }

  output$saveButton <- downloadHandler(
    filename = nome_arquivo(".pdf"),
    content = function(file) salvar_imagem(file, "pdf")
  )

  output$download2 <- downloadHandler(
    filename = nome_arquivo(".png"),
    content = function(file) salvar_imagem(file, "png")
  )

  output$download <- downloadHandler(
    filename = nome_arquivo(".xlsx"),
    content = function(file) {
      d <- delineamento()
      req(d)
      escrever_excel(file, d$x, d$codigos, cfg_ne(), d$gerado_em)
    }
  )

  output$download3 <- downloadHandler(
    filename = nome_arquivo("_mapa.csv"),
    content = function(file) {
      d <- delineamento()
      req(d)
      escrever_csv(tabela_mapa(d$x, d$codigos), file)
    }
  )

  output$download4 <- downloadHandler(
    filename = nome_arquivo("_caderneta.csv"),
    content = function(file) {
      d <- delineamento()
      req(d)
      escrever_csv(tabela_caderneta(d$x, d$codigos, cfg_ne()), file)
    }
  )
}


# Run the app ----
shinyApp(ui = ui, server = server)
