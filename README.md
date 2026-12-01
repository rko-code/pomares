# Delineamentos para Pomares

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.24733301.svg)](https://doi.org/10.5281/zenodo.24733301)

Aplicativo Shiny que sorteia o delineamento de plantio de pomares de sementes florestais e gera o mapa, a caderneta de campo e uma estimativa do tamanho efetivo (Ne).

**App online:** <https://rko-pomares.share.connect.posit.cloud>

**Código-fonte:** <https://github.com/rko-code/pomares>

## O que o app faz

- Sorteia um delineamento em blocos completos, com uma árvore de cada família (ou clone) por bloco.
- Mantém árvores da mesma família fora de um raio de exclusão de 1 ou 2 posições, em qualquer direção, inclusive na diagonal e entre blocos vizinhos. Com raio 2, a repetição mais próxima fica a 3 posições.
- Aceita qualquer arranjo retangular de blocos (por exemplo, 3 × 2 = 6 blocos).
- Aceita menos famílias do que posições no bloco; as posições que sobram ficam vazias.
- Usa os códigos das matrizes ou dos clones no mapa e nas tabelas, se forem informados.
- Mostra o Ne máximo no plantio, para pomar por mudas (PSM) ou clonal (PCS).
- Reproduz o mesmo delineamento a partir do código do sorteio.

## Como usar

1. Informe linhas e colunas por bloco e quantos blocos há na horizontal e na vertical.
2. Escolha o raio de exclusão e clique em **Gerar delineamento**.
3. Escolha o tipo de pomar. Isso muda o cálculo do Ne e os nomes nas tabelas, sem novo sorteio.
4. Em **Opções avançadas**, informe se quiser: número de famílias ou clones, códigos, código de um sorteio anterior e coancestria dentro das famílias.
5. Baixe o mapa (PDF ou PNG) e as tabelas (Excel ou CSV).

O mapa e os arquivos sempre correspondem ao último delineamento gerado, identificado pelo código do sorteio. Se você alterar os parâmetros ou os códigos sem gerar de novo, ou se uma tentativa falhar, o app avisa ao lado dos botões de download e mantém o último delineamento válido.

## Arquivos gerados

| Arquivo | Conteúdo |
|---|---|
| Imagem PDF e PNG | Mapa com numeração de linhas e colunas, etiqueta de cada bloco e os parâmetros no rodapé |
| Tabela Excel | Abas com o mapa, a caderneta de campo, a chave dos códigos (se informados) e os parâmetros |
| Mapa CSV | Uma célula por posição do pomar |
| Caderneta CSV | Uma linha por posição: bloco, linha, coluna, posição no bloco e família ou clone; com códigos, também o número de cada um |

Os CSV usam ponto e vírgula como separador e codificação UTF-8, para abrir direto no Excel em português.

Códigos com mais de 8 caracteres não cabem nas células do mapa. Nesse caso o mapa mostra o número de cada família ou clone (a posição na lista de códigos), e a chave número-código vai na caderneta e na aba Códigos do Excel.

## Método

### Sorteio

Cada bloco começa com uma permutação aleatória das famílias. Em seguida, o algoritmo troca árvores de lugar dentro do próprio bloco até não restar nenhum par da mesma família dentro do raio de exclusão. Os blocos são numerados da esquerda para a direita e de cima para baixo.

Cada bloco pode ter de 4 a 200 linhas e de 4 a 200 colunas, e o pomar, de 1 a 20 blocos em cada sentido, até o limite de 100.000 posições por delineamento.

### Tamanho efetivo (Ne)

- **Pomar por mudas (PSM):** `Ne = F·B / (1 + 2·(B − 1)·θ)`, com F famílias, B blocos e coancestria θ dentro das famílias. Com θ = 0,125 (meios-irmãos), a expressão equivale a `4·F·B / (B + 3)`, a fórmula de Vencovsky (1987) com controle gamético feminino.
- **Pomar clonal (PCS):** `Ne = número de clones`, porque os rametes de um clone são geneticamente idênticos.

O valor é um máximo no plantio. Ele supõe:

- matrizes ou clones não aparentados e não endogâmicos;
- todas as árvores vivas;
- o mesmo número de árvores por família ou clone.

Mortalidade, desbaste e parentesco entre matrizes reduzem o Ne. O valor também não é o Ne das sementes colhidas, que depende das diferenças de florescimento e de produção entre as árvores e do pólen vindo de fora do pomar (Lindgren e Mullin, 1998).

A coancestria aceita valores de 0,125 a 0,5; em branco, vale 0,125. Com um valor fora dessa faixa, o Ne não é calculado nem exportado.

As faixas de 75 e 150 mostradas no app vêm de Vencovsky (1987), que analisa um loco por vez: Ne = 75 dá boa margem de segurança contra a perda de um alelo com frequência de 5%; para um alelo a 1%, seriam necessários Ne de 150 ou mesmo 250, conforme a segurança desejada.

## Limitações

- Não considera parentesco entre famílias diferentes nem procedências.
- Não equilibra as vizinhanças entre famílias. Para pomares com clones aparentados ou de gerações avançadas existem métodos próprios, como o MI (Lstibůrek e El-Kassaby, 2010) e o ONA (Chaloupková et al., 2016).
- Só trabalha com blocos retangulares e iguais, com uma planta por parcela.
- Não avalia o local: isolamento contra pólen externo, espaçamento, relevo e manejo.

## Rodar no próprio computador

Requer R com os pacotes abaixo.

```r
install.packages(c(
  "shiny", "ggplot2", "openxlsx", "shinythemes", "RColorBrewer",
  "colorspace", "shinycssloaders", "shinyFeedback", "hover"
))
shiny::runApp("caminho/para/a/pasta/do/app")
```

Para usar exatamente as versões dos pacotes registradas em `renv.lock`, baixe o repositório, abra `pomares.Rproj` e rode:

```r
renv::restore()
shiny::runApp()
```

Versões mínimas: shiny 1.6.0 e ggplot2 3.4.0. O app foi testado com R 4.3.3, shiny 1.8.0 e ggplot2 3.4.4 e 4.0.4. A versão publicada usa as versões registradas em `renv.lock`: R 4.5.1, shiny 1.14.0 e ggplot2 4.0.4.

## Como citar

> Oliveira, R. K.; Higa, A. R. (2026). *Delineamentos para Pomares*: aplicativo para o delineamento de pomares de sementes florestais. Versão 1.0.0. Zenodo. DOI: [10.5281/zenodo.24733302](https://doi.org/10.5281/zenodo.24733302). Disponível em: <https://rko-pomares.share.connect.posit.cloud>. Acesso em: [data do acesso].

O DOI acima identifica a versão 1.0.0. O DOI [10.5281/zenodo.24733301](https://doi.org/10.5281/zenodo.24733301) reúne todas as versões e aponta sempre para a mais recente.

Informe a versão usada, mostrada no rodapé do app: o código do sorteio só garante o mesmo delineamento na mesma versão do app.

Os dados de citação também estão no arquivo [CITATION.cff](CITATION.cff); no GitHub, use o botão "Cite this repository".

## Licença

Código distribuído sob a licença MIT. Veja o arquivo [LICENSE](LICENSE).

## Autores

Desenvolvido por Rafael Kuster de Oliveira (Universidade de Vassouras) e Antonio R. Higa (Universidade Federal do Paraná).

Contato: dúvidas, erros e sugestões podem ser enviados pelas [issues do repositório](https://github.com/rko-code/pomares/issues).

## Referências

- Chaloupková, K.; Stejskal, J.; El-Kassaby, Y. A.; Lstibůrek, M. (2016). Optimum neighborhood seed orchard design. *Tree Genetics & Genomes*, 12(6), 105.
- Lindgren, D.; Mullin, T. J. (1998). Relatedness and status number in seed orchard crops. *Canadian Journal of Forest Research*, 28(2), 276-283.
- Lstibůrek, M.; El-Kassaby, Y. A. (2010). Minimum-inbreeding seed orchard design. *Forest Science*, 56(6), 603-608.
- Vencovsky, R. (1987). Tamanho efetivo populacional na coleta e preservação de germoplasmas de espécies alógamas. *IPEF*, n. 35, p. 79-84.

---

**English summary.** A Shiny app, in Portuguese, that randomizes planting layouts for forest tree seed orchards: complete blocks with one tree per family (or clone) per block, and a minimum distance between trees of the same family. It exports a planting map and a field book and reports the maximum effective population size (Ne) at planting.
