# Credenciamento Docente PPGE — ME315

## Integrantes

- Cauê Esteves Lambertucci - 296094
- Alessandro Silva - 236928
- Lucas Medeiros - 266580
- Guilherme Eiki - 193924
- Enzo Caparrós Carvalho - 245720


## Links

- **Repositório:** <https://github.com/cauelambertucci/Projeto-ME315>
- **Site (app Shiny):** <https://connect.posit.cloud/caulambertucci/content/01a1fc2a-9c3a-b77e-2acd-8291dcb531a5>

## O que o app faz

O docente envia o currículo Lattes e o app aplica as regras do edital de credenciamento:

- **Artigo X:** soma de $p_i \cdot I(p_i \ge 0{,}25)$ sobre os até 4 melhores artigos do período, com meta $\ge 1{,}25$ (máximo 4,0). $p_i$ é o maior percentil da revista (SJR) entre todas as áreas e anos do período, em escala de 0 a 1.
- **Artigo Y:** o período de 4 anos é ampliado por licenças: parentalidade (+2 anos por licença), PcD (+1 ano) e licença médica (+ a duração). A base SJR cobre 2020–2025, então o período máximo é de 6 anos.

O resultado mostra a soma com a conta da fórmula e uma tabela com o ranking dos artigos. Para cada artigo aparecem:

- ano;
- revista e melhor área;
- **posição da revista na área**, por exemplo "3 de 47 (2020)";
- **posição no ranking global** de revistas;
- percentil (0–100) e p (0–1);
- pontos e se o artigo entra ou não na soma.

A aba **Revistas** mostra o ranking global de revistas (todas as áreas) ou o ranking dentro de uma área. Não há login e nada é gravado: o currículo é lido e descartado.

### Como baixar o Lattes

Em lattes.cnpq.br, abra o currículo e use **Exportar → XML** (ou, na página pública, **Baixar currículo**). Envie o `.zip` sem descompactar.

## O que cada código faz

### Banco de dados

| Arquivo | O que faz |
|---|---|
| `dados/*.csv` | revistas, ISSN e percentis do SJR (2020–2025), já limpos (ficam no Drive do grupo; não estão no repositório) |
| `banco_edital.Rmd` | cria o `banco_edital.db` (SQLite): carrega os CSVs, calcula a nota de cada revista por período (`nota_revista`, `nota_revista_area`), guarda as regras na tabela `parametro` e faz uma auditoria no final |
| `DICIONARIO.md` | descrição de todas as tabelas e colunas do banco |

### Regras do edital

| Arquivo | O que faz |
|---|---|
| `R/funcoes_banco.R` | `conectar_banco()` abre o banco só para leitura; `avaliar_artigos()` liga cada artigo à revista (primeiro pelo ISSN, depois pelo nome), escolhe os 4 de maior p dentro do período, soma os que têm p ≥ 0,25 e compara com a meta |
| `R/periodo_artigo_y.R` | `calcular_periodo()` transforma as licenças em anos extras (Artigo Y) e devolve o período usado |
| `R/modulo_periodo.R` | caixa da tela onde o docente informa as licenças (`periodo_ui` / `periodo_server`) |

### App

| Arquivo | O que faz |
|---|---|
| `app.R` | interface (abas *Avaliar meu Lattes*, *Revistas* e *Regras*) e servidor. Liga as partes: lê o currículo, pega o período do módulo do Artigo Y, chama `avaliar_lattes()` e mostra o resumo e a tabela |
| `R/lattes.R` | `ler_lattes()` abre o `.zip` (ou `.xml`) do Lattes, lê só os **artigos publicados** e devolve título, ano, revista e ISSN |
| `R/ranking.R` | `avaliar_lattes()` chama `avaliar_artigos()` e acrescenta a posição de cada revista na área e no ranking global, além do motivo de o artigo entrar ou não na soma; `ranking_revistas()` monta o ranking da aba *Revistas* |
| `R/baixar_banco.R` | se o `banco_edital.db` não estiver na pasta (no servidor), baixa a cópia do Drive, gerada pelo `banco_edital.Rmd` |
| `R/_disable_autoload.R` | impede o Shiny de rodar os scripts de teste ao abrir o app |

### Testes e publicação

| Arquivo | O que faz |
|---|---|
| `R/testar_artigo_y.R` | testes do Artigo Y; no final chama `R/testar_lattes.R` |
| `R/testar_lattes.R` | monta um currículo no formato do Lattes e confere leitura, período, motivos, posições e rankings |
| `.github/workflows/testes.yml` | roda os testes no GitHub sobre o banco real a cada mudança |
| `.github/workflows/manifest.yml` | gera o `manifest.json` (lista de pacotes) que o Posit Connect Cloud usa para publicar o app |

## Como os rankings são calculados

- **Posição na área:** a tabela `percentil` do SJR guarda, para cada revista, área e ano, a posição (`rank`) e o total de revistas (`n`). Usamos a linha da melhor área da revista, no ano em que ela teve o maior percentil, que é a mesma nota que entra no $p$. O percentil é $(n - \text{rank} + 1)/n \times 100$.
- **Ranking global:** todas as revistas classificadas no período, ordenadas por $p$ (o maior percentil entre todas as áreas). Como a 1ª revista de cada área tem percentil 100, o empate é desfeito pelo maior valor SJR da revista no período.

## Premissas adotadas

1. Maior percentil = melhor revista.
2. A meta 1,25 vale para qualquer tamanho de período.
3. Só conta artigo publicado dentro do período.
4. Artigo e revista são ligados pelo ISSN e, se não achar, pelo nome exato da revista. Se um ISSN for de mais de uma revista, usamos a de menor código e o app avisa.
5. Ano final 2025 (último ano completo do SJR).
6. No ranking global, empate em $p$ é desfeito pelo maior SJR.

## Rodar no computador

```r
install.packages(c("shiny", "bslib", "DT", "DBI", "RSQLite", "xml2", "stringi"))
shiny::runApp()
source("R/testar_artigo_y.R")   # testes: termina com "TODOS OS TESTES PASSARAM"
```

## Uso de IA

Usamos o Claude (IA da Anthropic) como apoio para escrever a interface do app, a leitura do Lattes e os testes. A limpeza dos dados, o banco, as regras do edital e as decisões são do grupo.
