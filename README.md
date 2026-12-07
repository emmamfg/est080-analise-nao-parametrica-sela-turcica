# Análise Não-Paramétrica da Distância entre a Sela Túrcica e a Fissura Pterigomaxilar

Relatório e análise estatística desenvolvida para a disciplina **EST080 — Estatística Não Paramétrica** (UFMG / ICEx / DEST), avaliando 108 medições longitudinais (em mm) em 27 indivíduos (11 do sexo feminino e 16 do sexo masculino) nas idades de 8, 10, 12 e 14 anos (`d8`, `d10`, `d12`, `d14`)[cite: 10, 11].

## Objetivos e Métodos

- **Evolução ao longo das idades por sexo (amostras dependentes):** Teste de Friedman com correção para empates e pós-teste de comparações múltiplas de Conover ($\alpha = 0,05$) via pacote `agricolae`[cite: 12, 21].
- **Comparação entre sexos em cada idade (amostras independentes):** Teste exato de Mann-Whitney (`wilcox.test`), estimativa de Hodges-Lehmann com intervalo de confiança e ajuste de valores-$p$ pelo método de Holm ($\alpha = 0,05$)[cite: 12].
- **Visualização e manipulação:** R (`stats`, `agricolae`, `ggplot2`) utilizando mediana e intervalo interquartílico ($\text{IIQ} = Q_3 - Q_1$)[cite: 11, 12].

## Conteúdo do Repositório

- `Dentes.csv`: dados longitudinais da distância (em mm) por `SUJEITO`, `SEXO` e `IDADE`[cite: 11].
- Relatório final em PDF: texto completo, tabelas, gráficos, conclusões, referências e apêndice com comandos e saídas em R[cite: 10, 11, 12, 19, 20].
```[cite: 10, 11, 12, 19, 20, 21]

Queres que eu também extraia os comandos em R do relatório num ficheiro `analise.R` pronto para colocares no repositório?
