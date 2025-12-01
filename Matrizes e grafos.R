# Lendo o dataset 
dados <- read.csv(text = csv_text, header = TRUE, sep = ",")

# visualizar os dados
View(dados)
print(dados)


##
### Criando as Matrizes
##


# matriz de incidencia linhas = familiares, colunas = gêneros de jogos
# Usamos xtabs para somar pesos caso existam múltiplas entradas
matriz_inc <- xtabs(weight ~ from + to, data = dados)
matriz_inc <- unclass(matriz_inc)

cat("\nMatriz de Incidência (familiares x gêneros):\n")
print(matriz_inc)


# Matriz de similaridade entre familiares 
# Similaridade = Gêneros em comum 
s <- matriz_inc %*% t(matriz_inc)
diag(s) <- 0 # zera diagonal 
cat("\nMatriz de Similaridade (familiares x familiares):\n")
print(s)

# Matriz de coocorrência entre gêneros 
# Coocorrência = quantos familiares conectam esses dois gêneros
c <- t(matriz_inc) %*% matriz_inc
cat("\nMatriz de Coocorrência (gênero x gênero):\n")
print(c)


##
### Criando os Grafos
##


# É necessário que a seguinte biblioteca esteja instalada
install.packages("igraph")
# Agora utilizamos ela
library(igraph)

## Faremos aqui o Grafo de Incidência
# A partir da matriz de incidência
grafo_incidencia <- graph_from_incidence_matrix(matriz_inc)

cat("\nGrafo de Incidência (Familiares X Gêneros):\n")
print(grafo_incidencia)

plot(grafo_incidencia)


## Agora, faremos o grafo de Similaridade
# A partir da matriz de Similaridade (Familiares X Framiliares)
grafo_similaridade <- graph_from_adjacency_matrix(s, mode = "undirected", weighted = TRUE, diag = FALSE)

cat("\nGrafo de Similaridade (Familiares):\n")
print(grafo_similaridade)
plot(grafo_similaridade)

## Por último, geraremos o Grafo de Coocorrência
# A partir da matriz de Coocorrência (Gêneros X Gêneros)
grafo_coocorrencia <- graph_from_adjacency_matrix(c, mode = "undirected", weighted = TRUE, diag = FALSE)

cat("\nGrafo de Coocorrência (Gêneros):\n")
print(grafo_coocorrencia)
plot(grafo_coocorrencia)


##
### Criando as Métricas Topológicas
##



# Métricas para o Grafo de Incidência
cat("\nMétricas para o Grafo de Incidência:\n")

# Grau de cada Vértice (número de conexões)
grau_inc <- degree(grafo_incidencia)
print(grau_inc)

# Centralidade de intermediação (quantas vezes o vértice está no caminho mais curto entre outros)
betweenness_inc <- betweenness(grafo_incidencia)
print(betweenness_inc)

# Densidade do grafo (quão conectado ele é)
densidade_inc <- edge_density(grafo_incidencia)
cat("Densidade do Grafo de Incidência:", densidade_inc, "\n")



# Métricas para o Grafo de Similaridade
cat("\nMétricas para o Grafo de Similaridade:\n")

# Grau de cada aluno (número de conexões)
grau_sim <- degree(grafo_similaridade)
print(grau_sim)

# Centralidade de intermediação (quantas vezes o familiares está no caminho mais curto entre outros)
betweenness_sim <- betweenness(grafo_similaridade)
print(betweenness_sim)

# Densidade do grafo (quão conectado ele é)
densidade_sim <- edge_density(grafo_similaridade)
cat("Densidade do Grafo de Similaridade:", densidade_sim, "\n")



# Métricas para o Grafo de Coocorrencia
cat("\nMétricas para o Grafo de Coocorrência:\n")

# Grau de cada Gênero (número de conexões)
grau_co <- degree(grafo_coocorrencia)
print(grau_co)

# Centralidade de intermediação (quantas vezes o Gênero está no caminho mais curto entre outros)
betweenness_co <- betweenness(grafo_coocorrencia)
print(betweenness_co)

# Densidade do grafo (quão conectado ele é)
densidade_co <- edge_density(grafo_coocorrencia)
cat("Densidade do Grafo de Coocorrência:", densidade_co, "\n")

