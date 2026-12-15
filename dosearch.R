library(dosearch)

# Figure 2 (Portland example)

graph <- "
x -> w
w -> y
z -> l
z -> w
z -> y
z -> x
l -> y
l -> x
t -> z
s -> w"

data <- "p(x, y, z, w, s | t)
p(z)"

query <- "p(y|do(x), s)"

dosearch(data, query, graph,
         transportability = "t")

# Showing that adding the edge t -> y makes the causal effect non-identifiable
graph_new <- paste(graph, "\nt -> y")
dosearch(data, query, graph_new, transportability = "t")
# "The query is not identifiable by do-search."

# Showing that adding the edge x -> y makes the causal effect non-identifiable
# both with the transportation and the source domain itself

graph_new2 <- paste(graph, "\nx -> y")
dosearch(data, query, graph_new2, transportability = "t")

data_new2 <- "p(x, y, z, w, s)"
dosearch(data_new2, query, graph_new2, transportability = "t")
