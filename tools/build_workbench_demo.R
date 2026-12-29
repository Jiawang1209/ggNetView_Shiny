# Regenerate from the installed ggNetView 0.5.0 data and layout engines.
# Run from the repository root with Rscript --vanilla tools/build_workbench_demo.R
source("tools/workbench_backend.R")
invisible(workbench_backend())
data(otu_tab, package = "ggNetView")
data(tax_tab, package = "ggNetView")
mat <- otu_tab[head(order(rowSums(otu_tab), decreasing = TRUE), 650), ]
params <- list(method = "Hmisc", cor.method = "pearson", proc = "BH",
               r.threshold = 0.78, p.threshold = 0.05, seed = 1115L)
network <- do.call(ggNetView::build_graph_from_mat, c(list(mat, node_annotation = tax_tab), params))
cc <- igraph::components(network)
# Preserve the original attributes. All edges are within components by definition.
graph <- igraph::induced_subgraph(network, which(cc$membership == which.max(cc$csize)))
graph <- tidygraph::as_tbl_graph(graph)
for (field in igraph::vertex_attr_names(graph)) {
  values <- igraph::vertex_attr(graph, field)
  if (is.factor(values)) graph <- igraph::set_vertex_attr(graph, field, value = droplevels(values))
}
source("inst/app/modules/mod_landing.R")
layouts <- unname(preview_layouts)
coordinates <- function(separate) {
  lapply(setNames(layouts, layouts), function(layout) preview_positions(graph, layout, separate))
}
saveRDS(list(graph = graph, positions = coordinates(FALSE), separated = coordinates(TRUE), params = params),
        "inst/extdata/workbench_demo.rds", version = 3)
print(table(igraph::V(graph)$Modularity))
print(c(igraph::vcount(graph), igraph::ecount(graph)))
