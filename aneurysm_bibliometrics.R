pacman::p_load(tidyverse, bibliometrix, tidygraph, ggraph, bibliometrix, akc, widyr, igraph, janitor,
               magrittr, ggExtra, rcartocolor, grafify, ggtext)

rm(list = ls())


load(here::here("aneurysm_bibliometrics.RData"))


## Descriptive analysis

tm_1$documentToClusters %>%
  ungroup() %>%
  select(SR, PY) -> tm1_tbl

tm_2$documentToClusters %>%
  ungroup() %>%
  select(SR, PY) -> tm2_tbl

tm_3$documentToClusters %>%
  ungroup() %>%
  select(SR, PY) -> tm3_tbl

tm_4$documentToClusters %>%
  ungroup() %>%
  select(SR, PY) -> tm4_tbl

tm_5$documentToClusters %>%
  ungroup() %>%
  select(SR, PY) -> tm5_tbl

tm_6$documentToClusters %>%
  ungroup() %>%
  select(SR, PY) -> tm6_tbl

list(tm1_tbl, tm2_tbl, tm3_tbl, tm4_tbl, tm5_tbl, tm6_tbl) %>%
  bind_rows() %>%
  distinct() %>%
  arrange(PY) %>%
  filter(PY == 2000)
  filter(between(x = PY, left = 1946, right = 1970)) %>% nrow()


tm_1$clusters |>
  select(-c(words, name_full, color)) |>
  write_clip()

tm_2$clusters |>
  select(-c(words, name_full, color)) |>
  write_clip()

tm_3$clusters |>
  select(-c(words, name_full, color)) |>
  write_clip()

tm_4$clusters |>
  select(-c(words, name_full, color)) |>
  write_clip()

tm_5$clusters |>
  select(-c(words, name_full, color)) |>
  write_clip()

tm_6$clusters |>
  select(-c(words, name_full, color)) |>
  write_clip()

norm_min_max <- function(x, a = -1, b = 1) {
  res <- (b - a) * (x - min(x)) / (max(x) - min(x)) + a
  return(res)
}

tm_1$clusters |>
  select(-c(words, name_full, color)) |>
  rename(cluster = groups, cent_raw = centrality, dens_raw = density, cent_rank = rcentrality, dens_rank = rdensity, mesh = name) |>
  mutate(across(c(cluster, freq), ~ as.integer(.)),
         cent_norm = cent_rank |> norm_min_max(),
         dens_norm = dens_rank |> norm_min_max(),
         .before = mesh) |>
  relocate(freq, .after = n) -> tbl_1

tm_2$clusters |>
  select(-c(words, name_full, color)) |>
  rename(cluster = groups, cent_raw = centrality, dens_raw = density, cent_rank = rcentrality, dens_rank = rdensity, mesh = name) |>
  mutate(across(c(cluster, freq), ~ as.integer(.)),
         cent_norm = cent_rank |> norm_min_max(),
         dens_norm = dens_rank |> norm_min_max(),
         .before = mesh) |>
  relocate(freq, .after = n) -> tbl_2

tm_3$clusters |>
  select(-c(words, name_full, color)) |>
  rename(cluster = groups, cent_raw = centrality, dens_raw = density, cent_rank = rcentrality, dens_rank = rdensity, mesh = name) |>
  mutate(across(c(cluster, freq), ~ as.integer(.)),
         cent_norm = cent_rank |> norm_min_max(),
         dens_norm = dens_rank |> norm_min_max(),
         .before = mesh) |>
  relocate(freq, .after = n) -> tbl_3

tm_4$clusters |>
  select(-c(words, name_full, color)) |>
  rename(cluster = groups, cent_raw = centrality, dens_raw = density, cent_rank = rcentrality, dens_rank = rdensity, mesh = name) |>
  mutate(across(c(cluster, freq), ~ as.integer(.)),
         cent_norm = cent_rank |> norm_min_max(),
         dens_norm = dens_rank |> norm_min_max(),
         .before = mesh) |>
  relocate(freq, .after = n) -> tbl_4

tm_5$clusters |>
  select(-c(words, name_full, color)) |>
  rename(cluster = groups, cent_raw = centrality, dens_raw = density, cent_rank = rcentrality, dens_rank = rdensity, mesh = name) |>
  mutate(across(c(cluster, freq), ~ as.integer(.)),
         cent_norm = cent_rank |> norm_min_max(),
         dens_norm = dens_rank |> norm_min_max(),
         .before = mesh) |>
  relocate(freq, .after = n) -> tbl_5

tm_6$clusters |>
  select(-c(words, name_full, color)) |>
  rename(cluster = groups, cent_raw = centrality, dens_raw = density, cent_rank = rcentrality, dens_rank = rdensity, mesh = name) |>
  mutate(across(c(cluster, freq), ~ as.integer(.)),
         cent_norm = cent_rank |> norm_min_max(),
         dens_norm = dens_rank |> norm_min_max(),
         .before = mesh) |>
  relocate(freq, .after = n) -> tbl_6

list(tbl_1, tbl_2, tbl_3, tbl_4, tbl_5, tbl_6) |>
  bind_rows(.id = "tbl") |>
  writexl::write_xlsx(path = "./coword_data.xlsx")






tm_1$documentToClusters |>
  summarize(pmid_lst = list(SR)) |>
  rowid_to_column(var = "cluster_id") |>
  drop_na(Assigned_cluster) |>
  unnest(pmid_lst) |>
  set_names(c("cluster_id", "cluster_name","pmid")) |>
  filter(cluster_id == 5) |>
  pull(pmid) %>%
  paste0(., "[UID]") %>%
  paste(., sep = " ", collapse = " OR ") |>
  write_clip()


  write_lines(file = "pmid_export_for_bert_tm_1_1.txt")









## Thematic evolution

list_df <- list(tm_1, tm_2, tm_3, tm_4, tm_5, tm_6)
K <- length(list_df)
S <- net <- res <- list()
Y <- NULL

Y[1] <- paste(1946, "-", 1970, sep = "", collapse = "")
Y[2] <- paste(1971, "-", 1980, sep = "", collapse = "")
Y[3] <- paste(1981, "-", 1990, sep = "", collapse = "")
Y[4] <- paste(1991, "-", 2000, sep = "", collapse = "")
Y[5] <- paste(2001, "-", 2010, sep = "", collapse = "")
Y[6] <- paste(2011, "-", 2023, sep = "", collapse = "")


for (k in 1:K) {
  Mk <- list_df[[k]]
  resk <- Mk
  resk$params <- resk$params %>% dplyr::filter(params != "minfreq")
  res[[k]] <- resk
  net[[k]] <- resk$net
}

incMatrix <- list()

for (k in 2:K) {
  res1 <- res[[(k - 1)]]
  res2 <- res[[(k)]]
  if (res1$nclust == 0 | res2$nclust == 0) {
    cat(paste("\nNo topics in the period ", k - 1, " with this set of input parameters\n\n"))
    return(list(check = FALSE))
  }
  res1$words$Cluster <- paste(res1$clusters$name[res1$words$Cluster],
                              "--", Y[k - 1],
                              sep = ""
                              )
  res1$clusters$label <- paste(res1$clusters$name, "--",
                               Y[k - 1],
                               sep = ""
                               )
  res2$words$Cluster <- paste(res2$clusters$name[res2$words$Cluster],
                              "--", Y[k],
                              sep = ""
                              )
  res2$clusters$label <- paste(res2$clusters$name, "--",
                               Y[k],
                               sep = ""
                               )
  cluster1 <- res1$words %>%
    group_by(Cluster_Label) %>%
    mutate(len = length(Words), tot = sum(Occurrences))
  cluster2 <- res2$words %>%
    group_by(Cluster_Label) %>%
    mutate(len = length(Words), tot = sum(Occurrences))
  A <- inner_join(cluster1, cluster2, by = "Words") %>%
    group_by(Cluster_Label.x, Cluster_Label.y) %>%
    rowwise() %>%
    mutate(
      min = min(
        Occurrences.x,
        Occurrences.y
      ), Occ = sum(Occurrences.x),
      tot = min(tot.x, tot.y)
    ) %>%
    ungroup()
  B <- A %>%
    group_by(Cluster_Label.x, Cluster_Label.y) %>%
    summarise(
      CL1 = Cluster.x[1], CL2 = Cluster.y[1],
      Words = paste0(Words, collapse = ";", sep = ""),
      sum = sum(min), Inc_Weighted = sum(min) / min(tot),
      Inc_index = length(Words) / min(
                                    len.x,
                                    len.y
                                  ), Occ = Occ[1], Tot = tot[1],
      Stability = length(Words) / (len.x[1] +
                                   len.y[1] - length(Words))
    ) %>%
    data.frame()
  incMatrix[[k - 1]] <- B
}

INC <- incMatrix[[1]]
if (length(incMatrix) > 1) {
  for (i in 2:length(incMatrix)) {
    INC <- rbind(INC, incMatrix[[i]])
  }
}

edges <- INC[, c(
  "CL1", "CL2", "Inc_index", "Inc_Weighted",
  "Stability"
)]
nodes <- data.frame(name = unique(c(edges$CL1, edges$CL2)))
nodes$group <- nodes$name

cont <- 0
edges[, 6] <- edges[, 1]
for (i in nodes$name) {
  ind <- which(edges[, 1] == i)
  edges[ind, 1] <- cont
  ind1 <- which(edges[, 2] == i)
  edges[ind1, 2] <- cont
  cont <- cont + 1
}
names(edges) <- c(
  "from", "to", "Inclusion", "Inc_Weighted",
  "Stability", "group"
)
edges$from <- as.numeric(edges$from)
edges$to <- as.numeric(edges$to)

### For colors
nodes <- nodes %>%
  mutate(label = name) %>%
  separate(sep = "--", col = "name", into = c("name", "group")) %>%
  mutate(slice = factor(group, labels = 1:K))
Nodes <- data.frame()
for (i in 1:K) {
  Nodes <- rbind(Nodes, left_join(subset(nodes, nodes$slice == i), res[[i]]$clusters[c("color", "name")], by = "name"))
}

################
## Preparing data for plot
Nodes$id <- 0:(nrow(Nodes) - 1)
Nodes <- Nodes %>% left_join(
                     rbind(
                       INC[, -c(1, 2)] %>% select(CL1, sum) %>% rename(label = CL1),
                       INC[, -c(1, 2)] %>% select(CL2, sum) %>% rename(label = CL2)
                     ) %>%
                     group_by(label) %>% reframe(sum = max(sum)),
                     by = "label"
                   )
Nodes <- Nodes %>%
  group_by(slice) %>%
  mutate(sum = sum / sum(sum, na.rm = T)) %>%
  ungroup()

###############

params <- list(
  field = field,
  years = years,
  n = n,
  minFreq = minFreq,
  size = size,
  ngrams = ngrams,
  stemming = stemming,
  n.labels = n.labels,
  repel = repel,
  remove.terms = remove.terms,
  synonyms = synonyms,
  cluster = cluster
)

params <- data.frame(params = names(unlist(params)), values = unlist(params), row.names = NULL)

params <- NULL


results <- list(
  Nodes = Nodes, Edges = edges, Data = INC[, -c(1, 2)],
  check = TRUE, TM = res, Net = net, params = params
)

options(browser = "brave")

tmp <- tempfile()
svglite::svglite()   #, width = 10, height = 7)
f <- plotThematicEvolution(Nodes = Nodes, Edges = edges, measure = "weighted")
dev.off()
rsvg::rsvg_pdf(tmp, "evolution.pdf")
