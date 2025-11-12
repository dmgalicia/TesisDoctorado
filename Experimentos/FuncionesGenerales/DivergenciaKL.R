dist_KL <- function(d1, d2){
  nombres <- names(d1)
  u1 <- d1 |> group_by_all() |> summarise(p = n()/nrow(d1), .groups = "keep")
  u2 <- d2 |> group_by_all() |> summarise(q = n()/nrow(d2), .groups = "keep")
  u <- u1 |> full_join(u2, by = nombres)
  u[is.na(u)] <- 0
  constante <- 1/nrow(u)
  u <- u |> mutate(p = (p + constante)/2, q = (q + constante)/2)
  div_QP <- 0
  div_PQ <- 0
  for (i in seq(nrow(u))){
    QP <- u$q[i] * log(u$q[i]/u$p[i])
    PQ <- u$p[i] * log(u$p[i]/u$q[i])
    div_QP <- div_QP + QP
    div_PQ <- div_PQ + PQ
  }
  return((div_QP+div_PQ)/2)
}