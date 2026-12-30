test_that("deux cartes partagent exactement une image", {
  for (k in c(3, 4, 5, 6, 8, 9, 10, 12)) {
    jeu <- construire_jeu(k)
    n <- k^2 - k + 1
    expect_length(jeu, n)
    expect_setequal(unlist(jeu), 1:n)
    expect_true(all(lengths(jeu) == k))
    communs <- combn(n, 2, function(p) length(intersect(jeu[[p[1]]], jeu[[p[2]]])))
    expect_true(all(communs == 1))
  }
})
