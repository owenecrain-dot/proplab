test_that("a 50/50 prop with 4.76% hold is priced -110 / -110", {
  sims <- c(rep(0, 500), rep(10, 500))
  pr <- price_line(sims, 5.5, vig = 0.0476)
  expect_equal(pr$p_over, 0.5)
  expect_equal(round(pr$book_over), -110)
  expect_equal(round(pr$book_under), -110)
})

test_that("American odds conversion is correct", {
  expect_equal(prob_to_american(0.5), -100)
  expect_equal(prob_to_american(0.75), -300)
  expect_equal(prob_to_american(0.25), 300)
})

test_that("check_line gives the right probability and edge for a user's line", {
  sims <- c(rep(0, 400), rep(10, 600))
  ck <- check_line(sims, 5.5, over_odds = -110)
  expect_equal(ck$p_over, 0.6)
  expect_equal(round(ck$implied, 4), round(110 / 210, 4))
  expect_gt(ck$edge, 0)
  expect_equal(round(ck$ev_per_100, 2), round(0.6 * (100 * 100 / 110) - 0.4 * 100, 2))
  expect_equal(check_line(sims, 10)$p_push, 0.6)  # whole-number line can push
})

test_that("count props get the half-point closest to a 50/50 split", {
  sims <- c(rep(3, 47), rep(4, 10), rep(5, 43))   # median 4: 4.5 -> 43% over, 3.5 -> 53% over
  expect_equal(make_line(sims), 3.5)
})

test_that("line is a half point at the median", {
  expect_equal(make_line(c(1, 2, 3, 4, 100)), 3.5)
  expect_equal(make_line(c(57.2, 58.9, 61)), 58.5)
})

test_that("zero volume simulates to zero", {
  proj <- list(volume_mean = 0, nb_size = 10, success_rate = 0.65, yards_per_success = 12,
               per_success_sd = 9, count_only = FALSE)
  expect_true(all(simulate_prop(proj, 1000, seed = 1) == 0))
})

test_that("simulation mean matches volume x rate x yards", {
  proj <- list(volume_mean = 8, nb_size = 10, success_rate = 0.65, yards_per_success = 12,
               per_success_sd = 9, count_only = FALSE)
  s <- simulate_prop(proj, 50000, seed = 42)
  expect_equal(mean(s), 8 * 0.65 * 12, tolerance = 0.03)
  expect_true(all(s >= 0))
  expect_gt(mean(s), median(s))  # right-skewed, like real yardage
})

test_that("projection uses no data from the game being priced or later (no look-ahead)", {
  base <- make_toy_data()
  leaked <- make_toy_data(edit = function(w) {
    w$receiving_yards[w$player_id == "w1" & w$week >= 5] <- 999
    w
  })
  p1 <- project_player("w1", "receiving_yards", 2025, 5, base)
  p2 <- project_player("w1", "receiving_yards", 2025, 5, leaked)
  expect_equal(p1$yards_per_success, p2$yards_per_success)
  expect_equal(p1$volume_mean, p2$volume_mean)
})

test_that("ruling a teammate out raises the player's projected volume", {
  d <- make_toy_data()
  base <- project_player("w1", "receiving_yards", 2025, 7, d)
  out <- project_player("w1", "receiving_yards", 2025, 7, d, teammates_out = "w2")
  expect_gt(out$volume_mean, base$volume_mean)
})

test_that("upcoming game can be projected and priced end to end", {
  d <- make_toy_data()
  proj <- project_player("q1", "passing_yards", 2025, 7, d)
  expect_false(is.null(proj))
  sims <- simulate_prop(proj, 5000, seed = 1)
  pr <- price_line(sims, make_line(sims))
  expect_true(abs(pr$p_over - 0.5) < 0.05)
})

test_that("unknown player or bye week returns NULL instead of crashing", {
  d <- make_toy_data()
  expect_null(project_player("nobody", "receiving_yards", 2025, 7, d))
  expect_null(project_player("w1", "receiving_yards", 2025, 8, d))
})

test_that("high wind lowers passing projections", {
  d <- make_toy_data()
  calm <- project_player("q1", "passing_yards", 2025, 7, d, wind = 0)
  windy <- project_player("q1", "passing_yards", 2025, 7, d, wind = 25)
  expect_lt(windy$yards_per_success, calm$yards_per_success)
})

test_that("whole-game board drops injured players and boosts their teammates", {
  d <- make_toy_data()
  set.seed(1)
  base <- price_game(2025, 7, c("BBB", "AAA"), d)
  set.seed(1)
  inj <- price_game(2025, 7, c("BBB", "AAA"), d, out = "w2")
  expect_true("WR Two" %in% base$Player)
  expect_false("WR Two" %in% inj$Player)
  med <- function(b) b$Median[b$Player == "WR One" & b$Prop == "Receiving yards"]
  expect_gt(med(inj), med(base))
})
