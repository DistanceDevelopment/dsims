library(dsims)
library(testthat)
library(sf)

context("Density surfaces for small strata")

test_that("Density grids work for strata covering 1 to 5 grid cells", {
  # A large stratum and a small strip covering n grid cells of 100 x 100
  for(n in 1:5){
    big <- st_polygon(list(rbind(c(0, 0), c(1000, 0), c(1000, 1000), c(0, 1000), c(0, 0))))
    small <- st_polygon(list(rbind(c(2000, 0), c(2000 + 100*n, 0), c(2000 + 100*n, 100),
                                   c(2000, 100), c(2000, 0))))
    region <- make.region(region.name = "test", strata.name = c("big", "small"),
                          shape = st_sfc(big, small))
    grid <- dsims:::get.density.surface(region, x.space = 100, y.space = 100,
                                        constant = c(1, 2))
    small.grid <- grid[grid$strata == "small", ]
    expect_equal(nrow(small.grid), n)
    # Cell centres
    expect_equal(sort(small.grid$x), 2000 + 100*(seq_len(n) - 0.5))
    expect_equal(small.grid$y, rep(50, n))
    expect_equal(small.grid$density, rep(2, n))
    # Also through make.density()
    density <- make.density(region, x.space = 100, constant = c(1, 2))
    expect_equal(nrow(density@density.surface[[1]][density@density.surface[[1]]$strata == "small", ]), n)
  }
  # A single-stratum region covering one cell
  region <- make.region(shape = st_sfc(st_polygon(list(rbind(c(0, 0), c(50, 0), c(50, 50), c(0, 50), c(0, 0))))))
  grid <- dsims:::get.density.surface(region, x.space = 100, y.space = 100, constant = 3)
  expect_equal(nrow(grid), 1)
  expect_equal(c(grid$x, grid$y), c(50, 50))
})
