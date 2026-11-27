test_that("arrange sorts ranges by zero, one, two, and three or more keys", {
  gr <- as_granges(data.frame(
    seqnames = factor(c("chr2", "chr1", "chr1", "chr1"), levels = c("chr1", "chr2")),
    start = c(10L, 30L, 10L, 10L),
    end = c(20L, 40L, 25L, 15L),
    strand = c("+", "-", "+", "-"),
    score = c(2, 1, 4, 3)
  ))

  expect_identical(arrange(gr), gr)
  expect_identical(arrange(gr, score), gr[c(2, 1, 4, 3)])
  expect_identical(arrange(gr, seqnames, start), gr[c(3, 4, 2, 1)])
  expect_identical(arrange(gr, seqnames, start, end), gr[c(4, 3, 2, 1)])
  expect_identical(arrange(gr, seqnames, start, dplyr::desc(end)), gr[c(3, 4, 2, 1)])
  expect_identical(arrange(gr, seqnames, start, end, score), gr[c(4, 3, 2, 1)])

  ir <- as_iranges(data.frame(
    start = c(5L, 1L, 1L, 1L),
    end = c(10L, 8L, 4L, 4L),
    rank = c(1L, 2L, 4L, 3L)
  ))
  expect_identical(arrange(ir, start, end, rank), ir[c(4, 3, 2, 1)])
})
