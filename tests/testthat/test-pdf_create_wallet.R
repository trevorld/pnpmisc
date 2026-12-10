test_that("`pdf_create_wallet()`", {
	skip_if_not_installed("piecepackr")
	skip_if_not(getRversion() >= "4.1")
	on.exit(rm_temp_pdfs(), add = TRUE)

	f1 <- pdf_create_wallet()
	expect_equal(qpdf::pdf_length(f1), 2L)

	f2 <- pdf_create_wallet(front = "red", back = "blue", spine = "green", bleed = TRUE)
	expect_equal(qpdf::pdf_length(f2), 2L)

	f3 <- pdf_create_wallet(front = nullGrob(), back = nullGrob(), spine = nullGrob(), bleed = TRUE)
	expect_equal(qpdf::pdf_length(f3), 2L)

	f4 <- pdf_create_wallet(origami_col = "black")
	expect_equal(qpdf::pdf_length(f4), 2L)
})

test_that("`pdf_create_wallet()` restores the active graphics device", {
	skip_if_not_installed("piecepackr")
	skip_if_not(getRversion() >= "4.1")
	on.exit(rm_temp_pdfs(), add = TRUE)
	expect_devices_restored(pdf_create_wallet(bleed = grid::unit(0.125, "in")))
})
