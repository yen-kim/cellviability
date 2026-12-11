# Shared fixtures for the test suite.
# Bundled datasets (sample_df_single, sample_df_multiple, ...) are available
# through LazyData; the helpers below create small synthetic data for edge
# cases and for checks against a known "true" IC50.

# Four-parameter log-logistic curve (same parameterisation as drc::LL.4,
# with b > 0 giving a decreasing curve).
ll4 <- function(x, bottom = 0, top = 100, ic50 = 10, hill = 1) {
	bottom + (top - bottom) / (1 + exp(hill * (log(x) - log(ic50))))
}

make_single_df <- function(ic50 = 10, noise_sd = 2, seed = 42) {
	set.seed(seed)
	conc <- rep(10^seq(-2, 4, length.out = 8), each = 3)
	data.frame(
		Concentration = conc,
		Viability = ll4(conc, ic50 = ic50) + stats::rnorm(length(conc), sd = noise_sd)
	)
}

make_multi_df <- function(ic50s = c(Drug_A = 1, Drug_B = 10, Drug_C = 100),
			  noise_sd = 2, seed = 42) {
	set.seed(seed)
	conc <- rep(c(0, 10^seq(-2, 4, length.out = 8)), each = 3)
	out <- lapply(names(ic50s), function(s) {
		v <- ifelse(conc == 0, 100, ll4(conc, ic50 = ic50s[[s]]))
		data.frame(
			Concentration = conc,
			Sample = s,
			Viability = v + stats::rnorm(length(conc), sd = noise_sd),
			stringsAsFactors = FALSE
		)
	})
	do.call(rbind, out)
}

make_pvals <- function() {
	data.frame(
		group_1 = c("B", "C", "C", "D"),
		group_2 = c("A", "A", "B", "A"),
		p_value = c(0.03, 0.0001, 0.5, NA),
		stringsAsFactors = FALSE
	)
}

make_base_plot <- function() {
	ggplot2::ggplot(
		data.frame(x = 1:10, y = seq(10, 100, by = 10)),
		ggplot2::aes(x = .data$x, y = .data$y)
	) +
		ggplot2::geom_point()
}

# Geom class names of every layer in a plot, e.g. "GeomPoint".
layer_geoms <- function(p) {
	unname(vapply(p$layers, function(l) class(l$geom)[1], character(1)))
}

# Annotation text of a layer (ggplot2 >= 4 keeps constant `label` in
# aes_params; older versions keep it in the layer data).
layer_label <- function(layer) {
	lab <- layer$aes_params$label
	if (is.null(lab)) lab <- layer$data$label
	lab
}
