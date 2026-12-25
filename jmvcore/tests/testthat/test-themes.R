
# Width by which the last x axis label sticks out past the image, in points
labelOverflow <- function(plot, label, size) {
    grob <- ggplot2::ggplotGrob(plot)
    margin <- as.numeric(grid::convertWidth(grob$widths[length(grob$widths)], 'pt'))
    text <- grid::textGrob(label, gp = grid::gpar(fontsize = size, fontfamily = 'mono'))
    as.numeric(grid::convertWidth(grid::grobWidth(text), 'pt')) / 2 - margin
}

test_that('the last x axis label fits on the plot in the LOS-stat themes', {
    skip_if_not_installed('ragg')
    path <- tempfile(fileext = '.png')
    ragg::agg_png(path)
    on.exit({ grDevices::dev.off(); unlink(path) })

    for (name in c('jupwrJasny', 'jupwrCiemny')) {
        # the last break is right at the edge of the panel
        plot <- ggplot2::ggplot(data.frame(x = c(2500, 6500), y = 1:2), ggplot2::aes(x, y)) +
            ggplot2::geom_point() +
            ggplot2::scale_x_continuous(expand = c(0, 0)) +
            jmvcore:::getGlobalTheme(name, 'jmv')$ggtheme
        size <- ggplot2::calc_element('axis.text.x', ggplot2::ggplot_build(plot)$plot$theme)$size
        expect_lte(labelOverflow(plot, '6500', size), 0)
        expect_lte(labelOverflow(plot, '13000', size), 0)
    }
})
