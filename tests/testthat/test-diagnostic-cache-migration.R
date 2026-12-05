# Un vecchio risultato salvato deve ridisegnarsi una sola volta, senza refit.
for (model_name in names(model_specs)) local({
    name <- model_name
    test_that(paste(name,'refreshes legacy Radial/Funnel images and then reuses corrected cache'), {
        extra <- list(radialPlotShow=TRUE,radialPlotCenter=TRUE,
            funnelPlotMode='posLorT',enhanceFunnel=TRUE)
        if(name=='mzDichotomous')extra$labbePlotShow <- TRUE
        a <- make_analysis(name,extra=extra)
        images <- c('mzRadialPlot','mzFunnelPlot',if(name=='mzDichotomous')'mzLabbePlot')
        file <- tempfile(fileext='.png')
        grDevices::png(file);graphics::plot.new();grDevices::dev.off()
        on.exit(unlink(file),add=TRUE)
        for(key in images) {
            image <- a$results[[key]];state <- image$state
            if(key=='mzFunnelPlot')state$renderVersion <- NULL else
                attr(state,'mzDiagnosticRenderVersion') <- NULL
            image$setState(state);image$.setPath(file)
            expect_true(image$isFilled())
        }
        before <- a$modelResults
        local_mocked_bindings(rma=function(...)stop('Unexpected statistical refit'),.package='metafor')
        b <- make_analysis(name,extra=extra,previous=snapshot(a))
        expect_identical(b$modelResults,before)
        for(key in images) {
            image <- b$results[[key]]
            expect_null(image$filePath)
            if(key=='mzFunnelPlot')expect_identical(image$state$renderVersion,'null-significance-contours-1') else {
                expect_identical(attr(image$state,'mzDiagnosticRenderVersion'),'scientific-geometry-1')
                fit <- image$state;attr(fit,'mzDiagnosticRenderVersion') <- NULL
                expect_identical(fit,before)
            }
            image$.setPath(file)
        }
        c <- make_analysis(name,extra=extra,previous=snapshot(b))
        expect_identical(c$modelResults,before)
        for(key in images) {
            expect_identical(c$results[[key]]$state,b$results[[key]]$state)
            expect_identical(c$results[[key]]$filePath,b$results[[key]]$filePath)
            expect_equal(c$results[[key]]$size,b$results[[key]]$size)
        }
    })
})
