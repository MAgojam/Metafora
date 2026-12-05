test_that('Radial pooled lines use the native analysis geometry for all six families', {
    cases <- list(
        list(name='mzDichotomous',measure='OR',transf='exp'),
        list(name='mzCorrelations',measure='ZCOR',transf='ztor'),
        list(name='mzAlphas',measure='AHW',transf='iahw'),
        list(name='mzAlphas',measure='ABT',transf='iabt'),
        list(name='mzMeanDifferences',measure='ROM',transf='exp'),
        list(name='mzProportions',measure='PLO',transf='ilogit'),
        list(name='mzProportions',measure='PLN',transf='exp'),
        list(name='mzProportions',measure='PAS',transf='iarcsin'),
        list(name='mzEffectSizes',measure='GEN',transf='none'))
    file <- tempfile(fileext='.pdf');grDevices::pdf(file,width=10,height=8)
    on.exit({grDevices::dev.off();unlink(file)},add=TRUE)
    native <- metafor::radial;line <- graphics::abline
    for (case in cases) for (center in c(FALSE,TRUE)) for (transf in unique(c('none',case$transf))) {
        a <- make_analysis(case$name,extra=list(modelmea=case$measure,
            radialPlotShow=TRUE,radialPlotCenter=center,radialPlotTransf=transf))
        fit <- a$modelResults;before <- fit;coords <- NULL;pooled <- NULL
        with_mocked_bindings(
            with_mocked_bindings(
                expect_true(a$.__enclos_env__$private$.mzRadialPlot(a$results$mzRadialPlot)),
                abline=function(...) {pooled <<- list(...);line(...)},.package='graphics'),
            radial=function(...) {coords <<- native(...);invisible(coords)},.package='metafor')
        denominator <- sqrt(fit$vi + fit$tau2)
        expect_equal(coords$x,1/denominator)
        expect_equal(coords$y,(fit$yi-if(center)as.numeric(fit$beta[1]) else 0)/denominator)
        expect_equal(pooled$a,0)
        expect_equal(pooled$b,if(center)0 else as.numeric(fit$beta[1]))
        expect_identical(pooled$lty,'dashed')
        expect_identical(a$modelResults,before)
    }
})

test_that("L'Abbe axes describe each group's risk rather than their ratio or difference", {
    file <- tempfile(fileext='.pdf');grDevices::pdf(file,width=10,height=8)
    on.exit({grDevices::dev.off();unlink(file)},add=TRUE)
    native <- metafor::labbe;d <- model_data()
    for (measure in c('RR','RD')) for (transf in if(measure=='RR')c('log','exp','plogis') else 'log') {
        a <- make_analysis('mzDichotomous',extra=list(modelmea=measure,
            labbePlotShow=TRUE,labbeTransf=transf))
        args <- NULL;coords <- NULL
        with_mocked_bindings(
            expect_true(a$.__enclos_env__$private$.mzLabbePlot(a$results$mzLabbePlot)),
            labbe=function(...) {args <<- list(...);coords <<- native(...);invisible(coords)},
            .package='metafor')
        nativeMeasure <- if(measure=='RR')'PLN' else 'PR'
        x <- metafor::escalc(measure=nativeMeasure,xi=d$ci,mi=d$di)$yi
        y <- metafor::escalc(measure=nativeMeasure,xi=d$ai,mi=d$bi)$yi
        if(measure=='RR' && transf!='log') {x<-exp(x);y<-exp(y)}
        expect_equal(as.numeric(coords$x),as.numeric(x));expect_equal(as.numeric(coords$y),as.numeric(y))
        unit <- if(measure=='RR' && transf=='log')'Log Risk' else 'Risk (0-1)'
        expect_identical(args$xlab,paste0(unit,' (Control Group)'))
        expect_identical(args$ylab,paste0(unit,' (Experimental Group)'))
    }
})

for (model_name in names(model_specs)) local({
    name <- model_name
    test_that(paste(name,'centres significance contours on zero and standard Funnel on pooled effect'), {
        file <- tempfile(fileext='.pdf');grDevices::pdf(file,width=10,height=8)
        on.exit({grDevices::dev.off();unlink(file)},add=TRUE)
        native <- metafor::funnel
        a <- make_analysis(name);fit <- a$modelResults
        service <- get('MetaforServiceClass',asNamespace('Metafora'))$new()
        for (axis in c('sei','vi')) for(inverse in c(FALSE,TRUE)) for(enhance in c(FALSE,TRUE)) {
            args <- NULL;coords <- NULL
            options <- list(yaxis=axis,yaxisInv=inverse,enhanceFunnel=enhance,
                modelmea=a$options$modelmea,tabbedControlModelType=a$options$tabbedControlModelType,
                showBackTransform=TRUE,xAxisTitle='')
            with_mocked_bindings(
                expect_true(service$mzFunnelPlot(fit,options)),
                funnel=function(...) {args <<- list(...);coords <<- native(...);invisible(coords)},
                .package='metafor')
            expect_equal(args$refline,if(enhance)0 else as.numeric(fit$beta[1]))
            expect_identical(args$yaxis,if(inverse)paste0(axis,'nv') else axis)
            expect_equal(coords$x,fit$yi)
            if(enhance) {expect_equal(args$level,c(90,95,99));expect_true(args$legend)}
            expect_identical(a$modelResults,fit)
        }
    })
})
