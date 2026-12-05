# Un TOST dell'intercetta non sostituisce il TOST dell'effetto senza moderatori.
for (model_name in names(model_specs)) local({
    name <- model_name
    test_that(paste(name, 'blocks TOST for moderators and restores applicable results'), {
        original <- TOSTER::TOSTmeta
        calls <- 0L
        local_mocked_bindings(TOSTmeta=function(...) {
            calls <<- calls + 1L
            original(...)
        }, .package='TOSTER')
        active <- list(showTost=TRUE, tostPlotShow=TRUE,
                       tostLower=-.2, tostUpper=.3, tostAlpha=.04)
        a <- make_analysis(name, extra=active)
        expect_gt(calls, 0L)
        expect_true(a$results$outHtmlTost$visible)
        expect_true(nzchar(a$results$outHtmlTost$content))
        expect_false(a$results$items$tostNotice$visible)
        for (moderators in list('mod', 'group', c('mod','group'))) {
            calls <- 0L
            extra <- utils::modifyList(active, list(moderator=as.list(moderators)))
            b <- make_analysis(name, extra=extra, previous=snapshot(a), changes='moderator')
            notice <- b$results$items$tostNotice
            expect_s3_class(notice, 'Notice')
            expect_true(notice$visible)
            expect_match(notice$content, 'intercept would address a different question', fixed=TRUE)
            expect_false(b$results$outHtmlTost$visible)
            expect_identical(b$results$outHtmlTost$content, '')
            expect_false(b$results$mzTostPlot$visible)
            expect_null(b$results$mzTostPlot$state)
            expect_equal(calls, 0L)
            # Anche una richiesta di immagine separata non deve calcolare TOST.
            callback <- b$.__enclos_env__$private$.mzTostPlot
            expect_false(callback(list(state=b$modelResults)))
            expect_identical(get('mzHtmlTost',asNamespace('Metafora'))(b$modelResults,self=b), '')
            expect_equal(calls, 0L)
            restored <- make_analysis(name, extra=extra, previous=snapshot(b), run=FALSE)
            expect_true(restored$results$items$tostNotice$visible)
            expect_false(restored$results$outHtmlTost$visible)
            expect_false(restored$results$mzTostPlot$visible)
            recovered <- make_analysis(name, extra=active, previous=snapshot(b), changes='moderator')
            expect_false(recovered$results$items$tostNotice$visible)
            expect_true(recovered$results$outHtmlTost$visible)
            expect_true(nzchar(recovered$results$outHtmlTost$content))
            expect_equal(recovered$modelResults$beta, a$modelResults$beta)
            off <- make_analysis(name, extra=utils::modifyList(extra,
                list(showTost=FALSE,tostPlotShow=FALSE)), previous=snapshot(b),
                changes=c('showTost','tostPlotShow'))
            expect_false(off$results$items$tostNotice$visible)
        }
        for (requested in list(list(showTost=TRUE),list(tostPlotShow=TRUE))) {
            b <- make_analysis(name, extra=c(requested,list(moderator='mod')))
            expect_true(b$results$items$tostNotice$visible)
            expect_false(b$results$outHtmlTost$visible)
            expect_false(b$results$mzTostPlot$visible)
        }
    })
})

test_that('the complete TOST notice uses the analysis translator', {
    a <- make_analysis('mzEffectSizes')
    seen <- character()
    self <- list(results=a$results, options=list(moderator='mod',showTost=TRUE,
        translate=function(text,n=1) {seen <<- c(seen,text);paste0('Translated: ',text)}))
    get('.mzUpdateTost',asNamespace('Metafora'))(self)
    expect_length(seen,1L)
    expect_identical(a$results$items$tostNotice$content,paste0('Translated: ',seen))
    expect_match(seen,'Remove the moderators',fixed=TRUE)
})
