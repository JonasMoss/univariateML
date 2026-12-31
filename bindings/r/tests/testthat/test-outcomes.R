test_that("every estimate exposes outcome flags on the vector and object", {
  fit <- mlnorm(c(-1,0,1))
  expect_identical(attr(fit,"certified"),TRUE)
  expect_identical(attr(fit,"unique"),TRUE)
  raw <- univariateML:::mlnorm_(c(-1,0,1))
  expect_identical(attr(raw$estimates,"certified"),TRUE)
  expect_identical(attr(raw$estimates,"unique"),TRUE)
  held <- mlnorm(c(1,2,3),mean=0,sd=1)
  expect_identical(attr(held,"certified"),TRUE)
  expect_identical(attr(held,"unique"),TRUE)
  fit <- mllaplace(c(-1,1))
  expect_identical(attr(fit,"unique"),FALSE)
  expect_output(print(fit),"Maximum is not unique")
  expect_output(summary(fit),"Maximum is not unique")
  for (fun in list(vcov,confint,bootstrapml))
    expect_error(fun(fit),"unique maximizer",class="univariateML_unsupported")
  selected <- model_select(c(-1,1),"laplace",return="all")
  expect_identical(selected$unique,FALSE)
  expect_identical(selected$certified,attr(fit,"certified"))
})

test_that("ties select existing witnesses and attach their complete set", {
  fit <- mlcauchy(c(-2,2),scale=1)
  witnesses <- attr(fit,"maximizers")
  expect_identical(attr(fit,"certified"),TRUE)
  expect_identical(attr(fit,"unique"),FALSE)
  expect_identical(attr(fit,"fixed"),"scale")
  expect_identical(attr(logLik(fit),"df"),1L)
  expect_identical(unname(coef(fit)),unname(unlist(witnesses[1,names(fit)])))
  expect_equal(length(attr(fit,"maximizer_set")$pieces[[1]]$points), 2L)
  expect_equal(nrow(attr(fit,"candidates")), 2L)
  # Its log likelihood is a point value at the returned coefficients, not a bound.
  expect_equal(as.numeric(logLik(fit)),sum(dcauchy(c(-2,2),coef(fit)[["location"]],1,log=TRUE)),tolerance=1e-14)
  expect_output(print(fit),"Maximum is not unique")
  expect_output(summary(fit),"Maximum is not unique")
  # Proved non-uniqueness with exact witnesses (GED median interval): the
  # midpoint is returned and listed before the two ends.
  expect_warning(fit <- mlged(c(-1, 1), sd = .1, iterlim = 1L),
                 "nu.*lower bound", class = "univariateML_restricted")
  expect_identical(attr(fit,"unique"),FALSE)
  expect_identical(attr(fit,"certified"),TRUE)
  expect_equal(attr(fit,"maximizers")$mean,c(0,-1,1))
  expect_identical(unname(coef(fit)),unname(unlist(attr(fit,"maximizers")[1,names(fit)])))
  expect_equal(as.numeric(logLik(fit)),sum(dged(c(-1,1),coef(fit)[["mean"]],.1,coef(fit)[["nu"]],log=TRUE)),tolerance=1e-12)
  # Witnesses without coefficient accuracy (lst symmetry proof) are not an estimate.
  stop <- tryCatch(mllst(c(-100,-99,0,99,100),df=.5),error=identity)
  expect_s3_class(stop,"univariateML_unresolved")
  expect_equal(nrow(stop$candidates),2L)
})

test_that("stops carry classes, kinds, reasons and limit certification", {
  invalid <- tryCatch(mlnorm(numeric()),error=identity)
  expect_identical(class(invalid),c("univariateML_invalid","univariateML_stop","error","condition"))
  expect_identical(invalid$kind,"invalid")
  expect_identical(invalid$reason,"invalid-input")
  invalid <- tryCatch(mlnorm(c(0,1),sd=-1),error=identity)
  expect_s3_class(invalid,"univariateML_invalid")
  expect_identical(invalid$reason,"invalid-argument")
  free_threshold <- tryCatch(mlgpd(c(1,2),mu=NULL),error=identity)
  expect_s3_class(free_threshold,"univariateML_nomle")
  expect_identical(free_threshold$reason,"unbounded")
  unsupported <- tryCatch(mlgpd(c(1,2),mu=NULL,sigma=1),error=identity)
  expect_s3_class(unsupported,"univariateML_unsupported")
  nomle <- tryCatch(mlnorm(c(1,1)),error=identity)
  expect_s3_class(nomle,"univariateML_nomle")
  expect_identical(nomle$reason,"unbounded")
  limit <- tryCatch(mlnbinom(c(0,1)),error=identity)
  expect_s3_class(limit,"univariateML_limit")
  expect_type(limit$certified,"logical")
  budget <- tryCatch(mlskellam(c(-1e9,0,1e9),iterlim=1),error=identity)
  expect_s3_class(budget,"univariateML_budget")
  numerical <- tryCatch(mlpig(c(0,0,10),iterlim=1),error=identity)
  expect_s3_class(numerical,"univariateML_numerical")
  expect_true(numerical$reason %in% c("no-convergence","evaluation"))
})

test_that("accuracy and unresolved conditions retain their ordered classes and reasons", {
  for (entry in list(
      list(function() mlbinom(c(0,1,1),size=1,pi=0,zero="inflated",tol=1e-20),"tolerance"),
      list(function() mlfoldnorm(c(1,1,1,sqrt(9+4*sqrt(6)))),"conditioning"))) {
    e <- tryCatch(entry[[1]](),error=identity)
    expect_identical(class(e),c(paste0("univariateML_",entry[[2]]),"univariateML_numerical","univariateML_stop","error","condition"))
    expect_identical(e$kind,entry[[2]])
    expect_identical(e$reason,entry[[2]])
  }
  e <- tryCatch(mlcmb(c(6000000,6000000),size=NULL,prob=.5),error=identity)
  expect_identical(class(e),c("univariateML_unresolved","univariateML_stop","error","condition"))
  expect_identical(e$reason,"unresolved")
})

test_that("uncertified limits describe the likelihood margin", {
  x <- c(-20,rep(-.1,10),rep(.1,10),20)
  e <- tryCatch(mlstd(x,mean=0),error=identity)
  expect_s3_class(e,"univariateML_limit")
  expect_identical(e$certified,FALSE)
  expect_match(conditionMessage(e)," No improvement above the likelihood margin was found\\.$")
})

test_that("folded-normal search reports its certification and cardinality separately", {
  x <- c(2.0576829946725703, 2.0576829946725703, 2.7624976490504753)
  fit <- mlfoldnorm(x)
  expect_identical(attr(fit, "certified"), FALSE)
  expect_identical(attr(fit, "unique"), NA)
  expect_identical(attr(mlfoldnorm(x, sigma = 2), "unique"), TRUE)
  expect_null(attr(fit, "maximizer_set"))
  expect_identical(model_select(x, "foldnorm", return = "all")$unique, NA)
  expect_error(vcov(fit), "Uniqueness is undetermined", class = "univariateML_unsupported")
})

test_that("a tie returns its symmetric choice whenever one exists", {
  x <- c(0,1,3,10)
  k <- c(0L,1L,4L,10L)
  # Reflecting the sample reflects the returned location.
  odd <- list(
    list(mllaplace,x,list()),list(mllaplace,x,list(sigma=2)),
    list(mlged,x,list(nu=1)),list(mlged,c(-1,1),list(sd=.1)),
    list(mltlambda,c(0,1),list(sigma=3)),list(mltlambda,c(0,1),list(sigma=3,lambda=2)))
  for (case in odd) {
    f <- suppressWarnings(do.call(case[[1]],c(list(case[[2]]),case[[3]])))
    g <- suppressWarnings(do.call(case[[1]],c(list(-case[[2]]),case[[3]])))
    expect_false(attr(f,"unique"))
    expect_true(attr(f,"certified"))
    expect_identical(unname(coef(f))[1],-unname(coef(g))[1])
    expect_equal(as.numeric(logLik(f)),as.numeric(logLik(g)),tolerance=1e-14)
    expect_false(grepl("arbitrary",attr(f,"outcome_message")))
  }
  expect_identical(mllaplace(x)[["mu"]],2)
  # The middle integer median, the lower of two.
  expect_identical(mldlaplace(k)[["location"]],2)
  expect_identical(mldlaplace(c(1L,3L))[["location"]],2)
  # Skewness is free only where reflection keeps the sample.
  expect_identical(mlst(c(2,2,2),xi=2,omega=1,nu=.5)[["alpha"]],0)
  # Double Pareto reflects on the log scale.
  flat <- mldblpareto(c(1,4,4,64),left_rate=3,right_rate=1)
  inverse <- mldblpareto(1/c(1,4,4,64),left_rate=1,right_rate=3)
  expect_equal(flat[["scale"]],2,tolerance=1e-14)
  expect_equal(inverse[["scale"]],1/2,tolerance=1e-14)
})

test_that("a tie without a symmetric choice returns the first and says so", {
  pairs <- list(
    mlcauchy(c(-4,4),scale=1),
    mlged(c(0,1),sd=1,nu=.5),
    mltriang(c(0,1)),
    mlsn(c(1,0,0,-1,0,0,0)),
    mlsged(rep(2,4),mean=2,sd=3,nu=2.25),
    mlslash(c(-10,10),sigma=1),
    mldblpareto(c(1/1024,.5,.5,2,2,1024)),
    mltlambda(c(0,0),sigma=3,lambda=1.5))
  for (f in pairs) {
    w <- attr(f,"maximizers")[names(f)]
    expect_false(attr(f,"unique"))
    expect_true(attr(f,"certified"))
    expect_identical(do.call(order,unname(as.list(w))),seq_len(nrow(w)))
    expect_identical(unname(coef(f)),unname(unlist(w[1,])))
    expect_match(attr(f,"outcome_message"),"arbitrary")
    expect_error(confint(f),"unique maximizer",class="univariateML_unsupported")
  }
})
