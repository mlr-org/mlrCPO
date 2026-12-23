
context("cpo affect subset")

test_that("right columns are selected by affect.*", {

  expect.cpo = makeCPOExtended("testvalue", .par.set = makeParamSet(makeUntypedLearnerParam("equand")), .dataformat = "df.all", cpo.trafo = {
    expect_equal(data, equand) ; control = 0 ; data }, cpo.retrafo = { expect_equal(data, equand) ; data })

  iris %>>% expect.cpo(equand = iris[c(2, 1, 3, 5)], affect.type = "factor", affect.index = c(2, 1), affect.names = c("Petal.Length", "Sepal.Width"))

  iris %>>% expect.cpo(equand = iris[c("Sepal.Width", "Petal.Width")], affect.pattern = "Width")

  expect_error(iris %>>% expect.cpo(equand = "test", affect.name = "nosuchcol"), "not found.*nosuchcol")

  expect_error(iris %>>% expect.cpo(equand = "test", affect.index = 1000), "undefined columns selected")

  iris %>>% expect.cpo(equand = iris[4], affect.type = "factor", affect.index = c(2, 1), affect.names = c("Petal.Length", "Sepal.Width"), affect.invert = TRUE)
})

test_that("nonincreasing index ordering doesn't break things", {

  for (split in c("task", "no", "target", "most", "all", "factor", "onlyfactor", "ordered", "numeric")) {

    dstrans = datasplitToDataformat(split)



    cpo = makeCPOExtended("testorder", .dataformat = dstrans$dataformat, .dataformat.factor.with.ordered = dstrans$dataformat.factor.with.ordered,
      cpo.trafo = { control = 0 ; data }, cpo.retrafo = { data })(affect.index = c(4, 3), affect.name = c("F3", "N1"))

    trafod = cpo.df5 %>>% cpo
    expect_equal(cpo.df5 %>>% retrafo(trafod), cpo.df5)
    expect_equal(getTaskData(cpo.df5c %>>% retrafo(trafod)), cpo.df5)
    retrafo(trafod) = NULL
    expect_equal(trafod, cpo.df5)

    trafod = cpo.df5c %>>% cpo
    expect_equal(cpo.df5 %>>% retrafo(trafod), cpo.df5)
    expect_equal(getTaskData(cpo.df5c %>>% retrafo(trafod)), cpo.df5)
    retrafo(trafod) = NULL
    expect_equal(getTaskData(trafod), cpo.df5)

    if (split %in% c("target", "factor", "onlyfactor", "ordered", "numeric")) {
      cpo = makeCPOExtended("testorder", .dataformat = dstrans$dataformat, .dataformat.factor.with.ordered = dstrans$dataformat.factor.with.ordered,
        cpo.trafo = { control = 0 ; names(data)[1] = "XX" ; data },
        cpo.retrafo = { names(data)[1] = "XX" ; data })(affect.index = c(4, 3), affect.name = c("F3", "N1"))
    } else if (split == "no") {
      cpo = makeCPOExtended("testorder", .dataformat = dstrans$dataformat, .dataformat.factor.with.ordered = dstrans$dataformat.factor.with.ordered,
        cpo.trafo = { control = 0 ; names(data)[1 + identical(target, names(data)[1])] = "XX" ; data },
        cpo.retrafo = { names(data)[1] = "XX" ; data })(affect.index = c(4, 3), affect.name = c("F3", "N1"))

    } else if (split == "task") {
      cpo = makeCPOExtended("testorder", .dataformat = dstrans$dataformat, .dataformat.factor.with.ordered = dstrans$dataformat.factor.with.ordered,
        cpo.trafo = { control = 0 ; td = getTaskData(data) ;
        names(td)[1 + identical(names(td)[1], target)] = "XX" ; changeData(data, td) },
        cpo.retrafo = { names(data)[1] = "XX" ; data })(affect.index = c(4, 3), affect.name = c("F3", "N1"))
    } else {
      cpo = makeCPOExtended("testorder", .dataformat = dstrans$dataformat, .dataformat.factor.with.ordered = dstrans$dataformat.factor.with.ordered,
        cpo.trafo = { control = 0 ; names(data$numeric)[1] = "XX" ; data },
        cpo.retrafo = { names(data$numeric)[1] = "XX" ; data })(affect.index = c(4, 3), affect.name = c("F3", "N1"))

    }

    trafod = cpo.df5 %>>% cpo

    exp.names = names(cpo.df5)
    targetidx = switch(split,
      task = 4,
      no = 4,
      target = 4,
      factor = 3,
      onlyfactor = 2,
      numeric = 4,
      ordered = 3,
      most = 4,
      all = 4)
    exp.names[targetidx] = "XX"

    expect_set_equal(names(cpo.df5 %>>% retrafo(trafod)), exp.names)
    expect_set_equal(names(getTaskData(cpo.df5c %>>% retrafo(trafod))), exp.names)
    retrafo(trafod) = NULL
    expect_set_equal(names(trafod), exp.names)

    trafod = cpo.df5c %>>% cpo
    expect_set_equal(names(cpo.df5 %>>% retrafo(trafod)), exp.names)
    expect_set_equal(names(getTaskData(cpo.df5c %>>% retrafo(trafod))), exp.names)
    retrafo(trafod) = NULL
    expect_set_equal(names(getTaskData(trafod)), exp.names)
  }

})

test_that("selected columns get through", {

  for (split in c("task", "no", "target", "most", "all", "factor", "onlyfactor", "ordered", "numeric")) {
    dstrans = datasplitToDataformat(split)
    cpo = makeCPOExtended("testpresent", .dataformat = dstrans$dataformat, .dataformat.factor.with.ordered = dstrans$dataformat.factor.with.ordered,
      cpo.trafo = {
      control = 0
      switch(split,
        task = expect_equal(getTaskData(data), cpo.df5[c("N1", "F1", "O1")]),
        no = expect_equal(data, cpo.df5[c("N1", "F1", "O1")]),
        target = expect_equal(data, cpo.df5[c("N1", "O1")]),
        most = expect_equal(list(data$numeric, data$factor), list(cpo.df5["N1"], cpo.df5["O1"])),
        all = expect_equal(list(data$numeric, data$ordered), list(cpo.df5["N1"], cpo.df5["O1"])),
        factor = expect_equal(data, cpo.df5["O1"]),
        onlyfactor = expect_identical(data, cpo.df5[character(0)], label = "test"),
        ordered = expect_equal(data, cpo.df5["O1"]),
        numeric = expect_equal(data, cpo.df5["N1"]),
        stop("error"))
      data
    }, cpo.retrafo = {
      switch(split,
        task = expect_equal(data, cpo.df5[c("N1", "O1")]),
        no = expect_equal(data, cpo.df5[c("N1", "O1")]),
        target = expect_equal(data, cpo.df5[c("N1", "O1")]),
        most = expect_equal(list(data$numeric, data$factor), list(cpo.df5["N1"], cpo.df5["O1"])),
        all = expect_equal(list(data$numeric, data$ordered), list(cpo.df5["N1"], cpo.df5["O1"])),
        factor = expect_equal(data, cpo.df5["O1"]),
        onlyfactor = expect_identical(data, cpo.df5[character(0)], label = "test"),
        ordered = expect_equal(data, cpo.df5["O1"]),
        numeric = expect_equal(data, cpo.df5["N1"]),
        stop("error"))
      data
    })(affect.pattern = "1$")

    cpo.df5 %>>% retrafo(cpo.df5c %>>% cpo)
  }


})

test_that("empty affect selection and empty data work across all dataformats", {

  for (split in c("task", "no", "target", "most", "all", "factor", "onlyfactor", "ordered", "numeric")) {
    dstrans = datasplitToDataformat(split)
    cpo = makeCPOExtended("testempty", .dataformat = dstrans$dataformat,
      .dataformat.factor.with.ordered = dstrans$dataformat.factor.with.ordered,
      cpo.trafo = {
        control = 0
        data
      }, cpo.retrafo = {
        data
      })(affect.type = character(0))

    trafod = cpo.df5 %>>% cpo
    expect_equal(cpo.df5 %>>% retrafo(trafod), cpo.df5)
    expect_equal(getTaskData(cpo.df5c %>>% retrafo(trafod)), cpo.df5)
    retrafo(trafod) = NULL
    expect_equal(trafod, cpo.df5)

    trafod = cpo.df5c %>>% cpo
    expect_equal(cpo.df5 %>>% retrafo(trafod), cpo.df5)
    expect_equal(cpo.df5[setdiff(names(cpo.df5), "F1")] %>>% retrafo(trafod), cpo.df5[setdiff(names(cpo.df5), "F1")])
    expect_equal(getTaskData(cpo.df5c %>>% retrafo(trafod)), cpo.df5)
    retrafo(trafod) = NULL
    expect_equal(getTaskData(trafod), cpo.df5)

    empty.df = data.frame()
    empty.trafod = empty.df %>>% cpo
    expect_equal(empty.df %>>% retrafo(empty.trafod), empty.df)
    retrafo(empty.trafod) = NULL
    expect_equal(empty.trafod, empty.df)

    zero.row.df = iris[0, ]
    zero.row.trafod = zero.row.df %>>% cpo
    expect_equal(zero.row.df %>>% retrafo(zero.row.trafod), zero.row.df)
    retrafo(zero.row.trafod) = NULL
    expect_equal(zero.row.trafod, zero.row.df)
  }

  scaled.task = iris.task %>>% cpoScale(affect.type = "factor")
  expect_equal(getTaskData(iris.task %>>% retrafo(scaled.task)), iris)
  retrafo(scaled.task) = NULL
  expect_equal(getTaskData(scaled.task), iris)

  scaled.df = iris %>>% cpoScale(affect.type = "ordered")
  expect_equal(iris %>>% retrafo(scaled.df), iris)
  retrafo(scaled.df) = NULL
  expect_equal(scaled.df, iris)
})
