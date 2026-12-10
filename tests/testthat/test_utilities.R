test_that(".api_args works with inputs", {
    expect_error(
        .api_args(pairlist(a = 1, b = 2), list2env(list(a = 100))),
    )
    expect_identical(
        .api_args(pairlist(a = 1, b = 2), list2env(list(a = 100, b = 200))),
        list(a = 100, b = 200)
    )
    expect_identical(
        .api_args(
            pairlist(a = 1, b = 2), list2env(list(a = 100, b = 200, c = 300))
        ),
        list(a = 100, b = 200)
    )
})

test_that(".api_body works with inputs", {
    expect_identical(
        .api_body(
            pairlist(a = 1, .__body__ = list(a = 1)),
            .__body__= list(a = 100, b = NULL)
        ),
        list(a = 100)
    )
    expect_error(
        .api_body(
            pairlist(a = 1, .__body__ = list(a = 1)),
            b = 100,
            .__body__= list(a = 100, b = NULL)
        )
    )
    expect_error(
        .api_body(
            pairlist(a = 1, .__body__ = list(a = 1)),
            .__body__= list(c = 3)
        )
    )
    expect_error(
        .api_body(
            pairlist(a = 1, .__body__ = list(a = 1)),
            a = 100,
            .__body__= list(a = 100)
        ),
        "duplicate values.*"
    )
    expect_identical(
        .api_body(
            pairlist(a = 1, .__body__ = list(a = NULL)),
            .__body__= list(a = NULL)
        ),
        structure(list(), names = character(0L))
    )
})

test_that(".get_content_type works", {
    expect_identical(
        .get_content_type(list(consumes = "application/json")),
        httr::content_type("application/json")
    )
    expect_identical(
        .get_content_type(list(consumes = NULL)),
        httr::content_type("application/json")
    )
})

test_that(".get_accept works", {
    expect_identical(
        .get_accept(list(produces = "application/json")),
        httr::accept("*/*")
    )
    expect_identical(
        .get_accept(list(produces = "*/*")),
        httr::accept("*/*")
    )
    expect_identical(
        .get_accept(list(produces = NULL)),
        httr::accept("*/*")
    )
})

test_that(".api_is_message_body_parameter works", {
    expect_true(
        .api_is_message_body_parameter(
            list(parameters = list(list(`in` = "body")))
        )
    )
    expect_true(
        .api_is_message_body_parameter(
            list(parameters = list(list(`in` = "formData")))
        )
    )
    expect_false(
        .api_is_message_body_parameter(
            list(parameters = list(list(`in` = "not")))
        )
    )
})

test_that("other helpers work", {
    expect_identical(
        .get_config(list(config = list(a = 1, b = 2))),
        list(a = 1, b = 2)
    )
})

test_that(".default_user_agent follows the httr2 style", {
    ua <- .default_user_agent()
    expect_type(ua, "character")
    expect_length(ua, 1L)
    expect_match(
        ua,
        "^rapiclient/[0-9.-]+ httr/[0-9.-]+ r-curl/[0-9.-]+ libcurl/\\S+$"
    )
    expect_match(
        ua, paste0("rapiclient/", utils::packageVersion("rapiclient")),
        fixed = TRUE
    )
})

test_that(".get_config adds a user agent that user settings override", {
    config <- .get_config(list(config = NULL))
    expect_s3_class(config, "request")
    expect_identical(config[["options"]][["useragent"]], .default_user_agent())

    config <- .get_config(list(config = httr::user_agent("my-agent")))
    expect_identical(config[["options"]][["useragent"]], "my-agent")

    config <- .get_config(list(config = httr::config(verbose = TRUE)))
    expect_identical(config[["options"]][["useragent"]], .default_user_agent())
    expect_true(config[["options"]][["verbose"]])
})
