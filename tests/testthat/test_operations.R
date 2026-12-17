test_that("API info, swagger, etc. elements are checked", {
    with_mocked_bindings(
        fetch_content = function(...) { "" },
        read_api_json = function(...) {
            list(swagger = NULL, info = TRUE, paths = "ok")
        },
        expect_warning(
            get_api(
                "https://www.example.com/swagger.json"
            ),
            "Missing Swagger Specification version"
        )
    )

    with_mocked_bindings(
        fetch_content = function(...) { "" },
        read_api_json = function(...) {
            list(info = NULL, swagger = TRUE, paths = "ok")
        },
        expect_warning(
            get_api(
                "https://www.example.com/swagger.json"
            ),
            "Missing Specification Info"
        )
    )

    with_mocked_bindings(
        fetch_content = function(...) { "" },
        read_api_json = function(...) {
            list(info = TRUE, swagger = TRUE, paths = NULL)
        },
        expect_warning(
            get_api(
                "https://www.example.com/swagger.json"
            ),
            "There is no paths element in the API specification"
        )
    )

    with_mocked_bindings(
        fetch_content = function(...) { "" },
        read_api_json = function(...) {
            list(info = TRUE, swagger = TRUE, paths = "ok")
        },
        expect_identical(
            get_api(
                "https://www.example.com:443/swagger.json"
            )$host,
            "www.example.com:443"
        )
    )

    with_mocked_bindings(
        fetch_content = function(...) { "" },
        read_api_json = function(...) {
            list(info = TRUE, swagger = TRUE, paths = "ok")
        },
        expect_error(
            get_api(
                "https://www.example.com:443/swagger.json",
                config = "bad"
            ),
            "'config' must be NULL or an instance of httr::config()"
        )
    )
})

test_that("get_message_body prints log", {
    old <- getOption("rapiclient.log_request")
    oldfile <- getOption("rapiclient.log_request_path")
    writefile <- "temp_rapiclient_log.json"
    options(
        rapiclient.log_request = TRUE,
        rapiclient.log_request_path = writefile
    )
    on.exit(options(rapiclient.log_request = old))
    on.exit(options(rapiclient.log_request_path = oldfile), add = TRUE)
    get_message_body(
        list(parameters = list(list(`in` = "body", name = "param1"))),
        list(param1 = "ok")
    )
    expect_true(file.exists(writefile))
    expect_identical(
        readLines(writefile),
        "\"ok\" "
    )
    file.remove(writefile)
})

test_that("*_for_status works", {
    response <- structure(
        list(
            url = "https://petstore.swagger.io/v2/pet/findByStatus",
            status_code = 400L,
            headers = structure(
                list(
                    `content-type` = "application/json"
                ), class = c("insensitive", "list")
            ),
            content = raw(0L)
        ), class = "response"
    )
    expect_error(
        content_or_stop(response),
        "Bad Request \\(HTTP 400\\)\\."
    )

    response <- structure(
        list(
            url = "https://petstore.swagger.io/v2/pet/findByStatus",
            status_code = 300L,
            headers = structure(
                list(
                    `content-type` = "application/json"
                ), class = c("insensitive", "list")
            ),
            content = raw(0L)
        ), class = "response"
    )
    expect_warning(
        content_or_warning(response),
        "Multiple Choices \\(HTTP 300\\)\\."
    )

    response <- structure(
        list(
            url = "https://petstore.swagger.io/v2/pet/findByStatus",
            status_code = 200L,
            headers = structure(
                list(
                    `content-type` = "application/json"
                ), class = c("insensitive", "list")
            ),
            content = raw(0L)
        ), class = "response"
    )
    expect_message(
        content_or_message(response),
        "OK \\(HTTP 200\\)\\."
    )

    dat <- list(id = 123L, name = "fluffy", status = "sold")
    response <- structure(
        list(
            url = "https://petstore.swagger.io/v2/pet/findByStatus",
            status_code = 200L,
            headers = structure(
                list(
                    `content-type` = "application/json"
                ), class = c("insensitive", "list")
            ),
            content = charToRaw(
                as.character(
                    jsonlite::toJSON(dat, auto_unbox = TRUE)
                )
            )
        ), class = "response"
    )
    expect_identical(
        content_or_stop(response),
        dat
    )
    expect_identical(
        content_or_warning(response),
        dat
    )
    ## message_for_status converts to NULL
    expect_identical(
        content_or_message(response),
        NULL
    )

    response <- 200L
    expect_identical(
        content_or_stop(response),
        200L
    )
    expect_identical(
        content_or_warning(response),
        200L
    )
    expect_message(
        content_or_message(response),
        "OK \\(HTTP 200\\)\\."
    )
})

test_that("get_operation_definitions works", {
    api <- list(paths = list(`/api/v1/namespaces` = list(
        get = list(
            parameters  = list(list(
                uniqueItems = TRUE,
                type = "boolean",
                description =
                    "allowWatchBookmarks requests watch events",
                name = "allowWatchBookmarks",
                `in` = "query"
            ))
        ),
        parameters = list(
            list(
                uniqueItems = TRUE, type = "string",
                description = "If 'true', then the output is pretty printed.",
                name = "pretty", `in` = "query"
            )
        )
    )))
    ops <- get_operation_definitions(api, path = "/api/v1/namespaces")
    expect_identical(
        length(ops$api_v1_namespaces$parameters), 2L
    )
    expect_identical(
        ops,
        list(
            api_v1_namespaces =
                list(parameters = list(
                    list(
                        uniqueItems = TRUE,
                        type = "boolean",
                        description =
                            "allowWatchBookmarks requests watch events",
                        name = "allowWatchBookmarks",
                        `in` = "query"
                    ),
                    list(
                        uniqueItems = TRUE,
                        type = "string",
                        description =
                            "If 'true', then the output is pretty printed.",
                        name = "pretty",
                        `in` = "query"
                    )
                ),
            path = "/api/v1/namespaces",
            action = "get",
            operationId = "api_v1_namespaces")
        )
    )
})



test_that("build_op_url formats numeric parameters without scientific notation", {
    api <- list(schemes = "https", host = "example.org", basePath = "/v1")
    op_def <- list(
        path = "/patent/{patent_number}/",
        parameters = list(
            list(name = "patent_number", `in` = "path"),
            list(name = "size", `in` = "query"),
            list(name = "ratio", `in` = "query")
        )
    )
    expected <- "https://example.org/v1/patent/10000000/?size=100000&ratio=0.25"
    for (value in list("10000000", 10000000, 10000000L)) {
        expect_identical(
            build_op_url(
                api, NULL, NULL, NULL, op_def,
                list(patent_number = value, size = 1e5, ratio = 0.25)
            ),
            expected
        )
    }
    ## path values are substituted literally, not as regex replacements
    expect_identical(
        build_op_url(
            api, NULL, NULL, NULL, op_def, list(patent_number = "a\\1b")
        ),
        "https://example.org/v1/patent/a\\1b/"
    )
})

test_that("get_operation_definitions merges path and operation parameters", {
    id_param <- list(name = "id", `in` = "path", required = TRUE)
    make_api <- function(path_params, op_params) {
        list(
            parameters = list(
                limit = list(name = "limit", `in` = "query", type = "integer")
            ),
            paths = list(`/items/{id}` = list(
                parameters = path_params,
                get = list(operationId = "getItem", parameters = op_params)
            ))
        )
    }
    param_ids <- function(api) {
        params <- get_operation_definitions(api)[["getItem"]][["parameters"]]
        vapply(params, function(p) paste(p[["name"]], p[["in"]]), "")
    }

    ## operation parameter overrides path parameter of same name and location
    api <- make_api(
        list(id_param, list(name = "q", `in` = "query", description = "path")),
        list(list(name = "q", `in` = "query", description = "operation"))
    )
    params <- get_operation_definitions(api)[["getItem"]][["parameters"]]
    expect_identical(param_ids(api), c("q query", "id path"))
    expect_identical(params[[1L]][["description"]], "operation")

    ## same name in a different location is a different parameter
    api <- make_api(
        list(id_param, list(name = "token", `in` = "header")),
        list(list(name = "token", `in` = "query"))
    )
    expect_identical(param_ids(api), c("token query", "id path", "token header"))

    ## references are resolved at either level before merging
    api <- make_api(
        list(id_param, list(`$ref` = "#/parameters/limit")),
        list(list(name = "x", `in` = "query"))
    )
    expect_identical(param_ids(api), c("x query", "id path", "limit query"))
    api <- make_api(
        list(id_param, list(name = "limit", `in` = "query", type = "string")),
        list(list(`$ref` = "#/parameters/limit"))
    )
    params <- get_operation_definitions(api)[["getItem"]][["parameters"]]
    expect_identical(param_ids(api), c("limit query", "id path"))
    expect_identical(params[[1L]][["type"]], "integer")
})
