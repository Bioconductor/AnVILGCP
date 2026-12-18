test_that(".avworkspace_acl_updates() builds a JSON array of updates", {
    updates <- .avworkspace_acl_updates(
        c("a@example.org", "b@example.org"), "OWNER"
    )
    expect_length(updates, 2L)
    expect_identical(names(updates[[1]]), c("email", "accessLevel"))
    json <- jsonlite::toJSON(updates)
    expect_identical(
        as.character(json),
        paste0(
            '[{"email":"a@example.org","accessLevel":"OWNER"},',
            '{"email":"b@example.org","accessLevel":"OWNER"}]'
        )
    )

    updates <- .avworkspace_acl_updates(
        "a@example.org", "WRITER", can_share = TRUE, can_compute = FALSE
    )
    expect_identical(
        as.character(jsonlite::toJSON(updates)),
        paste0(
            '[{"email":"a@example.org","accessLevel":"WRITER",',
            '"canShare":true,"canCompute":false}]'
        )
    )
})

test_that(".avworkspace_share_status() reports status by email", {
    content <- list(
        usersUpdated = list(list(subjectId = "1", accessLevel = "OWNER")),
        invitesSent = list(list(email = "B@example.org")),
        invitesUpdated = list(),
        usersNotFound = list(list(email = "c@example.org"))
    )
    email <- c("a@example.org", "b@example.org", "c@example.org")
    expect_identical(
        .avworkspace_share_status(email, "OWNER", content),
        tibble::tibble(
            email = email,
            accessLevel = "OWNER",
            status = c("updated", "invited", "not found")
        )
    )
})

test_that("avworkspace_share() validates arguments", {
    expect_error(
        avworkspace_share(character(), namespace = "ns", name = "nm"),
        "'email' must be a character vector"
    )
    expect_error(
        avworkspace_share(
            c("a@example.org", "A@example.org"), namespace = "ns", name = "nm"
        ),
        "'email' must be a character vector"
    )
    expect_error(
        avworkspace_share(
            "a@example.org", access = "READER", can_compute = TRUE,
            namespace = "ns", name = "nm"
        ),
        "'can_compute = TRUE' is not allowed"
    )
    for (value in list(c(TRUE, FALSE), "yes", NA_integer_, logical())) {
        expect_error(
            avworkspace_share(
                "a@example.org", can_share = value,
                namespace = "ns", name = "nm"
            ),
            "'can_share' must be TRUE, FALSE, or NA"
        )
        expect_error(
            avworkspace_share(
                "a@example.org", can_compute = value,
                namespace = "ns", name = "nm"
            ),
            "'can_compute' must be TRUE, FALSE, or NA"
        )
    }
    expect_error(
        avworkspace_share("a@example.org", access = "ADMIN",
            namespace = "ns", name = "nm"),
        "'arg' should be one of"
    )
})

test_that("avworkspace_share() sends updates and warns on unknown users", {
    sent <- NULL
    local_mocked_bindings(
        .avworkspace_signed_in_account = function() character(),
        .avworkspace_acl_update = function(namespace, name, updates, invite) {
            sent <<- list(
                namespace = namespace, name = name,
                updates = updates, invite = invite
            )
            structure(list(), class = "mock_response")
        },
        avstop_for_status = function(response, op) invisible(TRUE),
        content = function(response) list(
            usersNotFound = list(list(email = "b@example.org"))
        )
    )
    expect_warning(
        result <- avworkspace_share(
            c("a@example.org", "b@example.org"), access = "OWNER",
            namespace = "ns", name = "nm"
        ),
        "not registered with AnVIL.*b@example.org"
    )
    expect_identical(sent[["namespace"]], "ns")
    expect_identical(sent[["name"]], "nm")
    expect_false(sent[["invite"]])
    expect_length(sent[["updates"]], 2L)
    expect_identical(result[["status"]], c("updated", "not found"))
})

test_that("avworkspace_share() explains permission errors", {
    local_mocked_bindings(
        .avworkspace_signed_in_account = function() character(),
        .avworkspace_acl_update = function(namespace, name, updates, invite)
            structure(list(), class = "mock_response"),
        avstop_for_status = function(response, op)
            stop("'avworkspace_share' failed:\n  Forbidden (HTTP 403).",
                call. = FALSE),
        status_code = function(response) 403L
    )
    expect_error(
        avworkspace_share(
            "a@example.org", access = "OWNER", namespace = "ns", name = "nm"
        ),
        paste0(
            "HTTP 403.*granting 'OWNER' access to workspace 'ns/nm' ",
            "requires 'OWNER' access\n"
        )
    )
    expect_error(
        avworkspace_share(
            "a@example.org", access = "WRITER", namespace = "ns", name = "nm"
        ),
        "requires 'OWNER' access, or 'Can share' permission,"
    )
})

test_that("avworkspace_share() passes other errors through", {
    local_mocked_bindings(
        .avworkspace_signed_in_account = function() character(),
        .avworkspace_acl_update = function(namespace, name, updates, invite)
            structure(list(), class = "mock_response"),
        avstop_for_status = function(response, op)
            stop("'avworkspace_share' failed:\n  Not Found (HTTP 404).",
                call. = FALSE),
        status_code = function(response) 404L
    )
    err <- expect_error(
        avworkspace_share("a@example.org", namespace = "ns", name = "nm"),
        "HTTP 404"
    )
    expect_false(grepl("granting", conditionMessage(err)))
})

test_that("avworkspace_share() refuses the signed-in account", {
    local_mocked_bindings(
        .avworkspace_signed_in_account = function() "Me@example.org",
        .avworkspace_acl_update = function(...)
            stop("request should not be sent")
    )
    expect_error(
        avworkspace_share(
            c("other@example.org", "me@example.org"), access = "NO ACCESS",
            namespace = "ns", name = "nm"
        ),
        paste0(
            "cannot change the access of 'me@example.org', the signed-in ",
            "account.*does not allow changing your own access to ",
            "workspace 'ns/nm'"
        )
    )
})

test_that("avworkspace_share() explains AnVIL's self-change refusal", {
    local_mocked_bindings(
        .avworkspace_signed_in_account = function() character(),
        .avworkspace_acl_update = function(namespace, name, updates, invite)
            structure(list(), class = "mock_response"),
        avstop_for_status = function(response, op)
            stop(
                "'avworkspace_share' failed:\n  Bad Request (HTTP 400).",
                "\n  you may not change your own permissions",
                call. = FALSE
            ),
        status_code = function(response) 400L
    )
    err <- expect_error(
        avworkspace_share(
            "a@example.org", access = "NO ACCESS",
            namespace = "ns", name = "nm"
        ),
        "own permissions.*does not allow changing your own access"
    )
    expect_false(grepl("requires 'OWNER'", conditionMessage(err)))
})
