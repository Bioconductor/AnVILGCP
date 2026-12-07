.capture_drs_body <- function(user_project) {
    body <- NULL
    local_mocked_bindings(
        POST = function(url, config, body, encode) {
            body <<- jsonlite::fromJSON(body)
            stop("request captured")
        }
    )
    try(
        .drs_hub_service(
            "drs://example", "https://drshub", .DRS_REQ_FIELDS, "token",
            user_project = user_project
        ),
        silent = TRUE
    )
    body
}

.drs_hub_default_project <- function()
    eval(formals(drs_hub)$user_project)

test_that(".drs_hub_service() sends 'userProject' only when given", {
    expect_false("userProject" %in% names(.capture_drs_body(NULL)))
    expect_identical(.capture_drs_body("my-project")$userProject, "my-project")
})

test_that("drs_hub() default project requires opt-in", {
    withr::local_options(AnVILGCP.gcs_requester_pays_project = NULL)
    withr::local_envvar(
        GCS_REQUESTER_PAYS_PROJECT = NA, GOOGLE_PROJECT = "terra-project"
    )
    ## ambient GOOGLE_PROJECT is never used
    expect_identical(.drs_hub_default_project(), "")

    ## environment variable opt-in
    withr::local_envvar(GCS_REQUESTER_PAYS_PROJECT = "env-project")
    expect_identical(.drs_hub_default_project(), "env-project")

    ## option takes precedence over the environment variable
    withr::local_options(AnVILGCP.gcs_requester_pays_project = "opt-project")
    expect_identical(.drs_hub_default_project(), "opt-project")
})

test_that("drs_hub() validates 'user_project'", {
    expect_identical(drs_hub(character(), user_project = ""), drs_hub())
    for (bad in list(NA_character_, c("a", "b"), 1L))
        expect_error(
            drs_hub(character(), user_project = bad),
            "'user_project' must be NULL or a character\\(1\\) project id"
        )
})

test_that(".drs_user_project_hint() suggests, but does not use, a project", {
    withr::local_envvar(GOOGLE_PROJECT = "terra-project")
    hint <- .drs_user_project_hint()
    expect_match(hint, "no 'user_project' given")
    expect_match(hint, 'user_project = "terra-project"', fixed = TRUE)
    expect_match(
        hint,
        'options(AnVILGCP.gcs_requester_pays_project = "terra-project")',
        fixed = TRUE
    )
    expect_match(hint, "GCS_REQUESTER_PAYS_PROJECT", fixed = TRUE)
})

test_that(".drs_user_project_notify() reports each project once", {
    project <- paste0("test-project-", basename(tempfile()))
    expect_message(.drs_user_project_notify(project), project)
    expect_silent(.drs_user_project_notify(project))
})
