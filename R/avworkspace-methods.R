#' @name avworkspace-methods
#'
#' @title AnVIL Workspace GCP methods
#'
#' @description `avworkspace_namespace()` and `avworkspace_name()` are utiliity
#'   functions to retrieve workspace namespace and name from environment
#'   variables or interfaces usually available in AnVIL notebooks or RStudio
#'   sessions. `avworkspace()` provides a convenient way to specify workspace
#'   namespace and name in a single command. `avworkspace_clone()` clones
#'   (copies) an existing workspace, possibly into a new namespace (billing
#'   account).
#'
#' @details `avworkspace_namespace()` is the billing account. If the
#'     `namespace=` argument is not provided, try `gcloud_project()`,
#'     and if that fails try `Sys.getenv("WORKSPACE_NAMESPACE")`.
#'
#' `avworkspace_name()` is the name of the workspace as it appears in
#' \url{https://app.terra.bio/#workspaces}. If not provided,
#' `avworkspace_name()` tries to use `Sys.getenv("WORKSPACE_NAME")`.
#'
#' Namespace and name values are cached across sessions, so explicitly
#' providing `avworkspace_name*()` is required at most once per
#' session. Revert to system settings with arguments `NA`.
#'
#' @inheritParams gcp-methods
#' @inheritParams avdata
#'
#' @param warn logical(1) when `TRUE` (default), generate a warning
#'     when the workspace namespace or name cannot be determined.
#'
#' @param workspace when present, a `character(1)` providing the
#'     concatenated namespace and name, e.g.,
#'     `"bioconductor-rpci-anvil/Bioconductor-Package-AnVIL"`
#'
#' @return `avworkspace_namespace()`, and `avworkspace_name()` return
#'     `character(1)` identifiers. `avworkspace()` returns the
#'     character(1) concatenated namespace and name. The value
#'     returned by `avworkspace_name()` will be percent-encoded (e.g.,
#'     spaces `" "` replaced by `"%20"`).
#'
#' @include gcp-class.R
#'
#' @examples
#' if (has_avworkspace(platform = gcp())) {
#'     avworkspaces()
#'     avworkspace_namespace()
#'     avworkspace_name()
#'     avworkspace()
#' }
NULL

# avworkspaces ------------------------------------------------------------

#' @describeIn avworkspace-methods list workspaces in the current project as a
#'   tibble
#'
#' @importFrom AnVILBase avworkspaces
#' @exportMethod avworkspaces
setMethod(
    "avworkspaces",
    signature = c(platform = "gcp"),
    definition = function(
        ...,
        platform = cloud_platform()
    ) {
        checkInstalled("AnVIL")
        response <- AnVIL::Rawls()$listWorkspaces()
        avstop_for_status(response, "avworkspaces")

        AnVILBase::flatten(response) |>
            AnVILBase::avworkspaces_clean()
    }
)

# avworkspace_namespace ---------------------------------------------------

#' @describeIn avworkspace-methods Get or set the namespace of the current
#'   workspace
#'
#' @importFrom AnVILBase avworkspace_namespace
#' @exportMethod avworkspace_namespace
setMethod(
    "avworkspace_namespace",
    signature = c(platform = "gcp"),
    definition = function(
        namespace = NULL,
        warn = TRUE,
        ...,
        platform = cloud_platform()
    ) {
        namespace <- .avworkspace(
            "avworkspace_namespace", "NAMESPACE", namespace, warn = FALSE
        )
        if (!nzchar(namespace)) {
            namespace <- tryCatch({
                GCPtools::gcloud_project()
            }, error = function(e) {
                NULL
            })
            namespace <- .avworkspace(
                "avworkspace_namespace", "NAMESPACE", namespace, warn = warn
            )
        }
        namespace
    }
)

# avworkspace_name --------------------------------------------------------

#' @describeIn avworkspace-methods Get or set the name of the current workspace
#'
#' @importFrom AnVILBase avworkspace_name
#' @importFrom utils URLencode
#'
#' @exportMethod avworkspace_name
setMethod(
    "avworkspace_name",
    signature = c(platform = "gcp"),
    definition = function(
        name = NULL,
        warn = TRUE,
        ...,
        platform = cloud_platform()
    ) {
        value <- .avworkspace("avworkspace_name", "NAME", name, warn = warn)
        URLencode(value)
    }
)

# avworkspace -------------------------------------------------------------

#' @describeIn avworkspace-methods Get the current workspace namespace and name
#'   combination
#'
#' @importFrom AnVILBase avworkspace
#' @exportMethod avworkspace
setMethod(
    "avworkspace",
    signature = c(platform = "gcp"),
    definition = function(workspace = NULL, ..., platform = cloud_platform())
    {
        stopifnot(
            `'workspace' must be NULL or of the form 'namespace/name'` =
                is.null(workspace) || .is_workspace(workspace)
        )
        if (!is.null(workspace)) {
            wkspc <- strsplit(workspace, "/")[[1]]
            avworkspace_namespace(wkspc[[1]])
            avworkspace_name(wkspc[[2]])
        }
        paste0(avworkspace_namespace(), "/", avworkspace_name())
    }
)

# avworkspace_clone -------------------------------------------------------

#' @describeIn avworkspace-methods Clone the current workspace
#'
#' @param to_namespace character(1) workspace (billing account) in
#'     which to make the clone.
#'
#' @param to_name character(1) name of the cloned workspace.
#'
#' @param storage_region character(1) region (NO multi-region, except the
#'   default) in which bucket attached to the workspace should be created.
#'
#' @param bucket_location character(1) DEFUNCT; use `storage_region` instead.
#'   Region (NO multi-region, except the default) in which bucket attached to
#'   the workspace should be created.
#'
#' @return `avworkspace_clone()` returns the namespace and name, in
#'     the format `namespace/name`, of the cloned workspace.
#'
#'
#' @importFrom AnVILBase avworkspace_clone avstop_for_status
#' @exportMethod avworkspace_clone
setMethod("avworkspace_clone",
    signature = c(platform = "gcp"),
    definition = function(
        namespace = avworkspace_namespace(),
        name = avworkspace_name(),
        to_namespace = namespace,
        to_name,
        storage_region = "US",
        bucket_location,
        ...,
        platform = cloud_platform()
    ) {

        stopifnot(
            isScalarCharacter(namespace),
            isScalarCharacter(name),
            isScalarCharacter(to_namespace),
            isScalarCharacter(to_name),
            isScalarCharacter(storage_region) ||
                isScalarCharacter(bucket_location),
            `source and destination 'namespace/name' must be different` =
                !identical(namespace, to_namespace) || !identical(name, to_name)
        )

        if (!missing(bucket_location))
            .Defunct(
                new = "storage_region =",
                package = "AnVILGCP",
                msg = c(
                    "argument 'bucket_location' is defunct; ",
                    "use 'storage_region' instead"
                )
            )
        checkInstalled("AnVIL")
        response <- AnVIL::Terra()$cloneWorkspace(
            workspaceNamespace = namespace,
            workspaceName = URLencode(name),
            .__body__ = list(
                attributes = setNames(list(), character()),  # json '{}'
                bucketLocation = storage_region,
                copyFilesWithPrefix = "notebooks/",
                namespace = to_namespace,
                name = URLencode(to_name)
            )
        )
        avstop_for_status(response, "avworkspace_clone")

        paste(to_namespace, to_name, sep = "/")
    }
)

# avworkspace_share -------------------------------------------------------

#' @name avworkspace_share
#'
#' @title Share an AnVIL workspace with other users
#'
#' @description `avworkspace_share()` grants (or revokes) access to a
#'     workspace for one or more users or groups, as the 'Share' dialog
#'     in the Terra interface does. Use it with `avworkspaces()` to
#'     share several workspaces at once.
#'
#' @details Sharing requires `OWNER` access to the workspace, or
#'     `canShare` permission when granting `READER` or `WRITER`
#'     access. Your access level is not checked before the request;
#'     a request without the required access fails with an error
#'     describing the access needed.
#'
#'     AnVIL does not allow changing your own access, so `email`
#'     cannot include the account `gcloud` is signed in to. To remove
#'     yourself from a workspace, e.g., after moving to a new account,
#'     run `avworkspace_share()` signed in as another owner.
#'
#'     Adding an owner does not transfer ownership: existing owners
#'     keep their access. Use `access = "NO ACCESS"` to remove a user,
#'     e.g., to remove yourself after adding a new owner. A workspace
#'     always needs at least one owner.
#'
#'     Workspace access does not include access to the workspace's
#'     billing project, which is managed separately.
#'
#' @param email `character()` email addresses of the users or groups
#'     whose access is changed, not including your own.
#'
#' @param access `character(1)` access level to grant: one of
#'     `"READER"` (default), `"WRITER"`, `"OWNER"`, or `"NO ACCESS"`.
#'
#' @param can_share `logical(1)` whether `email` can share the
#'     workspace with others; only meaningful for `READER` and
#'     `WRITER` access. `NA` (default) uses the AnVIL default, `FALSE`.
#'
#' @param can_compute `logical(1)` whether `email` can launch compute
#'     (e.g., workflows) in the workspace; cannot be `TRUE` for
#'     `READER` access. `NA` (default) uses the AnVIL default, `FALSE`
#'     for readers and `TRUE` otherwise.
#'
#' @param invite `logical(1)` when `TRUE`, email an invitation to
#'     addresses not registered with AnVIL. When `FALSE` (default),
#'     such addresses are reported with a warning and not added.
#'
#' @param namespace `character(1)` workspace namespace (billing
#'     project); default `avworkspace_namespace()`.
#'
#' @param name `character(1)` workspace name; default
#'     `avworkspace_name()`.
#'
#' @return `avworkspace_share()` returns a tibble with one row per
#'     `email`, with columns `email`, `accessLevel`, and `status`, one
#'     of `"updated"`, `"invited"`, `"invite updated"`, or
#'     `"not found"`.
#'
#' @examples
#' ## '.invalid' addresses are never registered with AnVIL, so these
#' ## examples only warn that the users were not found
#' if (interactive() && has_avworkspace(platform = gcp())) {
#'     ## share the current workspace read-only
#'     avworkspace_share("user@example.invalid")
#'
#'     ## add an owner to every workspace you created and own
#'     ws <- avworkspaces()
#'     ws <- ws[
#'         ws[["createdBy"]] == "me@example.invalid" &
#'             ws[["accessLevel"]] %in% c("OWNER", "PROJECT_OWNER"),
#'     ]
#'     Map(
#'         avworkspace_share,
#'         namespace = ws[["namespace"]], name = ws[["name"]],
#'         MoreArgs = list(email = "colleague@example.invalid", access = "OWNER")
#'     )
#' }
#'
#' @export
avworkspace_share <- function(
    email,
    access = c("READER", "WRITER", "OWNER", "NO ACCESS"),
    can_share = NA,
    can_compute = NA,
    invite = FALSE,
    namespace = avworkspace_namespace(),
    name = avworkspace_name()
) {
    access <- match.arg(access)
    stopifnot(
        `'email' must be a character vector of email addresses` =
            isCharacter(email) && length(email) > 0L &&
            !anyDuplicated(tolower(email)),
        `'can_share' must be TRUE, FALSE, or NA` =
            isScalarLogical(can_share, na.ok = TRUE),
        `'can_compute' must be TRUE, FALSE, or NA` =
            isScalarLogical(can_compute, na.ok = TRUE),
        `'can_compute = TRUE' is not allowed for 'READER' access` =
            !(identical(access, "READER") && isTRUE(can_compute)),
        isScalarLogical(invite),
        isScalarCharacter(namespace),
        isScalarCharacter(name)
    )
    self <- email[tolower(email) %in% tolower(.avworkspace_signed_in_account())]
    if (length(self))
        stop(
            "\n  'avworkspace_share()' cannot change the access of '", self,
            "', the signed-in account",
            .avworkspace_share_self_hint(namespace, name),
            call. = FALSE
        )

    updates <- .avworkspace_acl_updates(email, access, can_share, can_compute)
    response <- .avworkspace_acl_update(namespace, name, updates, invite)
    .avworkspace_share_stop_for_status(response, namespace, name, access)

    result <- .avworkspace_share_status(email, access, content(response))
    not_found <- result[["email"]][result[["status"]] == "not found"]
    if (length(not_found))
        warning(
            "\n  not registered with AnVIL and not added to workspace '",
            namespace, "/", name, "':\n    ",
            paste(not_found, collapse = "\n    "),
            "\n  use 'invite = TRUE' to send invitations",
            call. = FALSE
        )
    result
}

## one ACL update per email; 'canShare' and 'canCompute' are omitted
## when NA, so AnVIL applies its defaults
.avworkspace_acl_updates <-
    function(email, access, can_share = NA, can_compute = NA)
{
    lapply(email, function(address) {
        update <- list(
            email = unbox(address),
            accessLevel = unbox(access)
        )
        if (!is.na(can_share))
            update[["canShare"]] <- unbox(can_share)
        if (!is.na(can_compute))
            update[["canCompute"]] <- unbox(can_compute)
        update
    })
}

## the request body is a JSON array of updates, so pass it as the
## named 'body' parameter; an unnamed list is sent as a single object
.avworkspace_acl_update <-
    function(namespace, name, updates, invite)
{
    checkInstalled("AnVIL")
    AnVIL::Terra()$updateWorkspaceACL(
        workspaceNamespace = namespace,
        workspaceName = URLencode(name),
        inviteUsersNotFound = invite,
        .__body__ = list(body = updates)
    )
}

## permission failures (HTTP 400 or 403) add the access needed to share,
## rather than checking the caller's access level with another request
.avworkspace_share_stop_for_status <-
    function(response, namespace, name, access)
{
    tryCatch(
        avstop_for_status(response, "avworkspace_share"),
        error = function(e) {
            if (!status_code(response) %in% c(400L, 403L))
                stop(e)
            if (grepl("own permissions", conditionMessage(e), fixed = TRUE))
                stop(
                    conditionMessage(e),
                    .avworkspace_share_self_hint(namespace, name),
                    call. = FALSE
                )
            needed <-
                if (access %in% c("READER", "WRITER")) {
                    "'OWNER' access, or 'Can share' permission,"
                } else {
                    "'OWNER' access"
                }
            stop(
                conditionMessage(e),
                "\n  granting '", access, "' access to workspace '",
                namespace, "/", name, "' requires ", needed,
                "\n  check your access with 'avworkspaces()' or ask a ",
                "workspace owner",
                call. = FALSE
            )
        }
    )
}

## the account 'gcloud' is signed in to, or character() when 'gcloud'
## is unavailable; AnVIL then reports self-changes itself
.avworkspace_signed_in_account <-
    function()
{
    tryCatch(
        as.character(GCPtools::gcloud_account()),
        error = function(e) character()
    )
}

.avworkspace_share_self_hint <-
    function(namespace, name)
{
    paste0(
        "\n  AnVIL does not allow changing your own access to workspace '",
        namespace, "/", name, "'",
        "\n  sign in as another workspace owner (e.g., with",
        " 'gcloud config set account') or ask one to make the change"
    )
}

## 'usersUpdated' identifies users by subject id rather than email, so
## emails not reported as invited or not found were updated
.avworkspace_share_status <-
    function(email, access, content)
{
    emails_in <- function(field) {
        entries <- content[[field]]
        tolower(as.character(unlist(lapply(entries, `[[`, "email"))))
    }
    key <- tolower(email)
    status <- rep("updated", length(email))
    status[key %in% emails_in("invitesUpdated")] <- "invite updated"
    status[key %in% emails_in("invitesSent")] <- "invited"
    status[key %in% emails_in("usersNotFound")] <- "not found"
    tibble(email = email, accessLevel = access, status = status)
}
