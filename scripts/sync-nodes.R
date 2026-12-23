#!/usr/bin/env Rscript
## sync-nodes.R -- TEMPLATE shipped with crew.ssh. Copy into your project (e.g.
## scripts/sync-nodes.R):
##   file.copy(system.file("templates/sync-nodes.R", package = "crew.ssh"), "scripts/sync-nodes.R")
##
## Brings the project up to date on every worker node listed in _hosts.R, in
## PARALLEL. Project-AGNOSTIC: all project specifics (hosts, project dir, branch,
## symlinks, Rscript) come from _hosts.R (see the project-setup vignette), so this
## script is copied unchanged across projects. Assumes the project uses git (+
## submodules) and renv.
##
## Per node, over SSH: fast-forward the configured git branch, update submodules,
## (re)create the configured symlinks, renv::restore() the default profile, then
## restore any extra renv profiles listed in `crew.ssh.renv_profiles`. With
## `crew.ssh.local_library = TRUE`, once every node has restored, each node copies the
## packages its libraries link from the renv cache into those libraries, so its
## workers load them from its own disk.
## Non-destructive (reports FAILED rather than resetting); supports --dry-run.
##
## PARALLELISM + the renv cache. When RENV_PATHS_CACHE is on a shared (networked)
## filesystem, all nodes that share an OS *codename* also share one set of compiled
## packages: renv keys its cache by codename (.../v5/linux-<id>-<codename>/...).
## Restoring N such nodes cold and concurrently would have them all compile the
## same missing packages at once -- redundant work plus contention on the shared
## cache. So sync restores in two phases, grouped by codename:
##   1. WARM: the FIRST node of each codename group (in _hosts.R order) restores
##      first, on its own, populating the shared cache for that codename.
##   2. FAN-OUT: the remaining nodes of each group restore in parallel, now just
##      linking the warm cache instead of recompiling.
## Distinct codename groups warm concurrently (separate cache subtrees, so no
## contention between them). With `crew.ssh.local_library = TRUE` a third phase
## follows: 3. COPY: every node whose restore succeeded copies its packages, in
## parallel. It is a phase of its own so that a slow copy on a warm node does not
## hold up its group's fan-out, and a failed one does not stop it. All nodes copy at
## once from the same cache, so a first sync (the whole library on every node) loads
## a shared cache heavily: run it when the cache server is otherwise quiet.
##
## The CONTROL node is preflighted too: any worker group whose codename MATCHES the
## control node is assumed already warmed by the control node's own renv library
## (it shares the same cache subtree), so those workers skip the warm step and fan
## out immediately. If that cache is in fact incomplete, those nodes simply compile
## in parallel -- no worse than a cold run. That assumption covers only the libraries
## the control node has restored: restore any `crew.ssh.renv_profiles` there first.
##
## Run from the PROJECT ROOT with the project's R (renv + jsonlite available):
##   Rscript scripts/sync-nodes.R            # do it
##   Rscript scripts/sync-nodes.R --dry-run  # print the plan + remote script, change nothing
##   Rscript scripts/sync-nodes.R --force    # fan a group out even if its warm node failed
##
## NOTE: each node needs git access to any (private) submodules. Parallelism uses
## base `parallel::mclapply` (fork); on Windows it degrades to sequential.

args <- commandArgs(trailingOnly = TRUE)
dry_run <- "--dry-run" %in% args
force <- "--force" %in% args

if (!file.exists("_hosts.R")) {
  stop(
    "_hosts.R not found. Run from the project root; copy _hosts.R.example to _hosts.R first.",
    call. = FALSE
  )
}
source("_hosts.R")

nodes <- getOption("crew.ssh.nodes")
projdir <- getOption("crew.ssh.projdir")
if (is.null(nodes) || is.null(projdir)) {
  stop("set crew.ssh.nodes and crew.ssh.projdir in _hosts.R", call. = FALSE)
}
hosts <- names(nodes)

## git branch to sync (default: the control node's current branch)
branch <- getOption("crew.ssh.branch")
if (is.null(branch)) {
  branch <- tryCatch(
    system2("git", c("rev-parse", "--abbrev-ref", "HEAD"), stdout = TRUE),
    error = function(e) "main"
  )
}

## R version on the nodes: single source of truth = renv.lock (-> Rscript-<version>);
## override with crew.ssh.rscript.
r_version_from_lock <- function(lock = "renv.lock") {
  if (!file.exists(lock)) {
    return(NULL)
  }
  tryCatch(jsonlite::read_json(lock)$R$Version, error = function(e) NULL)
}
rscript <- getOption("crew.ssh.rscript")
if (is.null(rscript)) {
  version <- r_version_from_lock()
  if (is.null(version)) {
    stop(
      "could not read the R version from renv.lock; set crew.ssh.rscript in _hosts.R",
      call. = FALSE
    )
  }
  rscript <- sprintf("Rscript-%s", version)
}

## symlinks to (re)create in projdir on each node: named character vector
## linkname -> target. Optional (NULL -> skip).
symlinks <- getOption("crew.ssh.symlinks")
link_cmds <- if (length(symlinks)) {
  paste(sprintf("ln -sfn %s %s", unname(symlinks), names(symlinks)), collapse = "\n")
} else {
  "true"
}

## extra renv profiles to restore on each node after the default one: character
## vector of profile names, e.g. "landr". Optional (NULL -> default profile only).
## Each node restores from renv/profiles/<profile>/renv.lock in its fast-forwarded
## checkout, so the lockfile must be committed and pushed; this script only checks
## that it exists here. RENV_PROFILE is set before R starts, so renv/activate.R
## (sourced by the project .Rprofile) activates that profile rather than the default.
renv_profiles <- getOption("crew.ssh.renv_profiles")
if (length(renv_profiles)) {
  ## "default" is renv's name for the root profile, and "." / ".." would resolve
  ## the lockfile path outside renv/profiles/
  if (
    !is.character(renv_profiles) ||
      !all(grepl("^[A-Za-z0-9._-]+$", renv_profiles)) ||
      any(renv_profiles %in% c("default", ".", ".."))
  ) {
    stop(
      "crew.ssh.renv_profiles must be profile names (letters, digits, '.', '_', '-'), ",
      "other than 'default', '.' and '..'",
      call. = FALSE
    )
  }
  missing_lock <- renv_profiles[
    !file.exists(file.path("renv", "profiles", renv_profiles, "renv.lock"))
  ]
  if (length(missing_lock)) {
    stop(
      "no renv/profiles/<profile>/renv.lock for crew.ssh.renv_profiles: ",
      paste(missing_lock, collapse = ", "),
      call. = FALSE
    )
  }
}
profile_cmds <- if (length(renv_profiles)) {
  paste(
    sprintf(
      "echo '[renv] restore profile %s'\nRENV_PROFILE=%s %s -e 'renv::restore(prompt = FALSE)'",
      renv_profiles,
      renv_profiles,
      rscript
    ),
    collapse = "\n"
  )
} else {
  "true"
}

## copy packages from the renv cache into each node's project library once every node
## has restored, so workers load them from the node's own disk instead of through
## symlinks into the cache. Worth it when RENV_PATHS_CACHE is on a shared network
## filesystem: every R start reads its packages from there, and many workers starting
## at once (or a node short of memory dropping mapped library pages) load it heavily.
## Optional (default FALSE: keep the symlinks). As with renv::isolate(), every package
## that is a symlink is copied (in a renv library these link into the cache), so the
## first sync copies the whole library (GBs per node) and later ones copy only the
## packages restore has just linked. A link whose target is gone (a package dropped
## from renv.lock whose cache entry was later removed) is left as it is, with a warning.
## Unlike renv::isolate(), one package at a time: copied into a staging directory beside
## the library, then swapped in for the symlink, so a failed copy leaves the package
## linked and no partial copy is ever inside the library. Only a failed final rename,
## after the link is removed, leaves a package missing (its copy kept in the staging
## directory), and the next sync's restore reinstalls it. Each library: the default
## profile and every crew.ssh.renv_profiles entry. The library must be inside the
## project: one elsewhere (RENV_PATHS_LIBRARY) may be shared between nodes, so the copy
## stops rather than copy into it. Do not run it while workers use the library.
local_library <- getOption("crew.ssh.local_library", FALSE)
if (!isTRUE(local_library) && !isFALSE(local_library)) {
  stop("crew.ssh.local_library must be TRUE or FALSE", call. = FALSE)
}
## shell commands copying one library's packages; `env` prefixes the Rscript call that
## reports the library path (e.g. "RENV_PROFILE=landr "). R's output is read in a step
## of its own, so that under `set -e` an R error stops the script with R's message.
copy_library_cmds <- function(env = "") {
  c(
    sprintf(
      "r_out=$(%s%s -e 'cat(\"CREWSSH_LIB=\", renv::paths$library(), \"\\n\", sep = \"\")')",
      env,
      rscript
    ),
    "lib=$(printf '%s\\n' \"$r_out\" | sed -n 's/^CREWSSH_LIB=//p')",
    "[ -d \"$lib\" ] || { echo \"crew.ssh: no project library at '$lib'\" >&2; exit 1; }",
    "lib=$(CDPATH= cd -- \"$lib\" && pwd -P)",
    paste0(
      "case \"$lib\" in \"$(pwd -P)\"/*) ;; *) echo \"crew.ssh: the library $lib is outside ",
      "the project and may be shared; not copying packages into it\" >&2; exit 1 ;; esac"
    ),
    "stage=\"$lib.crewssh-staging\"",
    "rm -rf \"$stage\"",
    "mkdir \"$stage\"",
    "for p in \"$lib\"/*; do",
    "  [ -L \"$p\" ] || continue",
    paste0(
      "  [ -e \"$p\" ] || { echo \"crew.ssh: $p links to a missing cache entry; ",
      "left as it is\" >&2; continue; }"
    ),
    "  s=\"$stage/${p##*/}\"",
    paste0(
      "  cp -RL \"$p\" \"$s\" && rm \"$p\" && mv \"$s\" \"$p\" || { if [ -L \"$p\" ]; then ",
      "rm -rf \"$s\"; echo \"crew.ssh: copying $p failed; it is still linked to the cache\" >&2; ",
      "else echo \"crew.ssh: $p is missing: its link was removed but the copy could not be ",
      "moved in; the copy is in $s, and the next sync's restore reinstalls the package\" >&2; ",
      "fi; exit 1; }"
    ),
    "done",
    "rmdir \"$stage\"",
    "echo \"[renv] $(ls \"$lib\" | wc -l) packages in $lib\""
  )
}
## the phase 3 script, run on each node whose restore succeeded (NULL: no phase 3)
copy_script <- if (isTRUE(local_library)) {
  paste(
    c(
      "set -e",
      sprintf("cd %s", shQuote(projdir)),
      "echo '[renv] copy packages from the cache into the project library'",
      copy_library_cmds(),
      if (length(renv_profiles)) {
        unlist(lapply(renv_profiles, function(p) {
          c(
            sprintf("echo '[renv] copy packages for profile %s'", p),
            copy_library_cmds(sprintf("RENV_PROFILE=%s ", p))
          )
        }))
      },
      "echo '[done]'"
    ),
    collapse = "\n"
  )
}

remote_script <- sprintf(
  paste(
    "set -e",
    "cd %s",
    "echo '[git] fetch + fast-forward %s'",
    "git fetch --quiet origin %s",
    "git checkout --quiet %s",
    "git merge --ff-only --quiet origin/%s",
    "echo '[git] submodules'",
    "git submodule sync --quiet --recursive",
    "git submodule update --init --recursive --quiet",
    "echo '[symlinks]'",
    "%s",
    "echo '[renv] restore (R %s)'",
    "%s -e 'renv::restore(prompt = FALSE)'",
    "%s",
    "echo '[done]'",
    sep = "\n"
  ),
  shQuote(projdir),
  branch,
  branch,
  branch,
  branch,
  link_cmds,
  sub("^Rscript-?", "", rscript),
  rscript,
  profile_cmds
)

ssh_opts <- c("-o", "BatchMode=yes", "-o", "ConnectTimeout=10")

## --- helpers -----------------------------------------------------------------

## Resolve the renv-cache-relevant OS codename of a host (h = NULL means the local
## control node). renv keys its package cache by codename, so nodes that share a
## codename AND a shared renv cache also share compiled packages. Prefer
## `lsb_release`; fall back to /etc/os-release. Returns a single string.
codename_cmd <- paste(
  'cn="$(lsb_release -cs 2>/dev/null)";',
  '[ -n "$cn" ] || cn="$(. /etc/os-release 2>/dev/null; echo "$VERSION_CODENAME")";',
  'echo "${cn:-unknown}"'
)
host_codename <- function(h) {
  out <- suppressWarnings(
    if (is.null(h)) {
      system2("bash", "-s", input = codename_cmd, stdout = TRUE, stderr = FALSE)
    } else {
      system2("ssh", c(ssh_opts, h, "bash -s"), input = codename_cmd, stdout = TRUE, stderr = FALSE)
    }
  )
  st <- attr(out, "status")
  if (!is.null(st) && st != 0L) {
    return(if (is.null(h)) "unknown" else "unreachable")
  }
  out <- out[nzchar(out)]
  if (length(out)) out[length(out)] else "unknown"
}

## Run a script (default: the provisioning script) on one host over SSH, capturing
## combined output + exit status (so parallel runs do not interleave on the terminal).
run_sync <- function(h, script = remote_script) {
  out <- suppressWarnings(system2(
    "ssh",
    c(ssh_opts, h, "bash -s"),
    input = script,
    stdout = TRUE,
    stderr = TRUE
  ))
  st <- attr(out, "status")
  list(host = h, status = if (is.null(st)) 0L else st, output = out)
}

## Run run_sync() across hosts concurrently (one fork per host; I/O-bound on SSH).
run_parallel <- function(hs, script = remote_script) {
  if (!length(hs)) {
    return(list())
  }
  res <- parallel::mclapply(
    hs,
    run_sync,
    script = script,
    mc.cores = length(hs),
    mc.preschedule = FALSE
  )
  res <- lapply(seq_along(hs), function(i) {
    r <- res[[i]]
    if (is.list(r) && !is.null(r$status)) {
      r
    } else {
      list(host = hs[i], status = 1L, output = "local error launching ssh for this host")
    }
  })
  setNames(res, hs)
}

## Print one host's captured output as a labelled block.
emit <- function(r, label = r$host) {
  cat(sprintf("\n===== %s =====\n", label))
  if (length(r$output)) {
    cat(r$output, sep = "\n")
    cat("\n")
  }
  if (!is.na(r$status) && r$status != 0L) {
    cat(sprintf("!! %s FAILED (exit %d)\n", label, r$status))
  }
}

## --- preflight: group nodes by OS codename ----------------------------------

cat(sprintf("Syncing %d node(s): %s\n", length(hosts), paste(hosts, collapse = ", ")))
cat(sprintf("Branch: %s | remote Rscript: %s\n", branch, rscript))
if (length(renv_profiles)) {
  cat(sprintf("Extra renv profiles: %s\n", paste(renv_profiles, collapse = ", ")))
}
if (isTRUE(local_library)) {
  cat(
    "Local library: once every node has restored, each copies its packages from the",
    "renv cache into its own library\n"
  )
}
cat("\n[preflight] resolving OS codenames (read-only SSH) ...\n")

control_codename <- host_codename(NULL)
worker_codenames <- unlist(
  parallel::mclapply(hosts, host_codename, mc.cores = max(1L, length(hosts))),
  use.names = FALSE
)
names(worker_codenames) <- hosts

## groups: codename -> hosts (preserving _hosts.R order within each group)
group_keys <- unique(worker_codenames)
groups <- lapply(group_keys, function(k) hosts[worker_codenames == k])
names(groups) <- group_keys

## Partition into (a) warm nodes [first of each non-control-codename group],
## (b) prewarmed nodes [groups matching the control node], and (c) gated fan-out
## [the rest of each warmed group, keyed by their warm node].
warm_hosts <- character(0)
prewarmed <- character(0)
gated <- list()
for (k in group_keys) {
  g <- groups[[k]]
  if (identical(k, control_codename)) {
    prewarmed <- c(prewarmed, g)
  } else {
    warm_hosts <- c(warm_hosts, g[1L])
    if (length(g) > 1L) {
      gated[[g[1L]]] <- g[-1L]
    }
  }
}

cat("\n[plan] OS codename grouping:\n")
cat(sprintf("  control node : %s\n", control_codename))
for (k in group_keys) {
  g <- groups[[k]]
  if (identical(k, control_codename)) {
    cat(sprintf(
      "  %-12s pre-warmed by control node -> fan out (parallel): %s\n",
      k,
      paste(g, collapse = ", ")
    ))
  } else {
    rest <- g[-1L]
    cat(sprintf(
      "  %-12s warm: %s%s\n",
      k,
      g[1L],
      if (length(rest)) {
        sprintf(" -> fan out (parallel): %s", paste(rest, collapse = ", "))
      } else {
        ""
      }
    ))
  }
}

if (dry_run) {
  cat("\n--- DRY RUN: remote script that WOULD run on each host ---\n")
  cat(remote_script, "\n")
  if (!is.null(copy_script)) {
    cat("\n--- DRY RUN: copy script that WOULD then run on each host that restored ---\n")
    cat(copy_script, "\n")
  }
  quit(save = "no")
}

## --- phase 1: warm + control-codename fan-out (parallel) --------------------

batchA_hosts <- c(warm_hosts, prewarmed)
cat(sprintf(
  "\n[phase 1] warm + control-codename fan-out: %s\n",
  if (length(batchA_hosts)) paste(batchA_hosts, collapse = ", ") else "(none)"
))
resA <- run_parallel(batchA_hosts)
for (h in batchA_hosts) {
  emit(resA[[h]])
}

## --- phase 2: fan out the rest of each warmed group (parallel) ---------------

eligible <- character(0)
skipped <- list()
for (w in names(gated)) {
  rest <- gated[[w]]
  if (force || isTRUE(resA[[w]]$status == 0L)) {
    eligible <- c(eligible, rest)
  } else {
    for (h in rest) {
      skipped[[h]] <- list(
        host = h,
        status = NA_integer_,
        output = sprintf(
          "SKIPPED -- warm node %s failed (exit %s); fix it and rerun, or pass --force.",
          w,
          resA[[w]]$status
        )
      )
    }
  }
}

cat(sprintf(
  "\n[phase 2] fan-out: %s\n",
  if (length(eligible)) paste(eligible, collapse = ", ") else "(none)"
))
resB <- run_parallel(eligible)
for (h in eligible) {
  emit(resB[[h]])
}
for (h in names(skipped)) {
  emit(skipped[[h]])
}

## --- phase 3: copy packages into each node's library (parallel) -------------

all_res <- c(resA, resB, skipped)
resC <- list()
if (!is.null(copy_script)) {
  restored <- hosts[vapply(hosts, function(h) isTRUE(all_res[[h]]$status == 0L), logical(1L))]
  cat(sprintf(
    "\n[phase 3] copy packages into each node's library: %s\n",
    if (length(restored)) paste(restored, collapse = ", ") else "(none)"
  ))
  resC <- run_parallel(restored, copy_script)
  for (h in restored) {
    emit(resC[[h]], sprintf("%s (copy)", h))
  }
}

## --- summary -----------------------------------------------------------------

status_label <- function(h) {
  r <- all_res[[h]]
  if (is.null(r)) {
    return("MISSING")
  }
  if (is.na(r$status)) {
    return("SKIPPED")
  }
  if (r$status != 0L) {
    return("FAILED")
  }
  if (!is.null(copy_script) && !isTRUE(resC[[h]]$status == 0L)) {
    return("FAILED (copy; restore OK)")
  }
  "OK"
}

cat("\n===== summary =====\n")
for (h in hosts) {
  cat(sprintf("%-14s %s\n", h, status_label(h)))
}
if (!all(vapply(hosts, function(h) status_label(h) == "OK", logical(1L)))) {
  quit(save = "no", status = 1L)
}
