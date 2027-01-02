This project uses sbt-reload, fetch the instructions for using it from: https://github.com/jamesward/sbt-reload/blob/main/README.md

## Agent Skills (SkillsJars)

This project pulls in Agent Skills as SkillsJars build dependencies (declared in `build.sbt`
under the plugin's `Skills` config). Before working, extract them so they are available on the
filesystem (prefer the project's `./sbta` wrapper, fall back to `sbt` on PATH):

    ./sbta extractSkillsJars   # (or: sbt extractSkillsJars)

This writes each skill to `.kiro/skills/skillsjars__<owner>__<repo>__<skill>/SKILL.md`. Read the
extracted `SKILL.md` files and follow any that are relevant to the task.

To add more skills, browse https://skillsjars.com (or `curl -H "Accept: text/markdown" https://skillsjars.com/`),
add the dependency to `build.sbt` with `% Skills`, then re-run extraction.

## Agent tooling

- Follow the `zen-of-projects` Skill (extract with `./sbta extractSkillsJars` into the gitignored `.kiro/skills/`); this file records only project-specific facts and exceptions.
- For Scala 3 and ZIO code (writing or reviewing it), follow `zen-of-scala`.
- For design, domain modeling, effects and testing strategy, follow `zen-of-james`.
- Full validation: `./sbta "Test / compile; testFull; stage"` (server application).
- MCP server `sbta` (this build's `./sbta --mcp`, configured in `.mcp.json` and `.kiro/settings/mcp.json`, approved in `.claude/settings.json`): use it for all sbt work: `compile`, `test` (`full` for all), `run`, `check` after editing Scala 3 sources, `glob-search` / `inspect` / `symbol-location` for symbols, `sbt-task` for any other command. Its tools are deferred in Claude Code: load them with ToolSearch (search `sbta`). If it's unavailable, say so and use `./sbta <command>`. Logs: `project/target/sbta/mcp.log`.
- Modules: the server (the root project, `src/`, the only one staged and deployed) and `client` (`client/`, its pages' script, Scala.js, not published; settings in `client/build.sbt`). sbt 2 applies bare settings in the root `build.sbt` to every project, so the server's own (its dependencies, `JavaAppPackaging`, `Test / fork`) are in `root`'s `.settings(…)`, not flat.
- UI styling and scripts: `UI.scala`'s classes are `tw"…"` (sbt-tailwind4s), checked against `src/main/tailwind/skillsjars.css` when they compile (a class Tailwind doesn't have is a compile error; literals only, so choose between `tw"…"` values for dynamic parts). The stylesheet is compiled into the resource `skillsjars/skillsjars.css`; `client`'s release link (`fullLinkJS`, minified) is the resource `skillsjars/skillsjars.js`; both are served as `/static/…`. The pages have no inline script or handlers: `client` adds listeners to what `UI` marks (`data-tab-group`, `data-copy`, `select[data-artifact-id]`, `form[action="/deploy"]`). `client`'s `Snippet.text` mirrors `UI.snippetText`: change them together. sbt 2 caches `fullLinkJS` without its linker configuration: after changing that, `client/clean`.
- Maintenance routine: `.factory/MAINTENANCE.md` (weekly), following the `zen-of-maintenance` Skill.

## Production

- Heroku app `skillsjars`, https://www.skillsjars.com, web Basic ×1 (heroku/jvm's `-Xmx300m`; Serial GC from `Universal / javaOptions`, since G1's native overhead put the dyno at its 512 MB quota once the heap was full, #95), add-on `heroku-inference:standard`. Buildpacks `heroku/jvm`, then `https://github.com/jamesward/buildpack-scala`; Java 25 by `system.properties`. Deploys from `main`.
- Security scan model: `HerokuInference.defaultModel` (`claude-sonnet-5-5`), or the app's own `SECURITY_SCAN_MODEL` config var. Never `INFERENCE_MODEL_ID`: the add-on owns it and sets it to `standard` (not a model) whenever it updates its config (it reverted a manual change on 2026-05-19; in 2026-12 every scan was failing with a 404 for model `standard`). At startup `HerokuInference.checkModel` logs a FATAL if the add-on refuses the key or its `/available-models` doesn't offer the model for chat, and a scan that gets a 401, 403 or 404 logs one too.
- Logs: one JSON object per line (zio-logging's console JSON logger with the SLF4J bridge, `AppLogging.json`, installed as `App`'s `bootstrap`, INFO floor). Every entry made during a request has `request_id` (Heroku's `X-Request-ID`, `AppLogging.requestId`) and the guard's `client_ip`, `guard_tier`, `guard_reason`. heroku-ops alerts on `ERROR` and `FATAL` lines, so those are what a person must fix: a defect (logged once, with its cause and the request's fields), a refused key, an answer that can't be read, a rejected publish. Trouble elsewhere that passes by itself (`AppLogging.isTransient`: 429, 5xx, timeouts, lost connections) is a `WARN`. Don't raise the runtime's unhandled-error level: it also logs typed failures that are handled after a join. Tests: `HostileInputSpec` "logging" and "json logs", `FailureLoggingSpec`.
- Runtime metrics (`log-runtime-metrics`) are on.
- Guard budgets: `POST /deploy`, `GUARD_DEPLOY_NEW_KEYS_PER_CLIENT` / `GUARD_DEPLOY_NEW_KEYS_WINDOW` (see "Hostile input").

## Hostile input

Anyone can `POST /deploy` any public GitHub repo, and its author controls every byte the deploy reads; published jars are permanent on Maven Central and signed with the server's key. Keep these (regression tests in `HostileInputSpec`; adversarial review 2026-12):

- **Guard:** zio-http-guard (`SkillsJarsGuard`) is outermost on every route, MCP included, with the request logger inside it. `POST /deploy` is budgeted per client (`GUARD_DEPLOY_NEW_KEYS_PER_CLIENT`, default 5 per `GUARD_DEPLOY_NEW_KEYS_WINDOW`, 10m; then `429`); scanner probes are a `404` that flags the client (judged without `.well-known` segments, for MCP OAuth discovery); client hints are checked. Other thresholds and the mode are zio-http-guard's `GUARD_*` vars. `DeployJobs.concurrentDeploys` (more are refused) bounds the deploys running across all clients, which the guard can't: a deploy runs past its request.
- `GitService.checkout` checks links out as plain files (`core.symlinks=false`) and `SkillFiles.list` refuses links, non-regular files and names unsafe as jar entries (`..`, `\`, `:`, control characters): nothing may read outside the clone. Delete trees with `GitService.deleteTree` (doesn't follow links), never `File.isDirectory`/`listFiles` recursion.
- `SkillFiles.list` is the one list of a skill's files: `SecurityScanner` scans it and `JarCreator` packages it, so what is published was scanned. A text file over `SecurityScanner.maxScanBytes`, a SKILL.md that isn't text, or a binary file other than `SecurityScanner.unscannedBinaryExtensions` (images, fonts, documents) fails the skill rather than going unscanned.
- The scan sends its instructions as the system message and the file as the user message inside a random per-call delimiter; text addressing the scanner is a Critical finding. Only Critical and High block.
- Org and repo follow GitHub's name rules and `version` must be `yyyy_MM_dd-<7 hex>` matching the checked-out commit, all checked before cloning. A deploy names a `version` or a `tag`, not both (`Versions.DeployTarget`); a tag must be a release tag (`Versions.GitTag`: `v1.2.3`, `1.2.3-rc.1`, no snapshots) and is published as its version without the `v`. It's looked up on the remote (`ls-remote`) before a shallow clone of just that tag.
- Latest is `Versions.newestFirst`: releases (tags) in Maven order, then dated versions by date, so a head deploy anyone can start never displaces a tagged release. Skills whose paths sanitize to the same artifact ID are refused. A deploy posted from another site's page (`Sec-Fetch-Site: cross-site`, or an `Origin` that isn't the `Host`) is refused.
- Limits: clone `GitService.cloneTimeout` (also a jgit cancel), skills and directories per repo, files and bytes per skill (`SkillFiles`, within zio-http-mcp's `McpSkillEntry` limits so every published skill is served), frontmatter size and flow nesting plus a caught stack overflow (`SkillParser`: an uncaught StackOverflowError is fatal, ZIO exits the JVM), description length, scan parallelism, inference timeout, `DeployJobs.deployTimeout`, finished jobs dropped after `DeployJobs.keepFinished`. Blocking filesystem and network work runs in `attemptBlocking`.
- `SkillsMcp` loads only jars within the deploy limits (`SkillsJarLayout.withinLimits`) and at most `SkillsMcp.maxLoadedBytes` of skills in all (the heap is 300 MB, `-Xmx300m`); zio-http-mcp (0.16.3+) also stops reading a skill past its own limits.
- `/mcp?skill=groupId:artifactId[:version]` (repeatable, at most `McpSelection.maxSkills`) serves only those SkillsJars; each must be in the site's catalog (`application.conf` sources) at a published version, or the request is a `400`, so a client can't make the server fetch arbitrary artifacts. The selection reaches the MCP sources through the `McpSelection.current` FiberRef, set by `SkillsMcp.routes` (zio-http-mcp's request context has no query parameters). Versions other than the latest are loaded one jar at a time and held up to `SkillsMcp.maxPinnedBytes` (LRU). Jars are kept on disk by `JarStore`, up to `JarStore.maxBytes` (LRU, never one in use); the dyno's daily restart empties it.
- Don't log attacker content at ERROR or FATAL (heroku-ops acts on it): a search's query isn't logged by the app, inference failures log only the status, the model and the exception's class there, and a failed publish or clone only the exception's class or this machine's own reason; the text (Sonatype's, the add-on's, jgit's) is logged at WARN. None of it is shown on the public deploy page.
- Pages send a CSP allowing only same-origin resources (no inline script or style), `nosniff`, `X-Frame-Options: DENY` and `Vary: Accept`. Markdown for agents puts client and author text on one line.
- The scan judges each file with the skill's SKILL.md as delimited context, so a script is judged by what SKILL.md tells the agent to do with it.
- Still open: a determined injection can still sway the model; allowed binary types are published unscanned; the GitHub license API uses `GITHUB_TOKEN` (a token with no scopes) when the config var is set, and is otherwise unauthenticated (60 requests an hour per IP, then licences fall back to files); it isn't set on Heroku yet.

To build against a checkout of zio-http-mcp instead of its release, list it in `.local-deps` (sbt-local-deps; gitignored), e.g. `../../zio-http-mcp`.
