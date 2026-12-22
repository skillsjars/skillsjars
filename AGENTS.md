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
- Exception: CI (`.github/workflows`) uses Java 17 rather than the Skill's Java 25 default; it was left unchanged by maintenance and needs a human decision.
- MCP server `sbta` (this build's `./sbta --mcp`, configured in `.mcp.json` and `.kiro/settings/mcp.json`, approved in `.claude/settings.json`): use it for all sbt work: `compile`, `test` (`full` for all), `run`, `check` after editing Scala 3 sources, `glob-search` / `inspect` / `symbol-location` for symbols, `sbt-task` for any other command. Its tools are deferred in Claude Code: load them with ToolSearch (search `sbta`). If it's unavailable, say so and use `./sbta <command>`. Logs: `project/target/sbta/mcp.log`.
- Modules: the server (the root project, `src/`, the only one staged and deployed) and `client` (`client/`, its pages' script, Scala.js, not published; settings in `client/build.sbt`). sbt 2 applies bare settings in the root `build.sbt` to every project, so the server's own (its dependencies, `JavaAppPackaging`, `Test / fork`) are in `root`'s `.settings(…)`, not flat.
- UI styling and scripts: `UI.scala`'s classes are `tw"…"` (sbt-tailwind4s), checked against `src/main/tailwind/skillsjars.css` when they compile (a class Tailwind doesn't have is a compile error; literals only, so choose between `tw"…"` values for dynamic parts). The stylesheet is compiled into the resource `skillsjars/skillsjars.css`; `client`'s release link (`fullLinkJS`, minified) is the resource `skillsjars/skillsjars.js`; both are served as `/static/…`. The pages have no inline script or handlers: `client` adds listeners to what `UI` marks (`data-tab-group`, `data-copy`, `select[data-artifact-id]`, `form[action="/deploy"]`). `client`'s `Snippet.text` mirrors `UI.snippetText`: change them together. sbt 2 caches `fullLinkJS` without its linker configuration: after changing that, `client/clean`.
- Maintenance routine: `.factory/MAINTENANCE.md` (weekly), following the `zen-of-maintenance` Skill.
- Exception: `org.eclipse.jgit` stays on 7.x: 8.x needs Java 21 and CI runs Java 17.

## Hostile input

Anyone can `POST /deploy` any public GitHub repo, and its author controls every byte the deploy reads; published jars are permanent on Maven Central and signed with the server's key. Keep these (regression tests in `HostileInputSpec`; adversarial review 2026-12):

- `GitService.checkout` checks links out as plain files (`core.symlinks=false`) and `SkillFiles.list` refuses links, non-regular files and names unsafe as jar entries (`..`, `\`, control characters): nothing may read outside the clone. Delete trees with `GitService.deleteTree` (doesn't follow links), never `File.isDirectory`/`listFiles` recursion.
- `SkillFiles.list` is the one list of a skill's files: `SecurityScanner` scans it and `JarCreator` packages it, so what is published was scanned. A text file over `SecurityScanner.maxScanBytes`, or a SKILL.md that isn't text, fails the skill rather than going unscanned; binary files are published unscanned.
- Org and repo follow GitHub's name rules and `version` must be `yyyy_MM_dd-<7 hex>` matching the checked-out commit, all checked before cloning.
- Limits: clone `GitService.cloneTimeout` (also a jgit cancel), skills and directories per repo, files and bytes per skill (`SkillFiles`), frontmatter size and flow nesting (`SkillParser`: a StackOverflowError is fatal, ZIO exits the JVM), scan parallelism, inference timeout, `DeployJobs.concurrentDeploys` (more are refused) and `deployTimeout`. Blocking filesystem and network work runs in `attemptBlocking`.
- `SkillsMcp` loads only jars within the deploy limits (`SkillsJarLayout.withinLimits`), since zio-http-mcp reads every skill file into memory.
- Don't log attacker content at ERROR (heroku-ops acts on it): inference failures log status and sizes at WARN.
- Pages send a CSP allowing only same-origin resources (no inline script or style), `nosniff`, `X-Frame-Options: DENY` and `Vary: Accept`. Markdown for agents puts client and author text on one line.
- Still open: the scan is one model call per file with the content in the prompt, so a file can try to talk the model down (only Critical and High block); binary files aren't scanned; `POST /deploy` has no per-client rate limit or CSRF check; finished deploy jobs stay in memory; Sonatype's error text is shown on a failed deploy.
