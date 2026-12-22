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
