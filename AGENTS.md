# AGENTS.md: zio-evals

`zio-evals` (`com.jamesward` %% `zio-evals`) is a Scala 3 / ZIO library for running evals of agents: the eval runner, judges (Jev's `JevJudge`), and agent loops (an ACP agent's `AcpAgentLoop`), published to Maven Central with sbt-ci-release.

## Agent tooling

- Follow the `zen-of-projects` Skill (extract with `./sbta extractSkillsJars` into the gitignored `.kiro/skills/`); this file records only project-specific facts and exceptions.
- For Scala 3 and ZIO code (writing or reviewing it), follow `zen-of-scala`. For design, domain modeling, effects and testing strategy, follow `zen-of-james`. Read the relevant Skills in `.kiro/skills/` before working.
- Validation: `./sbta "Test / compile; testFull"`; CI runs `./sbta test` (JDK 25).
- Working on zio-decisions or zio-acp from source: list the sibling checkouts (`../zio-decisions`, `../zio-acp`) in the gitignored `.local-deps` (sbt-local-deps), and the build uses them instead of their releases.
- MCP server `sbta` (this build's `./sbta --mcp`, configured in `.mcp.json` and `.kiro/settings/mcp.json`, approved in `.claude/settings.json`): use it for all sbt work: `compile`, `test` (`full` for all), `run`, `check` after editing Scala 3 sources, `glob-search` / `inspect` / `symbol-location` for symbols, `sbt-task` for any other command. Its tools are deferred in Claude Code: load them with ToolSearch (search `sbta`). If it's unavailable, say so and use `./sbta <command>`. Logs: `project/target/sbta/mcp.log`.
- Maintenance routine: `.factory/MAINTENANCE.md` (weekly), following the `zen-of-projects` Skill.
- `RealCliSpec` makes real `claude -p` calls whenever `claude` is on the PATH. In Claude Code cloud sessions it fails with `error_max_budget_usd` (the $0.10 cap); that failure is environmental. CI has no `claude`, so the test is skipped there.
- `KiroCliAgentLoop` with MCP servers needs `KIRO_API_KEY` unset. Kiro sessions set that variable, and kiro-cli (3.1.0) then signs in with the key: chat works, but fetching the MCP settings fails (`GetProfile`: "Invalid profileArn"), so kiro-cli turns MCP off without saying so. `--require-mcp-startup` still exits 0, and the run reports no tools. `kiro-cli agent list` shows "MCP functionality disabled". Restart the sbt server under `env -u KIRO_API_KEY ./sbta …`, because it keeps the environment it started with.
