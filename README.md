# ai-skills

<div>
  <!--suppress HtmlDeprecatedAttribute -->
  <p align="center">
  
  <img src="https://ai-skills.kevinly.dev/img/ai-skills-all.svg" alt="ai-skills logo" width="200" />
  
  </p>

  <!--suppress HtmlDeprecatedAttribute -->
  <p align="center">
    <a href="https://github.com/kevin-lee/ai-skills/actions/workflows/build-native.yml" target="_blank"><img alt="[Scala Native] Build All" src="https://github.com/kevin-lee/ai-skills/actions/workflows/build-native.yml/badge.svg" /></a>
    <a href="https://github.com/kevin-lee/ai-skills/actions/workflows/release.yml" target="_blank"><img alt="Release" src="https://github.com/kevin-lee/ai-skills/actions/workflows/release.yml/badge.svg" /></a>
    <a href="https://ai-skills.kevinly.dev" target="_blank"><img alt="Hits" src="https://hits.sh/github.com/kevin-lee/ai-skills.svg"/></a>
    <img alt="GitHub Release" src="https://img.shields.io/github/v/release/kevin-lee/ai-skills">
  </p>
</div>

`ai-skills` is a native CLI tool for managing reusable prompt skills for AI coding agents. It can install and manage AI agent skills (`SKILL.md`) and provides commands to `install`, `list`, `read`, `search`, `update`, `sync`, and `remove` skills across project-local and global directories for multiple AI agents. `search` covers the **skills.sh** and **agentskill.sh** marketplaces as well as your locally installed skills.

Built with Scala 3 and Scala Native - compiles to a standalone binary with no JVM or Node.js runtime required.

## Please visit the [ai-skills website](https://ai-skills.kevinly.dev) for a usage guide.

***

## Supported Agents

| Agent           | Project Dir         | Global Dir                    |
|-----------------|---------------------|-------------------------------|
| **Universal**   | `.agents/skills/`   | `~/.agents/skills/`           |
| **Claude**      | `.claude/skills/`   | `~/.claude/skills/`           |
| **Cursor**      | `.cursor/skills/`   | `~/.cursor/skills/`           |
| **Codex**       | `.codex/skills/`    | `~/.codex/skills/`            |
| **Antigravity** | `.agents/skills/`   | `~/.gemini/config/skills/`    |
| **Gemini**      | `.gemini/skills/`   | `~/.gemini/skills/`           |
| **Windsurf**    | `.windsurf/skills/` | `~/.codeium/windsurf/skills/` |
| **Copilot**     | `.github/skills/`   | `~/.copilot/skills/`          |

### Notes on Antigravity and Gemini

- **Antigravity** covers both the Antigravity CLI (`agy`) and the Antigravity App. Both read `.agents/skills/` in the project and `~/.gemini/config/skills/` globally.
- The Antigravity project folder `.agents/skills/` is the same folder as Universal. `aiskills` installs a skill there only one time when you select both, shows those skills under Universal in interactive commands, and keeps the project `AGENTS.md` up to date. Removing a project skill for Antigravity also removes it for Universal.
- **Gemini** is for Gemini CLI. Gemini CLI is now available only to Gemini Code Assist Standard and Enterprise users and to paid API key users. Use Antigravity in other cases.
- The Antigravity CLI also reads `~/.gemini/skills/`. A skill installed globally for both Gemini and Antigravity is loaded two times in the Antigravity CLI.
- To copy existing Gemini skills to Antigravity: `aiskills sync --from project:gemini --to antigravity --project` (or `aiskills sync --from global:gemini --to antigravity --global`).

### Custom Global Config Locations

`aiskills` honors each agent's own environment variable for relocating its global config directory. When the variable is set, global install, list, read, search, sync, update, and remove all use the relocated directory, and the CLI shows the path as coming from the variable (e.g. `$CLAUDE_CONFIG_DIR/skills`).

| Agent       | Env Var             | Global Skills Dir when set         |
|-------------|---------------------|------------------------------------|
| **Claude**  | `CLAUDE_CONFIG_DIR` | `$CLAUDE_CONFIG_DIR/skills/`       |
| **Codex**   | `CODEX_HOME`        | `$CODEX_HOME/skills/`              |
| **Gemini**  | `GEMINI_CLI_HOME`   | `$GEMINI_CLI_HOME/.gemini/skills/` |
| **Copilot** | `COPILOT_HOME`      | `$COPILOT_HOME/skills/`            |

Notes:
- **Universal** (`~/.agents`) has no standard env var across agents, so it always stays under `$HOME`.
- **Cursor**: `CURSOR_CONFIG_DIR` is only documented for the CLI's `cli-config.json`, not for skills, so it is not honored.
- **Windsurf** has no documented mechanism to relocate `~/.codeium/windsurf`.
- **Antigravity** has no documented env var to relocate `~/.gemini/config`. `GEMINI_CLI_HOME` does not change it.
- Project-level directories are never relocated - no agent supports a custom project dir location.
- Empty variable values are ignored. A leading `~` expands to your home directory; relative paths resolve against the current directory.

## Install

### Homebrew (macOS / Linux)

Install directly (taps automatically):

```sh
brew install kevin-lee/tap/ai-skills
```

Or tap first, then install:

Tap:
```sh
brew tap kevin-lee/tap
```
Then install:
```sh
brew install ai-skills
```

### Download from GitHub Releases

Pre-built binaries are available on the [Releases](https://github.com/kevin-lee/ai-skills/releases) page.

| Platform        | Binary                    |
|-----------------|---------------------------|
| macOS 26+ ARM64 | `aiskills-macos-26-arm64` |
| macOS 15  ARM64 | `aiskills-macos-15-arm64` |
| macOS 15 Intel  | `aiskills-macos-15-intel` |
| Linux ARM64     | `aiskills-linux-arm64`    |
| Linux x86_64    | `aiskills-linux-x86_64`   |

```sh
# Example: download and install on macOS ARM64
curl -L -o aiskills https://github.com/kevin-lee/ai-skills/releases/latest/download/aiskills-macos-26-arm64
chmod +x aiskills
sudo mv aiskills /usr/local/bin/
```

### Build from Source

See [Prerequisites](#prerequisites) and [Build](#build) below.

## Prerequisites

- [sbt](https://www.scala-sbt.org/) 1.12.5+
- [LLVM/Clang](https://scala-native.org/en/stable/user/setup.html) (required by Scala Native)
- Git (for installing skills from repositories)

## Build

### Development

```bash
sbt compile       # Compile all modules
sbt test          # Run all tests
sbt "cli/run list"  # Run CLI with arguments during development
```

### Native Binary

```bash
sbt cli/nativeLink
```

This produces a standalone native binary at:

```
modules/ai-skills-cli/target/scala-3.8.4/aiskills
```

Copy or symlink it to a location on your `PATH`:

```bash
cp modules/ai-skills-cli/target/scala-3.8.4/aiskills /usr/local/bin/aiskills
```

## Please visit the website for a usage guide: https://ai-skills.kevinly.dev

## Installing from a branch

Use `--branch` to install from a named Git branch, including branches containing `/`:

```bash
aiskills install Org/Repo --branch develop
aiskills install Org/Repo/skills/my-skill --branch feature/new-skill
```

This option also works with full Git repository addresses. It does not apply to local directories or select tags or commits.

The selected branch is recorded in `.aiskills.json`, and `aiskills update` keeps following it. If Git confirms that the branch is missing, an interactive update asks whether to switch the affected installations to the repository's current default branch. Without terminal input, the update is skipped and the selection is retained. Authentication and network failures do not trigger a switch.

Accepting the switch records default-branch tracking for every skill checked against the default branch, whether it was updated, already up to date or kept because of local changes. A skill that is skipped or fails to update keeps its recorded branch, for example when the default branch has no `SKILL.md` at the skill's path. It changes local tracking metadata and does not delete a remote branch. To return to default-branch tracking while the named branch still exists, reinstall without `--branch` and choose to overwrite the existing skill. Skipping the overwrite keeps the existing selection.

## Updating skills

`aiskills update` checks every installed skill against its source and prints one result line per skill.

```
✅ Updated:       2020-hindsight-scala (global, Claude): ~/.claude/skills (1a2b3c4 → 5d6e7f8)
🟩 Up to date:    pr-analysis (global, Claude): ~/.claude/skills
🟨 Local changes: riper-5 (global, Claude): ~/.claude/skills (source unchanged - use --overwrite-local to overwrite)
🟥 Skipped:       foo (global, Claude): ~/.claude/skills (git clone failed)
```

- **Updated**: the source folder changed, so the skill was replaced.
- **Up to date**: the source folder is unchanged, so the skill's files were left untouched. A commit that only changes other paths in the same repository does not count.
- **Local changes**: the installed files were edited after installation, and they are kept.
- **Skipped**: the skill could not be checked, for example because the clone failed or it has no source metadata.

### Overwriting local changes

With terminal input, `update` asks for each skill with local changes whose source changed or whose source version is unknown:

- **Keep** (default): keep the local changes.
- **Overwrite**: replace the skill with the source.
- **Keep all remaining**: keep the local changes of this skill and of all remaining skills that the prompt asks about.
- **Overwrite all remaining**: overwrite this skill and all remaining skills that the prompt asks about.

`update` does not ask about a skill with local changes whose source is unchanged. It keeps the skill, and the result line shows how to overwrite it:

```
🟨 Local changes: riper-5 (global, Claude): ~/.claude/skills (source unchanged - use --overwrite-local to overwrite)
```

Ctrl+C stops `update`. The skills that were updated before it stay updated, and the remaining skills are not changed. Without terminal input, the skills with local changes are kept.

Use `--overwrite-local` to overwrite the skills with local changes without a prompt. It also overwrites a skill whose source is unchanged, so the skill goes back to the source version. The skills without local changes are handled as usual: an up-to-date skill stays untouched, and a skill whose source changed is updated.

```bash
aiskills update --overwrite-local           # Overwrite all skills with local changes
aiskills update --overwrite-local commit    # Overwrite the local changes of one skill
```

Use `--force` (`-f`) to update all skills regardless, also the skills that are up to date. `--force` wins over `--overwrite-local`.

```bash
aiskills update --force commit
```

### Choosing the scope

When the skills to update exist in both global and project scope, `update` asks the scope (`global`, `project` or `both`). With skill names, it asks only when the named skills exist in both scopes. When they exist in one scope only, that scope is used without a prompt.

Use `--project` (`-p`) and/or `--global` (`-g`) to choose the scope without a prompt:

```bash
aiskills update --project          # Project skills only
aiskills update --global commit    # The commit skill in global scope only
aiskills update --project --global # Both scopes
```

Without terminal input (for example in Continuous Integration (CI)) and without these flags, both scopes are updated.

`.aiskills.json` records what the check needs:

- `commit`: the Git commit the installed content came from (Git sources only)
- `sourceHash`: the Git tree hash of the source skill folder
- `installedHash`: the Git tree hash of the installed files, leaving out `.git`, `.aiskills.json`, `.DS_Store`, `Thumbs.db` and `desktop.ini`
- `checkedAt`: when `update` last checked the skill (global skills only, so project repositories do not get a diff on every run)

Skills installed by an older version of `aiskills` have no recorded version. Their next update replaces them and records one. Versions are computed with Git, also for local sources. A skill whose version cannot be recorded is updated on every run, as before. That happens when Git is not available, or when the source folder contains a symbolic link, because the link may point outside the folder.

`install`, `update`, `search` and `sync` copy a skill folder without any `.git` entry, so a skill at the root of its repository does not become an embedded Git repository in a project that commits its skills.

See https://ai-skills.kevinly.dev/docs/commands/update for the full details.

## Cleaning up skills

`aiskills cleanup` removes installed skills that their source no longer has. It checks only skills that `aiskills` installed, that is skills with `.aiskills.json`. It clones each repository and branch once, as `update` does, and prints one result line for each skill that is not in its source.

```
🟥 Orphaned:    old-skill (global, Claude): ~/.claude/skills (SKILL.md not found in source at skills/old-skill)
🟨 Moved:       review (global, Claude): ~/.claude/skills (now at plugins/dev/skills/review - re-install to track it)
⬜ Not checked: foo (global, Claude): ~/.claude/skills (git clone failed)
```

- **Orphaned**: the source no longer has the skill's `SKILL.md`. For a local source, the folder exists but has no `SKILL.md`. Only orphaned skills are removed.
- **Moved**: the recorded path has no `SKILL.md`, but a skill folder with the same name is at another path in the repository. The skill is kept. Re-install it to track the new path.
- **Not checked**: the clone failed, the recorded branch is missing, or the local source folder does not exist (for example, a drive that is not mounted). The skill is kept.

In a terminal, `cleanup` shows the orphaned skills with all of them selected. Unselect the skills to keep, then confirm. Use `--yes` (`-y`) to remove all orphaned skills without a prompt:

```bash
aiskills cleanup                 # Select and confirm
aiskills cleanup --yes           # Remove all orphaned skills
aiskills cleanup --project --yes # Remove orphaned project skills
```

Without terminal input and without `--yes`, `cleanup` only lists the orphaned skills. `--project` and `--global` choose the scope as they do for `update`. With `--yes` and without these flags, both scopes are checked.

## Skill groups

Many skill repositories put their skills into groups with a plugin manifest. For example, `anthropics/skills` has the groups `document-skills` and `example-skills`. `aiskills install` keeps the group of each skill, and you can name a skill as `group:skill`.

`aiskills` takes the group from the source repository:

1. `.claude-plugin/marketplace.json`: each plugin gives its `name` to the skills in its `skills` list, or to all skills under its `source` folder.
2. Otherwise, the nearest plugin manifest above the skill: `.claude-plugin/plugin.json`, `.codex-plugin/plugin.json`, `.cursor-plugin/plugin.json`, or a root `plugin.json` with the [Agent Plugins](https://agent-plugins.org) `$schema`.

A skill with no manifest above it has no group. The group is recorded as `group` in `.aiskills.json`.

How a grouped skill is installed depends on the agent:

| Agent             | Installed as                                                     | Name in the agent |
|-------------------|------------------------------------------------------------------|-------------------|
| Claude, Codex     | `<group>/.claude-plugin/plugin.json` + `<group>/skills/<skill>/` | `group:skill`     |
| All other agents  | `<skill>/`                                                       | `skill`           |

Claude Code and Codex load such a group folder as a plugin, with no install step. A project group folder in `.claude/skills/` loads in Claude Code only after you accept the workspace trust dialog, and only when you start Claude Code in the project root.

`read`, `remove`, `sync` and `update` accept 3 forms of a name:

```bash
aiskills read document-skills:pdf --agent claude --project  # One skill in a group
aiskills read pdf --agent claude --project                  # The same skill, when no other group has a skill named pdf
aiskills remove document-skills --agent all --project       # All skills in the group
```

A name that is in more than one group is an error that lists the choices, for example `one:review, two:review`. `list`, `search` and `AGENTS.md` show grouped skills as `group:skill`.

Clashes:

- In a flat folder, 2 groups can have a skill with the same name. Without `--yes`, `install` asks what to do, and `Rename` suggests `group-skill`. With `--yes`, `install` and `sync` skip the second skill, print a warning, and `install` lists the skipped skills at the end. Installing the same skill again still replaces it.
- In the Claude and Codex directories, a group and a skill with the same name need the same folder. `install` and `sync` refuse such a skill or group with an error and change nothing.
- Codex reads both `.codex/skills/` and `.agents/skills/`. If you install a grouped skill for both Codex and Universal, Codex can list it twice, and `install` warns about it.

## Git Authentication

`install`, `update`, and `search` share one clone implementation. For a `github.com` repository, in any URL form (`https://github.com/...`, `git@github.com:...` or `git://github.com/...`), it escalates through the available authentication methods instead of giving up after the first failure:

| Order | Method              | What it does                                                       |
|-------|---------------------|--------------------------------------------------------------------|
| 1     | `anonymous`         | https with credential helpers disabled (public repos)              |
| 2     | `ssh`               | `git@github.com:owner/repo.git` (may prompt for a key passphrase)  |
| 3     | `gh`                | `gh` used as a git credential helper                               |
| 4     | `credential-helper` | https with the configured git credential helper                    |
| 5     | `interactive`       | asks first, then hands the terminal to git for its own prompt      |

Methods that are not available are left out, for example `gh` when the `gh` CLI is not installed. When a skill records the method that worked last time, `update` tries that method first and then the rest in the order above. `interactive` always stays last.

The failure is only reported after every method has been tried, and the report says what was attempted. The interactive step only runs when stdin is a TTY and `--yes` was not passed, so CI and piped runs fail with the report instead of hanging.

`ai-skills` never reads or stores credentials itself - git does its own prompting, and a personal access token works as the password.

See https://ai-skills.kevinly.dev/docs/git-authentication for the full details.

## Skill Format

Each skill is a directory containing a `SKILL.md` file with YAML frontmatter:

```
my-skill/
├── SKILL.md
└── (optional additional files)
```

`SKILL.md` format:

```markdown
---
name: my-skill
description: What this skill does
---

Instructions and context for the AI agent...
```

## Skill Directories

Skills are searched in the following directories, in priority order:

| Priority | Path                            | Scope                             |
|----------|---------------------------------|-----------------------------------|
| 1        | `./.agents/skills/`             | Project universal and Antigravity |
| 2        | `./.claude/skills/`             | Project Claude                    |
| 3        | `./.codex/skills/`              | Project Codex                     |
| 4        | `./.github/skills/`             | Project Copilot                   |
| 5        | `./.cursor/skills/`             | Project Cursor                    |
| 6        | `./.gemini/skills/`             | Project Gemini                    |
| 7        | `./.windsurf/skills/`           | Project Windsurf                  |
| 8        | `~/.agents/skills/`             | Global universal                  |
| 9        | `~/.claude/skills/`             | Global Claude                     |
| 10       | `~/.codex/skills/`              | Global Codex                      |
| 11       | `~/.copilot/skills/`            | Global Copilot                    |
| 12       | `~/.cursor/skills/`             | Global Cursor                     |
| 13       | `~/.gemini/config/skills/`      | Global Antigravity                |
| 14       | `~/.gemini/skills/`             | Global Gemini                     |
| 15       | `~/.codeium/windsurf/skills/`   | Global Windsurf                   |

Global paths follow the environment variables in [Custom Global Config Locations](#custom-global-config-locations) when they are set. When the current directory is your home directory, the project entries are left out because they resolve to the same paths as the global ones.

In the Claude and Codex directories, a grouped skill is in `<group>/skills/<skill>/` (see [Skill groups](#skill-groups)).

Skills in multiple directories are all shown by `list`. For `read`, use `--agent` with `--project`/`--global` to target specific directories.

## Project Structure

```
├── modules/
│   ├── ai-skills-core/  # Domain types, skill discovery, YAML parsing, metadata I/O
│   └── ai-skills-cli/   # CLI entry point and commands (decline + cue4s)
├── build.sbt
└── project/
    ├── build.properties
    └── plugins.sbt
```

## License

See [LICENSE](LICENSE) for details.
