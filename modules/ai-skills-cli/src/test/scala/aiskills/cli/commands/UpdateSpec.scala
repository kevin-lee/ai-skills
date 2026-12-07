package aiskills.cli.commands

import aiskills.core.{*, given}
import aiskills.core.utils.{SkillHash, SkillMetadata, Yaml}
import cats.syntax.all.*
import GitClone.{CloneError, CloneRequest, CloneSuccess, Interactivity}
import Update.{
  GitUpdateError,
  LocalChangeAction,
  LocalChangeBulk,
  LocalChangeChoice,
  LocalState,
  ResolvedUpdateSource,
  ResultStatus,
  ScopeDecision,
  ScopeTargets,
  SourceState,
  SwitchBranchChoice,
  UpdateDecision,
  UpdateMode,
  UpdateSourceError
}
import scala.util.Try
import hedgehog.*
import hedgehog.runner.*

object UpdateSpec extends Properties {

  override def tests: List[Test] = List(
    example("groupGitSkills distinguishes branches and coalesces repository address forms", testBranchGrouping),
    example("successful source resolution preserves the selected branch", testSourceSuccess),
    example("missing branch can switch once with the working authentication method", testAcceptSwitch),
    example("declining a switch preserves the selection", testDeclineSwitch),
    example("noninteractive missing branch never prompts", testNoninteractiveSwitch),
    example("ordinary clone and invalid-branch failures never offer switching", testNoSwitchOnFailures),
    example("failed default clone does not clear the branch selection", testFallbackFailure),
    example("Git replacement preserves names and records the effective branch", testGitReplacement),
    example("preparation failure preserves the installed skill and metadata", testPreparationFailure),
    example("replacement failure restores the original installation", testReplacementRollback),
    example("rollback failure retains and identifies the recovery backup", testRollbackFailure),
    example("mixed repository group updates only skills present at their subpaths", testPartialGroup),
    example("decideUpdate follows the version and local-change table", testDecisionTable),
    example("sourceState and localState compare recorded and current hashes", testStates),
    example("versionChange describes forced, changed, unrecorded and unknown versions", testVersionChange),
    example("statusLabel pads every status to the same width", testStatusLabel),
    example("checkedAtFor records the time for global skills only", testCheckedAtFor),
    example("decideScope uses the scope flags without a prompt", testDecideScopeFlags),
    example("decideScope uses both scopes without a terminal", testDecideScopeNoTerminal),
    example("decideScope resolves one scope without a prompt", testDecideScopeResolved),
    example("decideScope asks when the targets are in both scopes", testDecideScopeAsk),
    example(
      "decideScope lets the scope flags win over no terminal and one-scope targets",
      testDecideScopeFlagPriority,
    ),
    example("scopeTargets keeps every skill when no name and no flag is given", testScopeTargetsAll),
    example("scopeTargets keeps only the flag scopes", testScopeTargetsFlags),
    example(
      "scopeTargets keeps the requested names in both scopes and reports unknown names",
      testScopeTargetsNames,
    ),
    example("scopeTargets reports a name that is only in the other scope as missing", testScopeTargetsOtherScope),
    example("resolveScope returns the locations of Use and Resolved", testResolveScope),
    example("a scope flag leaves the skills of the other scope untouched", testScopeFlagFilters),
    example("both scope flags update the project skill", testBothScopeFlags),
    example("an unchanged source leaves an up-to-date skill untouched", testUnchangedSource),
    example("a commit to another path keeps a skill up to date", testCommitToOtherPath),
    example("local edits with an unchanged source are kept", testLocalEditUnchangedSource),
    example("local edits with a changed source are kept until forced", testLocalEditChangedSource),
    example(
      "resolveLocalChange never asks for an unchanged source, keeps without a terminal and follows the answers",
      testResolveLocalChange,
    ),
    example("sourceStateText and localChangesDetail describe the source state", testLocalChangesTexts),
    example("updatedDetail says when local changes were overwritten", testUpdatedDetail),
    example(
      "OverwriteLocal replaces an edited skill with an unchanged source and leaves a clean skill untouched",
      testOverwriteLocalUnchangedSource,
    ),
    example("OverwriteLocal replaces an edited skill with a changed source", testOverwriteLocalChangedSource),
    example("OverwriteLocal replaces an edited skill from a local source", testOverwriteLocalLocalSource),
    example(
      "the prompt asks only for edited skills with a changed source and follows each answer",
      testPromptPerSkill,
    ),
    example(
      "Overwrite all remaining asks once and leaves an edited skill with an unchanged source",
      testPromptOverwriteAll,
    ),
    example("Keep all remaining asks once and keeps every edited skill", testPromptKeepAll),
    example("OverwriteLocal and Force never ask", testFlagsNeverAsk),
    example("the prompt asks for an edited skill whose source version is unknown", testPromptUnknownSource),
    example(
      "the prompt skips an edited local-source skill whose source is unchanged and shows the instruction",
      testPromptSkipsUnchangedLocalSource,
    ),
    example("the result lines and the summary hint name --overwrite-local", testResultLines),
    example("a local source is versioned like a Git source", testLocalSourceVersioning),
    example("updating a repo-root skill leaves out the clone's .git", testRepoRootGitLeftOut),
    example("updating a local skill whose source is a Git working tree leaves out its .git", testLocalGitLeftOut),
    // normalizeRepoUrl
    example("normalizeRepoUrl: normalizes HTTPS GitHub URL", testNormalizeHttps),
    example("normalizeRepoUrl: normalizes HTTPS GitHub URL with .git", testNormalizeHttpsDotGit),
    example("normalizeRepoUrl: normalizes SSH GitHub URL", testNormalizeSsh),
    example("normalizeRepoUrl: normalizes SSH GitHub URL without .git", testNormalizeSshNoDotGit),
    example("normalizeRepoUrl: HTTPS and SSH normalize to the same value", testHttpsSshSame),
    example("normalizeRepoUrl: normalizes HTTP URL", testNormalizeHttp),
    example("normalizeRepoUrl: normalizes git:// URL", testNormalizeGitProtocol),
    example("normalizeRepoUrl: normalizes non-GitHub host", testNormalizeGitLab),
    example("normalizeRepoUrl: strips trailing slash", testNormalizeTrailingSlash),
    example("normalizeRepoUrl: lowercases", testNormalizeLowercase),
    example("normalizeRepoUrl: handles unknown format", testNormalizeUnknown),
  )

  private def testNormalizeHttps: Result =
    Update.normalizeRepoUrl(RepoUrl("https://github.com/owner/repo")) ==== "github.com/owner/repo"

  private def testNormalizeHttpsDotGit: Result =
    Update.normalizeRepoUrl(RepoUrl("https://github.com/owner/repo.git")) ==== "github.com/owner/repo"

  private def testNormalizeSsh: Result =
    Update.normalizeRepoUrl(RepoUrl("git@github.com:owner/repo.git")) ==== "github.com/owner/repo"

  private def testNormalizeSshNoDotGit: Result =
    Update.normalizeRepoUrl(RepoUrl("git@github.com:owner/repo")) ==== "github.com/owner/repo"

  private def testHttpsSshSame: Result = {
    val https = Update.normalizeRepoUrl(RepoUrl("https://github.com/anthropics/skills"))
    val ssh   = Update.normalizeRepoUrl(RepoUrl("git@github.com:anthropics/skills.git"))
    https ==== ssh
  }

  private def testNormalizeHttp: Result =
    Update.normalizeRepoUrl(RepoUrl("http://github.com/owner/repo")) ==== "github.com/owner/repo"

  private def testNormalizeGitProtocol: Result =
    Update.normalizeRepoUrl(RepoUrl("git://github.com/owner/repo.git")) ==== "github.com/owner/repo"

  private def testNormalizeGitLab: Result =
    Update.normalizeRepoUrl(RepoUrl("https://gitlab.com/group/project")) ==== "gitlab.com/group/project"

  private def testNormalizeTrailingSlash: Result =
    Update.normalizeRepoUrl(RepoUrl("https://github.com/owner/repo/")) ==== "github.com/owner/repo"

  private def testNormalizeLowercase: Result =
    Update.normalizeRepoUrl(RepoUrl("https://github.com/Owner/Repo")) ==== "github.com/owner/repo"

  private def testNormalizeUnknown: Result =
    Update.normalizeRepoUrl(RepoUrl("some-custom-url")) ==== "some-custom-url"
  private val selectedBranch               = GitBranch("feature/New-Skill")
  private val repoUrl                      = RepoUrl("https://github.com/owner/repo")
  private val cloneSuccess                 = CloneSuccess(repoUrl, GitAuthMethod.Ssh)
  private val missingBranch                = CloneError.MissingBranch(
    selectedBranch,
    GitClone.CloneStrategy(
      GitAuthMethod.Ssh,
      RepoUrl("git@github.com:owner/repo.git"),
      GitClone.CredentialHelperMode.Default,
      GitClone.TerminalPrompt.Allowed
    )
  )
  private val cloneFailure                 = CloneError.Failed(
    GitClone.CloneFailure(
      Nil,
      GitClone.CloneCapabilities(
        GitClone.GhCliStatus.Unavailable,
        GitClone.CredentialHelperStatus.NotConfigured,
        Interactivity.NotAllowed
      ),
      none[RepoUrl]
    )
  )

  private def request(interactivity: Interactivity): CloneRequest = CloneRequest(
    repoUrl,
    os.pwd / "repo",
    selectedBranch.some,
    none[GitAuthMethod],
    interactivity,
    GitClone.CloneTexts("cloning", "cloned", "failed")
  )

  private def metadata(branch: Option[GitBranch], subpath: Option[String]): SkillSourceMetadata = {
    SkillSourceMetadata(
      name = "renamed".some,
      source = "owner/repo",
      sourceType = SkillSourceType.Git,
      repoUrl = repoUrl.some,
      branch = branch,
      authMethod = GitAuthMethod.Ssh.some,
      subpath = subpath,
      localPath = none[String],
      commit = none[GitCommitHash],
      sourceHash = none[ContentHash],
      installedHash = none[ContentHash],
      installedAt = "2026-09-05T12:53:00.000Z",
      checkedAt = none[String],
    )
  }

  private def testBranchGrouping: Result = {
    val skill    = Skill("demo", "", SkillLocation.Project, Agent.Claude, os.pwd / "demo")
    val selected = metadata(selectedBranch.some, "skills/demo".some)
    val inputs   = List(
      skill                            -> selected,
      skill.copy(agent = Agent.Cursor) -> selected.withRepoUrl(RepoUrl("git@github.com:owner/repo.git").some),
      skill                            -> selected.withBranch(GitBranch("feature/new-skill").some),
      skill                            -> selected.withBranch(GitBranch("main").some),
      skill                            -> selected.withBranch(none[GitBranch]),
    )
    val groups   = Update.groupGitSkills(inputs)
    Result.all(
      List(
        groups.size ==== 4,
        groups.get(Update.RepoBranchKey("github.com/owner/repo", selectedBranch.some)).map(_.size) ==== Some(2),
        groups.valuesIterator.map(_.size).sum ==== inputs.size,
      )
    )
  }

  private def testSourceSuccess: Result = {
    val calls    = List.newBuilder[String]
    val original = request(Interactivity.Allowed)
    val result   = Update.resolveUpdateSource(
      original,
      List("demo"),
      r => {
        calls += s"clone:${r.branch.map(_.value)}"
        cloneSuccess.asRight
      },
      (_, _, _) => {
        calls += "prompt"
        SwitchBranchChoice.UseDefaultBranch
      }
    )
    Result.all(
      List(
        result ==== Right(ResolvedUpdateSource(cloneSuccess, selectedBranch.some)),
        calls.result() ==== List(s"clone:${selectedBranch.some.map(_.value)}")
      )
    )
  }

  private def testAcceptSwitch: Result = {
    val calls    = List.newBuilder[String]
    val original = request(Interactivity.Allowed)
    val labels   = List("demo (Claude, project)", "demo (Cursor, global)")
    val result   = Update.resolveUpdateSource(
      original,
      labels,
      r => {
        r.branch match {
          case Some(_) =>
            calls += "branch clone"
            missingBranch.asLeft
          case None =>
            calls += s"default clone:${r.targetPath.last}:${r.preferred}"
            cloneSuccess.asRight
        }
      },
      (repo, branch, selected) => {
        calls += s"prompt:${repo.value}:${branch.value}:${selected.mkString(",")}"
        SwitchBranchChoice.UseDefaultBranch
      }
    )
    Result.all(
      List(
        result ==== Right(ResolvedUpdateSource(cloneSuccess, none[GitBranch])),
        calls.result() ==== List(
          "branch clone",
          s"prompt:${repoUrl.value}:${selectedBranch.value}:${labels.mkString(",")}",
          s"default clone:default-repo:${GitAuthMethod.Ssh.some}"
        )
      )
    )
  }

  private def testDeclineSwitch: Result = {
    val calls  = List.newBuilder[String]
    val result = Update.resolveUpdateSource(
      request(Interactivity.Allowed),
      Nil,
      _ => {
        calls += "clone"
        missingBranch.asLeft
      },
      (_, _, _) => {
        calls += "prompt"
        SwitchBranchChoice.KeepBranch
      }
    )
    Result.all(
      List(
        result ==== Left(UpdateSourceError.BranchRetained(selectedBranch)),
        calls.result() ==== List("clone", "prompt")
      )
    )
  }

  private def testNoninteractiveSwitch: Result = {
    val calls  = List.newBuilder[String]
    val result = Update.resolveUpdateSource(
      request(Interactivity.NotAllowed),
      Nil,
      _ => {
        calls += "clone"
        missingBranch.asLeft
      },
      (_, _, _) => {
        calls += "unexpected prompt"
        SwitchBranchChoice.UseDefaultBranch
      }
    )
    Result.all(
      List(result ==== Left(UpdateSourceError.BranchRetained(selectedBranch)), calls.result() ==== List("clone"))
    )
  }

  private def testNoSwitchOnFailures: Result = {
    Result.all(List(cloneFailure, CloneError.InvalidBranch(GitBranch("bad branch"), "invalid")).map { error =>
      val calls  = List.newBuilder[String]
      val result = Update.resolveUpdateSource(
        request(Interactivity.Allowed),
        Nil,
        _ => error.asLeft,
        (_, _, _) => {
          calls += "unexpected prompt"
          SwitchBranchChoice.UseDefaultBranch
        }
      )
      Result.all(List(result ==== Left(UpdateSourceError.CloneFailed(error)), calls.result() ==== Nil))
    })
  }

  private def testFallbackFailure: Result = {
    val calls    = List.newBuilder[String]
    val original = request(Interactivity.Allowed)
    val result   = Update.resolveUpdateSource(
      original,
      Nil,
      r => {
        calls += r.branch.fold("default")(_.value)
        if (r.branch.isDefined) missingBranch.asLeft else cloneFailure.asLeft
      },
      (_, _, _) => {
        calls += "prompt"
        SwitchBranchChoice.UseDefaultBranch
      }
    )
    Result.all(
      List(
        result ==== Left(UpdateSourceError.CloneFailed(cloneFailure)),
        original.branch ==== selectedBranch.some,
        calls.result() ==== List(selectedBranch.value, "prompt", "default")
      )
    )
  }

  private def withTemp(test: os.Path => Result): Result = {
    val dir = os.temp.dir(prefix = "aiskills-update-test-")
    try { test(dir) }
    finally { os.remove.all(dir) }
  }

  private def writeSkill(path: os.Path, body: String): Unit = {
    os.makeDir.all(path)
    os.write(path / "SKILL.md", s"---\nname: original\ndescription: test\n---\n$body\n")
  }

  private def testGitReplacement: Result = withTemp { dir =>
    val target       = dir / "installed"
    val source       = dir / "source"
    writeSkill(target, "old")
    writeSkill(source, "new")
    val original     = metadata(selectedBranch.some, "skills/demo".some)
    SkillMetadata.writeSkillMetadata(target, original)
    val regular      = Update.installGitUpdate(target, source, original)
    val regularMeta  = SkillMetadata.readSkillMetadata(target)
    val regularHash  = SkillHash.directoryHash(target).toOption
    val switched     = original.withBranch(none[GitBranch])
    val result       = Update.installGitUpdate(target, source, switched)
    val switchedMeta = SkillMetadata.readSkillMetadata(target)
    Result.all(
      List(
        regular ==== Right(()),
        regularMeta.map(_.withInstalledHash(none[ContentHash])) ==== Some(original),
        Result.assert(regularHash.isDefined).log("Expected a directory hash"),
        regularMeta.flatMap(_.installedHash) ==== regularHash,
        result ==== Right(()),
        switchedMeta.map(_.withInstalledHash(none[ContentHash])) ==== Some(switched),
        switchedMeta.flatMap(_.installedHash) ==== SkillHash.directoryHash(target).toOption,
        Yaml.extractYamlField(os.read(target / "SKILL.md"), "name") ==== "renamed",
        Result.assert(os.read(target / "SKILL.md").contains("new")),
        Result.assert(!os.list(dir).exists(_.last.startsWith(".aiskills-update-"))),
      )
    )
  }

  private def testPreparationFailure: Result = withTemp { dir =>
    val target   = dir / "installed"
    writeSkill(target, "old")
    val original = metadata(selectedBranch.some, none[String])
    SkillMetadata.writeSkillMetadata(target, original)
    val before   = os.read(target / "SKILL.md")
    val result   = Update.installGitUpdate(target, dir / "missing-source", original.withBranch(none[GitBranch]))
    val isPreparationFailure = result match {
      case Left(GitUpdateError.PreparationFailed(_)) => true
      case Left(GitUpdateError.ReplacementFailed(_) | GitUpdateError.RollbackFailed(_, _)) | Right(_) => false
    }
    Result.all(
      List(
        Result.assert(isPreparationFailure),
        os.read(target / "SKILL.md") ==== before,
        SkillMetadata.readSkillMetadata(target) ==== Some(original)
      )
    )
  }

  private def testReplacementRollback: Result = withTemp { dir =>
    val target    = dir / "installed"
    val candidate = dir / "candidate"
    val backup    = dir / "backup"
    writeSkill(target, "old")
    writeSkill(candidate, "new")
    val original  = metadata(selectedBranch.some, none[String])
    SkillMetadata.writeSkillMetadata(target, original)
    val result    = Update.replaceGitUpdate(
      target,
      candidate,
      backup,
      (from, to) => {
        if (from === candidate) "injected replacement failure".asLeft
        else Try(os.move(from, to)).toEither.left.map(_.toString)
      }
    )
    Result.all(
      List(
        result ==== Left(GitUpdateError.ReplacementFailed("injected replacement failure")),
        SkillMetadata.readSkillMetadata(target) ==== Some(original),
        Result.assert(os.read(target / "SKILL.md").contains("old")),
        Result.assert(!os.exists(backup))
      )
    )
  }

  private def testRollbackFailure: Result = withTemp { dir =>
    val target    = dir / "installed"
    val candidate = dir / "candidate"
    val backup    = dir / "backup"
    writeSkill(target, "old")
    writeSkill(candidate, "new")
    val original  = metadata(selectedBranch.some, none[String])
    SkillMetadata.writeSkillMetadata(target, original)
    val result    = Update.replaceGitUpdate(
      target,
      candidate,
      backup,
      (from, to) => {
        if (from === target) Try(os.move(from, to)).toEither.left.map(_.toString)
        else "injected move failure".asLeft
      }
    )
    Result.all(
      List(
        result ==== Left(
          GitUpdateError.RollbackFailed(backup, "injected move failure. Rollback failed: injected move failure")
        ),
        SkillMetadata.readSkillMetadata(backup) ==== Some(original),
        Result.assert(os.read(backup / "SKILL.md").contains("old")),
      )
    )
  }

  private def git(cwd: os.Path, args: List[String]): Unit = {
    val _ = os
      .proc(
        "git",
        "-c",
        "user.name=Branch Test",
        "-c",
        "user.email=branch-test@example.invalid",
        "-c",
        "commit.gpgsign=false",
        "-c",
        "core.hooksPath=/dev/null",
        args
      )
      .call(cwd = cwd, stdout = os.Pipe, stderr = os.Pipe)
  }

  private def commitAll(repo: os.Path, message: String): Unit = {
    git(repo, List("add", "."))
    git(repo, List("commit", "-m", message))
  }

  final private case class GitFixture(repo: os.Path, project: os.Path, skillsDir: os.Path)

  /** A `file://` remote with `skills/present` on its `trunk` branch, and a project to install into. */
  private def gitFixture(dir: os.Path): GitFixture = {
    val repo    = dir / "remote"
    writeSkill(repo / "skills" / "present", "new default content")
    git(repo, List("init", "--initial-branch=trunk"))
    commitAll(repo, "Default skills")
    val project = dir / "project"
    GitFixture(repo, project, project / ".claude" / "skills")
  }

  private def fileRemoteMetadata(repo: os.Path, subpath: String): SkillSourceMetadata =
    metadata(none[GitBranch], subpath.some).withRepoUrl(RepoUrl(s"file://$repo").some)

  private def runUpdate(project: os.Path, names: List[String], mode: UpdateMode, locations: Set[SkillLocation]): Unit =
    os.dynamicPwd.withValue(project) { Update.updateSkills(names, mode, locations) }

  /** Install `skills/present` as a project skill with legacy metadata, then update it once to record versions. */
  private def installPresent(dir: os.Path, fixture: GitFixture): os.Path = {
    val installed = fixture.skillsDir / s"${dir.last}-present"
    writeSkill(installed, "old present")
    SkillMetadata.writeSkillMetadata(installed, fileRemoteMetadata(fixture.repo, "skills/present"))
    runUpdate(fixture.project, List(installed.last), UpdateMode.Normal, Set(SkillLocation.Project))
    installed
  }

  private def testPartialGroup: Result = withTemp { dir =>
    val fixture       = gitFixture(dir)
    val presentName   = s"${dir.last}-present"
    val missingName   = s"${dir.last}-missing"
    val present       = fixture.skillsDir / presentName
    val missing       = fixture.skillsDir / missingName
    writeSkill(present, "old present")
    writeSkill(missing, "old missing")
    val presentMeta   = fileRemoteMetadata(fixture.repo, "skills/present")
    val missingMeta   = fileRemoteMetadata(fixture.repo, "skills/missing")
    SkillMetadata.writeSkillMetadata(present, presentMeta)
    SkillMetadata.writeSkillMetadata(missing, missingMeta)
    val missingBefore = os.read(missing / "SKILL.md")
    runUpdate(fixture.project, List(presentName, missingName), UpdateMode.Normal, Set(SkillLocation.Project))
    Result.all(
      List(
        Result.assert(os.read(present / "SKILL.md").contains("new default content")),
        SkillMetadata.readSkillMetadata(present).flatMap(_.branch) ==== none[GitBranch],
        Result.assert(SkillMetadata.readSkillMetadata(present).flatMap(_.sourceHash).isDefined),
        os.read(missing / "SKILL.md") ==== missingBefore,
        SkillMetadata.readSkillMetadata(missing) ==== Some(missingMeta),
      )
    )
  }

  private val hashA = ContentHash("1234567890abcdef1234567890abcdef12345678")
  private val hashB = ContentHash("abcdef0123456789abcdef0123456789abcdef01")

  private def testDecisionTable: Result = {
    val normal = List(
      (SourceState.Unchanged, LocalState.Clean, UpdateDecision.UpToDate),
      (SourceState.Unchanged, LocalState.Unknown, UpdateDecision.UpToDate),
      (SourceState.Unchanged, LocalState.Modified, UpdateDecision.KeepLocalChanges(SourceState.Unchanged)),
      (SourceState.Changed, LocalState.Clean, UpdateDecision.Replace),
      (SourceState.Changed, LocalState.Unknown, UpdateDecision.Replace),
      (SourceState.Changed, LocalState.Modified, UpdateDecision.KeepLocalChanges(SourceState.Changed)),
      (SourceState.Unknown, LocalState.Clean, UpdateDecision.Replace),
      (SourceState.Unknown, LocalState.Unknown, UpdateDecision.Replace),
      (SourceState.Unknown, LocalState.Modified, UpdateDecision.KeepLocalChanges(SourceState.Unknown)),
    )
    Result.all(
      normal.map {
        case (source, local, expected) =>
          (Update.decideUpdate(UpdateMode.Normal, source, local) ==== expected).log(s"Normal, $source, $local")
      } ++ normal.map {
        case (source, local, _) =>
          (Update.decideUpdate(UpdateMode.Force, source, local) ==== UpdateDecision.Replace)
            .log(s"Force, $source, $local")
      } ++ normal.map {
        case (source, local, normalDecision) =>
          val expected = if local === LocalState.Modified then UpdateDecision.Replace else normalDecision
          (Update.decideUpdate(UpdateMode.OverwriteLocal, source, local) ==== expected)
            .log(s"OverwriteLocal, $source, $local")
      }
    )
  }

  private def testResolveLocalChange: Result = {
    val neverAsk: () => LocalChangeChoice                          = () => sys.error("must not ask")
    def answer(choice: LocalChangeChoice): () => LocalChangeChoice = () => choice
    val changed                                                    = SourceState.Changed
    val allBulks = List(LocalChangeBulk.Undecided, LocalChangeBulk.KeepAll, LocalChangeBulk.OverwriteAll)
    Result.all(
      List(
        Update.resolveLocalChange(changed, LocalChangeBulk.Undecided, Interactivity.NotAllowed, neverAsk) ====
          (LocalChangeAction.Keep, LocalChangeBulk.Undecided),
        Update.resolveLocalChange(changed, LocalChangeBulk.KeepAll, Interactivity.Allowed, neverAsk) ====
          (LocalChangeAction.Keep, LocalChangeBulk.KeepAll),
        Update.resolveLocalChange(changed, LocalChangeBulk.OverwriteAll, Interactivity.Allowed, neverAsk) ====
          (LocalChangeAction.Overwrite, LocalChangeBulk.OverwriteAll),
        Update.resolveLocalChange(
          changed,
          LocalChangeBulk.Undecided,
          Interactivity.Allowed,
          answer(LocalChangeChoice.Keep)
        ) ==== (LocalChangeAction.Keep, LocalChangeBulk.Undecided),
        Update.resolveLocalChange(
          changed,
          LocalChangeBulk.Undecided,
          Interactivity.Allowed,
          answer(LocalChangeChoice.Overwrite)
        ) ==== (LocalChangeAction.Overwrite, LocalChangeBulk.Undecided),
        Update.resolveLocalChange(
          changed,
          LocalChangeBulk.Undecided,
          Interactivity.Allowed,
          answer(LocalChangeChoice.KeepAll)
        ) ==== (LocalChangeAction.Keep, LocalChangeBulk.KeepAll),
        Update.resolveLocalChange(
          changed,
          LocalChangeBulk.Undecided,
          Interactivity.Allowed,
          answer(LocalChangeChoice.OverwriteAll)
        ) ==== (LocalChangeAction.Overwrite, LocalChangeBulk.OverwriteAll),
        Update.resolveLocalChange(
          SourceState.Unknown,
          LocalChangeBulk.Undecided,
          Interactivity.Allowed,
          answer(LocalChangeChoice.Overwrite)
        ) ==== (LocalChangeAction.Overwrite, LocalChangeBulk.Undecided),
      ) ++ allBulks.flatMap { bulk =>
        List(Interactivity.Allowed, Interactivity.NotAllowed).map { interactivity =>
          (Update.resolveLocalChange(SourceState.Unchanged, bulk, interactivity, neverAsk) ====
            (LocalChangeAction.Keep, bulk)).log(s"Unchanged, $bulk, $interactivity")
        }
      }
    )
  }

  private def testLocalChangesTexts: Result =
    Result.all(
      List(
        Update.sourceStateText(SourceState.Unchanged) ==== "source unchanged",
        Update.sourceStateText(SourceState.Changed) ==== "source updated",
        Update.sourceStateText(SourceState.Unknown) ==== "source version unknown",
        Update.localChangesDetail(SourceState.Unchanged) ==== "source unchanged - use --overwrite-local to overwrite",
        Update.localChangesDetail(SourceState.Changed) ==== "source updated - use --overwrite-local to overwrite",
        Update.localChangesDetail(
          SourceState.Unknown
        ) ==== "source version unknown - use --overwrite-local to overwrite",
      )
    )

  private def testUpdatedDetail: Result =
    Result.all(
      List(
        Update.updatedDetail(hashA.some, hashB.some, LocalState.Clean) ==== "1234567 → abcdef0",
        Update.updatedDetail(hashA.some, hashA.some, LocalState.Clean) ==== "forced",
        Update.updatedDetail(hashA.some, hashA.some, LocalState.Unknown) ==== "forced",
        Update.updatedDetail(hashA.some, hashA.some, LocalState.Modified) ==== "local changes overwritten",
        Update.updatedDetail(hashA.some, hashB.some, LocalState.Modified) ====
          "1234567 → abcdef0, local changes overwritten",
        Update.updatedDetail(hashA.some, none[ContentHash], LocalState.Modified) ====
          "version unknown, local changes overwritten",
      )
    )

  private def testStates: Result =
    Result.all(
      List(
        Update.sourceState(hashA.some, hashA.some) ==== SourceState.Unchanged,
        Update.sourceState(hashA.some, hashB.some) ==== SourceState.Changed,
        Update.sourceState(hashA.some, none[ContentHash]) ==== SourceState.Unknown,
        Update.sourceState(none[ContentHash], hashB.some) ==== SourceState.Unknown,
        Update.sourceState(none[ContentHash], none[ContentHash]) ==== SourceState.Unknown,
        Update.localState(hashA.some, hashA.some) ==== LocalState.Clean,
        Update.localState(hashA.some, hashB.some) ==== LocalState.Modified,
        Update.localState(hashA.some, none[ContentHash]) ==== LocalState.Unknown,
        Update.localState(none[ContentHash], hashB.some) ==== LocalState.Unknown,
        Update.localState(none[ContentHash], none[ContentHash]) ==== LocalState.Unknown,
      )
    )

  private def testVersionChange: Result =
    Result.all(
      List(
        Update.versionChange(hashA.some, hashA.some) ==== "forced",
        Update.versionChange(hashA.some, hashB.some) ==== "1234567 → abcdef0",
        Update.versionChange(none[ContentHash], hashB.some) ==== "unrecorded → abcdef0",
        Update.versionChange(hashA.some, none[ContentHash]) ==== "version unknown",
        Update.versionChange(none[ContentHash], none[ContentHash]) ==== "version unknown",
      )
    )

  private def testStatusLabel: Result =
    Result.all(
      List(
        Update.statusLabel(ResultStatus.Updated) ==== "✅ Updated:      ",
        Update.statusLabel(ResultStatus.UpToDate) ==== "🟩 Up to date:   ",
        Update.statusLabel(ResultStatus.LocalChanges) ==== "🟨 Local changes:",
        Update.statusLabel(ResultStatus.Skipped) ==== "🟥 Skipped:      ",
      )
    )

  private def testCheckedAtFor: Result = {
    val now = "2026-09-27T00:00:00.000Z"
    Result.all(
      List(
        Update.checkedAtFor(SkillLocation.Global, now) ==== now.some,
        Update.checkedAtFor(SkillLocation.Project, now) ==== none[String],
      )
    )
  }

  private def scopeSkill(name: String, location: SkillLocation): Skill =
    Skill(name = name, description = "test", location = location, agent = Agent.Claude, path = os.pwd / name)

  private val bothScopeTargets: List[Skill] =
    List(scopeSkill("commit", SkillLocation.Global), scopeSkill("commit", SkillLocation.Project))

  private val scopeTargetSkills: List[Skill] =
    List(
      scopeSkill("commit", SkillLocation.Global),
      scopeSkill("review", SkillLocation.Global),
      scopeSkill("commit", SkillLocation.Project),
    )

  private def testDecideScopeFlags: Result =
    Result.all(
      List(
        Update.decideScope(bothScopeTargets, Set(SkillLocation.Project), Interactivity.Allowed) ====
          ScopeDecision.Use(List(SkillLocation.Project)),
        Update.decideScope(bothScopeTargets, Set(SkillLocation.Global), Interactivity.Allowed) ====
          ScopeDecision.Use(List(SkillLocation.Global)),
        Update.decideScope(
          bothScopeTargets,
          Set(SkillLocation.Project, SkillLocation.Global),
          Interactivity.Allowed,
        ) ==== ScopeDecision.Use(List(SkillLocation.Global, SkillLocation.Project)),
      )
    )

  private def testDecideScopeNoTerminal: Result =
    Result.all(
      List(
        Update.decideScope(bothScopeTargets, Set.empty, Interactivity.NotAllowed) ====
          ScopeDecision.Use(List(SkillLocation.Global, SkillLocation.Project)),
        Update.decideScope(
          List(scopeSkill("commit", SkillLocation.Project)),
          Set.empty,
          Interactivity.NotAllowed,
        ) ==== ScopeDecision.Use(List(SkillLocation.Global, SkillLocation.Project)),
      )
    )

  private def testDecideScopeResolved: Result =
    Result.all(
      List(
        Update.decideScope(List(scopeSkill("commit", SkillLocation.Project)), Set.empty, Interactivity.Allowed) ====
          ScopeDecision.Resolved(SkillLocation.Project),
        Update.decideScope(List(scopeSkill("commit", SkillLocation.Global)), Set.empty, Interactivity.Allowed) ====
          ScopeDecision.Resolved(SkillLocation.Global),
      )
    )

  private def testDecideScopeAsk: Result =
    Update.decideScope(bothScopeTargets, Set.empty, Interactivity.Allowed) ==== ScopeDecision.Ask

  private def testDecideScopeFlagPriority: Result =
    Result.all(
      List(
        Update.decideScope(bothScopeTargets, Set(SkillLocation.Project), Interactivity.NotAllowed) ====
          ScopeDecision.Use(List(SkillLocation.Project)),
        Update.decideScope(
          List(scopeSkill("commit", SkillLocation.Project)),
          Set(SkillLocation.Global),
          Interactivity.Allowed,
        ) ==== ScopeDecision.Use(List(SkillLocation.Global)),
      )
    )

  private def testScopeTargetsAll: Result =
    Update.scopeTargets(scopeTargetSkills, Nil, Set.empty) ==== ScopeTargets(Nil, scopeTargetSkills)

  private def testScopeTargetsFlags: Result =
    Result.all(
      List(
        Update.scopeTargets(scopeTargetSkills, Nil, Set(SkillLocation.Global)) ====
          ScopeTargets(
            Nil,
            List(scopeSkill("commit", SkillLocation.Global), scopeSkill("review", SkillLocation.Global)),
          ),
        Update.scopeTargets(scopeTargetSkills, Nil, Set(SkillLocation.Project, SkillLocation.Global)) ====
          ScopeTargets(Nil, scopeTargetSkills),
      )
    )

  private def testScopeTargetsNames: Result =
    Update.scopeTargets(scopeTargetSkills, List("commit", "unknown"), Set.empty) ====
      ScopeTargets(
        List("unknown"),
        List(scopeSkill("commit", SkillLocation.Global), scopeSkill("commit", SkillLocation.Project)),
      )

  private def testScopeTargetsOtherScope: Result =
    Update.scopeTargets(scopeTargetSkills, List("review"), Set(SkillLocation.Project)) ====
      ScopeTargets(List("review"), Nil)

  private def testResolveScope: Result =
    Result.all(
      List(
        Update.resolveScope(ScopeDecision.Use(List(SkillLocation.Global, SkillLocation.Project)), "Updating") ====
          List(SkillLocation.Global, SkillLocation.Project).asRight[Int],
        Update.resolveScope(ScopeDecision.Resolved(SkillLocation.Project), "Updating") ====
          List(SkillLocation.Project).asRight[Int],
      )
    )

  private def testScopeFlagFilters: Result = withTemp { dir =>
    val fixture      = gitFixture(dir)
    val installed    = fixture.skillsDir / s"${dir.last}-present"
    writeSkill(installed, "old present")
    SkillMetadata.writeSkillMetadata(installed, fileRemoteMetadata(fixture.repo, "skills/present"))
    runUpdate(fixture.project, List(installed.last), UpdateMode.Normal, Set(SkillLocation.Global))
    val afterGlobal  = os.read(installed / "SKILL.md")
    runUpdate(fixture.project, List(installed.last), UpdateMode.Normal, Set(SkillLocation.Project))
    val afterProject = os.read(installed / "SKILL.md")
    Result.all(
      List(
        Result.assert(afterGlobal.contains("old present")).log(s"afterGlobal: $afterGlobal"),
        Result.assert(afterProject.contains("new default content")).log(s"afterProject: $afterProject"),
      )
    )
  }

  private def testBothScopeFlags: Result = withTemp { dir =>
    val fixture   = gitFixture(dir)
    val installed = fixture.skillsDir / s"${dir.last}-present"
    writeSkill(installed, "old present")
    SkillMetadata.writeSkillMetadata(installed, fileRemoteMetadata(fixture.repo, "skills/present"))
    runUpdate(
      fixture.project,
      List(installed.last),
      UpdateMode.Normal,
      Set(SkillLocation.Project, SkillLocation.Global),
    )
    val content   = os.read(installed / "SKILL.md")
    Result.assert(content.contains("new default content")).log(s"content: $content")
  }

  private def testUnchangedSource: Result = withTemp { dir =>
    val fixture   = gitFixture(dir)
    val installed = installPresent(dir, fixture)
    val m1        = SkillMetadata.readSkillMetadata(installed)
    val content1  = os.read(installed / "SKILL.md")
    val raw1      = os.read(installed / SkillMetadata.SkillMetadataFile)
    runUpdate(fixture.project, List(installed.last), UpdateMode.Normal, Set(SkillLocation.Project))
    Result.all(
      List(
        Result.assert(m1.flatMap(_.sourceHash).isDefined).log(s"m1: $m1"),
        Result.assert(m1.flatMap(_.installedHash).isDefined).log(s"m1: $m1"),
        m1.flatMap(_.checkedAt) ==== none[String],
        os.read(installed / "SKILL.md") ==== content1,
        os.read(installed / SkillMetadata.SkillMetadataFile) ==== raw1,
      )
    )
  }

  private def testCommitToOtherPath: Result = withTemp { dir =>
    val fixture   = gitFixture(dir)
    val installed = installPresent(dir, fixture)
    val m1        = SkillMetadata.readSkillMetadata(installed)
    writeSkill(fixture.repo / "skills" / "other", "other content")
    commitAll(fixture.repo, "Add another skill")
    runUpdate(fixture.project, List(installed.last), UpdateMode.Normal, Set(SkillLocation.Project))
    Result.all(
      List(
        Result.assert(m1.flatMap(_.sourceHash).isDefined).log(s"m1: $m1"),
        SkillMetadata.readSkillMetadata(installed) ==== m1,
      )
    )
  }

  private def testLocalEditUnchangedSource: Result = withTemp { dir =>
    val fixture   = gitFixture(dir)
    val installed = installPresent(dir, fixture)
    val m1        = SkillMetadata.readSkillMetadata(installed)
    os.write.append(installed / "SKILL.md", "local edit\n")
    runUpdate(fixture.project, List(installed.last), UpdateMode.Normal, Set(SkillLocation.Project))
    Result.all(
      List(
        Result.assert(m1.flatMap(_.installedHash).isDefined).log(s"m1: $m1"),
        Result.assert(os.read(installed / "SKILL.md").contains("local edit")),
        SkillMetadata.readSkillMetadata(installed) ==== m1,
      )
    )
  }

  private def testLocalEditChangedSource: Result = withTemp { dir =>
    val fixture   = gitFixture(dir)
    val installed = installPresent(dir, fixture)
    val m1        = SkillMetadata.readSkillMetadata(installed)
    os.write.append(installed / "SKILL.md", "local edit\n")
    os.write.append(fixture.repo / "skills" / "present" / "SKILL.md", "upstream change\n")
    commitAll(fixture.repo, "Change the present skill")

    runUpdate(fixture.project, List(installed.last), UpdateMode.Normal, Set(SkillLocation.Project))
    val normalContent = os.read(installed / "SKILL.md")
    val normalMeta    = SkillMetadata.readSkillMetadata(installed)

    runUpdate(fixture.project, List(installed.last), UpdateMode.Force, Set(SkillLocation.Project))
    val forcedContent = os.read(installed / "SKILL.md")
    val forcedMeta    = SkillMetadata.readSkillMetadata(installed)

    Result.all(
      List(
        Result.assert(normalContent.contains("local edit")),
        normalMeta ==== m1,
        Result.assert(!forcedContent.contains("local edit")),
        Result.assert(forcedContent.contains("upstream change")),
        Result
          .assert(
            forcedMeta.flatMap(_.sourceHash).isDefined && forcedMeta.flatMap(_.sourceHash) =!= m1.flatMap(_.sourceHash)
          )
          .log(s"forced: $forcedMeta, m1: $m1"),
        forcedMeta.flatMap(_.installedHash) ==== SkillHash.directoryHash(installed).toOption,
      )
    )
  }

  private def runUpdateWith(
    project: os.Path,
    names: List[String],
    mode: UpdateMode,
    interactivity: Interactivity,
    ask: (Skill, SourceState) => LocalChangeChoice,
  ): Unit =
    os.dynamicPwd.withValue(project) {
      Update.updateSkillsWith(names, mode, Set(SkillLocation.Project), interactivity, ask)
    }

  /** Install `skills/present` under the name `<dir>-<suffix>` and update it once to record versions. */
  private def installPresentAs(dir: os.Path, fixture: GitFixture, suffix: String): os.Path =
    installAs(dir, fixture, suffix, "skills/present")

  /** Install the skill at `subpath` under the name `<dir>-<suffix>` and update it once to record versions. */
  private def installAs(dir: os.Path, fixture: GitFixture, suffix: String, subpath: String): os.Path = {
    val installed = fixture.skillsDir / s"${dir.last}-$suffix"
    writeSkill(installed, "old present")
    SkillMetadata.writeSkillMetadata(installed, fileRemoteMetadata(fixture.repo, subpath))
    runUpdate(fixture.project, List(installed.last), UpdateMode.Normal, Set(SkillLocation.Project))
    installed
  }

  /** Add `skills/stable`, which the tests never change, to the remote. */
  private def addStableSkill(fixture: GitFixture): Unit = {
    writeSkill(fixture.repo / "skills" / "stable", "stable content")
    commitAll(fixture.repo, "Add the stable skill")
  }

  /** Change `skills/present` in the remote. */
  private def changePresentSource(fixture: GitFixture): Unit = {
    os.write.append(fixture.repo / "skills" / "present" / "SKILL.md", "upstream change\n")
    commitAll(fixture.repo, "Change the present skill")
  }

  private val neverAsk: (Skill, SourceState) => LocalChangeChoice =
    (skill, _) => sys.error(s"must not ask for ${skill.qualifiedName}")

  private def testOverwriteLocalUnchangedSource: Result = withTemp { dir =>
    val fixture      = gitFixture(dir)
    val edited       = installPresentAs(dir, fixture, "edited")
    val clean        = installPresentAs(dir, fixture, "clean")
    os.write.append(edited / "SKILL.md", "local edit\n")
    val cleanContent = os.read(clean / "SKILL.md")
    val cleanRawMeta = os.read(clean / SkillMetadata.SkillMetadataFile)
    val editedMeta   = SkillMetadata.readSkillMetadata(edited)

    runUpdateWith(
      fixture.project,
      List(edited.last, clean.last),
      UpdateMode.OverwriteLocal,
      Interactivity.NotAllowed,
      neverAsk
    )
    val after = SkillMetadata.readSkillMetadata(edited)

    Result.all(
      List(
        Result.assert(!os.read(edited / "SKILL.md").contains("local edit")),
        Result.assert(os.read(edited / "SKILL.md").contains("new default content")),
        after.flatMap(_.installedHash) ==== SkillHash.directoryHash(edited).toOption,
        after.flatMap(_.sourceHash) ==== editedMeta.flatMap(_.sourceHash),
        os.read(clean / "SKILL.md") ==== cleanContent,
        os.read(clean / SkillMetadata.SkillMetadataFile) ==== cleanRawMeta,
      )
    )
  }

  private def testOverwriteLocalChangedSource: Result = withTemp { dir =>
    val fixture   = gitFixture(dir)
    val installed = installPresentAs(dir, fixture, "edited")
    os.write.append(installed / "SKILL.md", "local edit\n")
    os.write.append(fixture.repo / "skills" / "present" / "SKILL.md", "upstream change\n")
    commitAll(fixture.repo, "Change the present skill")

    runUpdateWith(fixture.project, List(installed.last), UpdateMode.OverwriteLocal, Interactivity.NotAllowed, neverAsk)
    val content = os.read(installed / "SKILL.md")

    Result.all(
      List(
        Result.assert(!content.contains("local edit")).log(s"content: $content"),
        Result.assert(content.contains("upstream change")).log(s"content: $content"),
        SkillMetadata.readSkillMetadata(installed).flatMap(_.installedHash) ====
          SkillHash.directoryHash(installed).toOption,
      )
    )
  }

  private def testOverwriteLocalLocalSource: Result = withTemp { dir =>
    val source    = dir / "local-source"
    writeSkill(source, "local content")
    val project   = dir / "project"
    val installed = project / ".claude" / "skills" / s"${dir.last}-local"
    writeSkill(installed, "old local")
    SkillMetadata.writeSkillMetadata(
      installed,
      SkillSourceMetadata(
        source = source.toString,
        sourceType = SkillSourceType.Local,
        repoUrl = none[RepoUrl],
        branch = none[GitBranch],
        authMethod = none[GitAuthMethod],
        subpath = none[String],
        localPath = source.toString.some,
        commit = none[GitCommitHash],
        sourceHash = none[ContentHash],
        installedHash = none[ContentHash],
        installedAt = "2026-09-05T12:53:00.000Z",
        checkedAt = none[String],
      )
    )
    runUpdate(project, List(installed.last), UpdateMode.Normal, Set(SkillLocation.Project))
    os.write.append(installed / "SKILL.md", "local edit\n")

    runUpdateWith(project, List(installed.last), UpdateMode.Normal, Interactivity.NotAllowed, neverAsk)
    val keptContent = os.read(installed / "SKILL.md")
    runUpdateWith(project, List(installed.last), UpdateMode.OverwriteLocal, Interactivity.NotAllowed, neverAsk)
    val content     = os.read(installed / "SKILL.md")

    os.write.append(installed / "SKILL.md", "second local edit\n")
    os.write.append(source / "SKILL.md", "source edit\n")
    val asked         = scala.collection.mutable.ListBuffer.empty[SourceState]
    runUpdateWith(
      project,
      List(installed.last),
      UpdateMode.Normal,
      Interactivity.Allowed,
      (_, source) => {
        asked += source
        LocalChangeChoice.Overwrite
      },
    )
    val promptContent = os.read(installed / "SKILL.md")

    Result.all(
      List(
        Result.assert(keptContent.contains("local edit")).log(s"kept: $keptContent"),
        Result.assert(!content.contains("local edit")).log(s"content: $content"),
        Result.assert(content.contains("local content")).log(s"content: $content"),
        SkillMetadata.readSkillMetadata(installed).flatMap(_.installedHash) ====
          SkillHash.directoryHash(installed).toOption,
        asked.toList ==== List(SourceState.Changed),
        Result.assert(!promptContent.contains("second local edit")).log(s"prompt: $promptContent"),
        Result.assert(promptContent.contains("source edit")).log(s"prompt: $promptContent"),
      )
    )
  }

  private def captureOut(run: => Unit): String = {
    val out = new java.io.ByteArrayOutputStream()
    Console.withOut(out)(run)
    out.toString("UTF-8")
  }

  private def testResultLines: Result = withTemp { dir =>
    val fixture      = gitFixture(dir)
    val edited       = installPresentAs(dir, fixture, "edited")
    os.write.append(edited / "SKILL.md", "local edit\n")
    val normalOut    = captureOut(
      runUpdateWith(fixture.project, List(edited.last), UpdateMode.Normal, Interactivity.NotAllowed, neverAsk)
    )
    val overwriteOut = captureOut(
      runUpdateWith(fixture.project, List(edited.last), UpdateMode.OverwriteLocal, Interactivity.NotAllowed, neverAsk)
    )
    Result.all(
      List(
        Result.assert(normalOut.contains("(source unchanged - use --overwrite-local to overwrite)")).log(normalOut),
        Result.assert(normalOut.contains("aiskills update --overwrite-local")).log(normalOut),
        Result.assert(overwriteOut.contains("(local changes overwritten)")).log(overwriteOut),
        Result.assert(overwriteOut.contains("1 updated")).log(overwriteOut),
      )
    )
  }

  private def testPromptPerSkill: Result = withTemp { dir =>
    val fixture      = gitFixture(dir)
    addStableSkill(fixture)
    val overwrite    = installPresentAs(dir, fixture, "overwrite")
    val keep         = installPresentAs(dir, fixture, "keep")
    val stable       = installAs(dir, fixture, "stable", "skills/stable")
    val clean        = installAs(dir, fixture, "clean", "skills/stable")
    os.write.append(overwrite / "SKILL.md", "local edit\n")
    os.write.append(keep / "SKILL.md", "local edit\n")
    os.write.append(stable / "SKILL.md", "local edit\n")
    changePresentSource(fixture)
    val keepMeta     = SkillMetadata.readSkillMetadata(keep)
    val stableMeta   = SkillMetadata.readSkillMetadata(stable)
    val cleanRawMeta = os.read(clean / SkillMetadata.SkillMetadataFile)
    val asked        = scala.collection.mutable.ListBuffer.empty[(String, SourceState)]

    val out = captureOut(
      runUpdateWith(
        fixture.project,
        List(overwrite.last, keep.last, stable.last, clean.last),
        UpdateMode.Normal,
        Interactivity.Allowed,
        (skill, source) => {
          asked += skill.qualifiedName -> source
          if skill.qualifiedName === overwrite.last then LocalChangeChoice.Overwrite else LocalChangeChoice.Keep
        },
      )
    )

    Result.all(
      List(
        asked.toList.sortBy(_._1) ====
          List(keep.last -> SourceState.Changed, overwrite.last -> SourceState.Changed).sortBy(_._1),
        Result.assert(!os.read(overwrite / "SKILL.md").contains("local edit")),
        Result.assert(os.read(overwrite / "SKILL.md").contains("upstream change")),
        Result.assert(os.read(stable / "SKILL.md").contains("local edit")),
        SkillMetadata.readSkillMetadata(stable) ==== stableMeta,
        Result
          .assert(out.contains(s"${stable.last} (project, Claude): .claude/skills"))
          .log(out),
        Result.assert(out.contains("(source unchanged - use --overwrite-local to overwrite)")).log(out),
        Result.assert(out.contains("aiskills update --overwrite-local")).log(out),
        SkillMetadata.readSkillMetadata(overwrite).flatMap(_.installedHash) ====
          SkillHash.directoryHash(overwrite).toOption,
        Result.assert(os.read(keep / "SKILL.md").contains("local edit")),
        SkillMetadata.readSkillMetadata(keep) ==== keepMeta,
        os.read(clean / SkillMetadata.SkillMetadataFile) ==== cleanRawMeta,
      )
    )
  }

  private def testPromptOverwriteAll: Result = withTemp { dir =>
    val fixture = gitFixture(dir)
    addStableSkill(fixture)
    val first   = installPresentAs(dir, fixture, "first")
    val stable  = installAs(dir, fixture, "stable", "skills/stable")
    val second  = installPresentAs(dir, fixture, "second")
    os.write.append(first / "SKILL.md", "local edit\n")
    os.write.append(stable / "SKILL.md", "local edit\n")
    os.write.append(second / "SKILL.md", "local edit\n")
    changePresentSource(fixture)
    val asks    = scala.collection.mutable.ListBuffer.empty[LocalChangeChoice]

    runUpdateWith(
      fixture.project,
      List(first.last, stable.last, second.last),
      UpdateMode.Normal,
      Interactivity.Allowed,
      (_, _) => {
        asks += LocalChangeChoice.OverwriteAll
        LocalChangeChoice.OverwriteAll
      },
    )

    Result.all(
      List(
        asks.size ==== 1,
        Result.assert(!os.read(first / "SKILL.md").contains("local edit")),
        Result.assert(!os.read(second / "SKILL.md").contains("local edit")),
        Result.assert(os.read(stable / "SKILL.md").contains("local edit")),
      )
    )
  }

  private def testPromptKeepAll: Result = withTemp { dir =>
    val fixture = gitFixture(dir)
    val first   = installPresentAs(dir, fixture, "first")
    val second  = installPresentAs(dir, fixture, "second")
    os.write.append(first / "SKILL.md", "local edit\n")
    os.write.append(second / "SKILL.md", "local edit\n")
    changePresentSource(fixture)
    val asks    = scala.collection.mutable.ListBuffer.empty[LocalChangeChoice]

    runUpdateWith(
      fixture.project,
      List(first.last, second.last),
      UpdateMode.Normal,
      Interactivity.Allowed,
      (_, _) => {
        asks += LocalChangeChoice.KeepAll
        LocalChangeChoice.KeepAll
      },
    )

    Result.all(
      List(
        asks.size ==== 1,
        Result.assert(os.read(first / "SKILL.md").contains("local edit")),
        Result.assert(os.read(second / "SKILL.md").contains("local edit")),
      )
    )
  }

  private def testPromptUnknownSource: Result = withTemp { dir =>
    val fixture = gitFixture(dir)
    val edited  = installPresentAs(dir, fixture, "edited")
    // Without a recorded source version, the source state is Unknown. The installed version stays recorded.
    SkillMetadata
      .readSkillMetadata(edited)
      .foreach(meta => SkillMetadata.writeSkillMetadata(edited, meta.withSourceHash(none[ContentHash])))
    os.write.append(edited / "SKILL.md", "local edit\n")
    val asked   = scala.collection.mutable.ListBuffer.empty[(String, SourceState)]

    runUpdateWith(
      fixture.project,
      List(edited.last),
      UpdateMode.Normal,
      Interactivity.Allowed,
      (skill, source) => {
        asked += skill.qualifiedName -> source
        LocalChangeChoice.Overwrite
      },
    )
    val content = os.read(edited / "SKILL.md")

    Result.all(
      List(
        asked.toList ==== List(edited.last -> SourceState.Unknown),
        Result.assert(!content.contains("local edit")).log(s"content: $content"),
        Result.assert(SkillMetadata.readSkillMetadata(edited).flatMap(_.sourceHash).isDefined),
      )
    )
  }

  private def testPromptSkipsUnchangedLocalSource: Result = withTemp { dir =>
    val source    = dir / "local-source"
    writeSkill(source, "local content")
    val project   = dir / "project"
    val installed = project / ".claude" / "skills" / s"${dir.last}-local"
    writeSkill(installed, "old local")
    SkillMetadata.writeSkillMetadata(
      installed,
      SkillSourceMetadata(
        source = source.toString,
        sourceType = SkillSourceType.Local,
        repoUrl = none[RepoUrl],
        branch = none[GitBranch],
        authMethod = none[GitAuthMethod],
        subpath = none[String],
        localPath = source.toString.some,
        commit = none[GitCommitHash],
        sourceHash = none[ContentHash],
        installedHash = none[ContentHash],
        installedAt = "2026-09-05T12:53:00.000Z",
        checkedAt = none[String],
      )
    )
    runUpdate(project, List(installed.last), UpdateMode.Normal, Set(SkillLocation.Project))
    os.write.append(installed / "SKILL.md", "local edit\n")
    val meta      = SkillMetadata.readSkillMetadata(installed)

    val out = captureOut(
      runUpdateWith(project, List(installed.last), UpdateMode.Normal, Interactivity.Allowed, neverAsk)
    )

    Result.all(
      List(
        Result.assert(meta.flatMap(_.sourceHash).isDefined).log(s"meta: $meta"),
        Result.assert(os.read(installed / "SKILL.md").contains("local edit")),
        SkillMetadata.readSkillMetadata(installed) ==== meta,
        Result.assert(out.contains("(source unchanged - use --overwrite-local to overwrite)")).log(out),
        Result.assert(out.contains("aiskills update --overwrite-local")).log(out),
      )
    )
  }

  private def testFlagsNeverAsk: Result = withTemp { dir =>
    val fixture             = gitFixture(dir)
    val edited              = installPresentAs(dir, fixture, "edited")
    os.write.append(edited / "SKILL.md", "local edit\n")
    runUpdateWith(fixture.project, List(edited.last), UpdateMode.OverwriteLocal, Interactivity.Allowed, neverAsk)
    val afterOverwriteLocal = os.read(edited / "SKILL.md")
    os.write.append(edited / "SKILL.md", "local edit\n")
    runUpdateWith(fixture.project, List(edited.last), UpdateMode.Force, Interactivity.Allowed, neverAsk)
    val afterForce          = os.read(edited / "SKILL.md")
    Result.all(
      List(
        Result.assert(!afterOverwriteLocal.contains("local edit")),
        Result.assert(!afterForce.contains("local edit")),
      )
    )
  }

  private def testLocalSourceVersioning: Result = withTemp { dir =>
    val source    = dir / "local-source"
    writeSkill(source, "local content")
    val project   = dir / "project"
    val installed = project / ".claude" / "skills" / s"${dir.last}-local"
    writeSkill(installed, "old local")
    SkillMetadata.writeSkillMetadata(
      installed,
      SkillSourceMetadata(
        source = source.toString,
        sourceType = SkillSourceType.Local,
        repoUrl = none[RepoUrl],
        branch = none[GitBranch],
        authMethod = none[GitAuthMethod],
        subpath = none[String],
        localPath = source.toString.some,
        commit = none[GitCommitHash],
        sourceHash = none[ContentHash],
        installedHash = none[ContentHash],
        installedAt = "2026-09-05T12:53:00.000Z",
        checkedAt = none[String],
      )
    )

    val sourceHash1 = SkillHash.sourceDirectoryHash(source).toOption
    runUpdate(project, List(installed.last), UpdateMode.Normal, Set(SkillLocation.Project))
    val m1          = SkillMetadata.readSkillMetadata(installed)
    runUpdate(project, List(installed.last), UpdateMode.Normal, Set(SkillLocation.Project))
    val m2          = SkillMetadata.readSkillMetadata(installed)
    os.write.append(source / "SKILL.md", "source edit\n")
    runUpdate(project, List(installed.last), UpdateMode.Normal, Set(SkillLocation.Project))
    val m3          = SkillMetadata.readSkillMetadata(installed)

    Result.all(
      List(
        Result.assert(sourceHash1.isDefined).log("Expected a source hash"),
        m1.flatMap(_.sourceHash) ==== sourceHash1,
        m2 ==== m1,
        Result.assert(os.read(installed / "SKILL.md").contains("source edit")),
        m3.flatMap(_.sourceHash) ==== SkillHash.sourceDirectoryHash(source).toOption,
      )
    )
  }

  private def testRepoRootGitLeftOut: Result = withTemp { dir =>
    val repo      = dir / "root-remote"
    writeSkill(repo, "root content")
    git(repo, List("init", "--initial-branch=trunk"))
    commitAll(repo, "Root skill")
    val project   = dir / "project"
    val installed = project / ".claude" / "skills" / s"${dir.last}-root"
    writeSkill(installed, "old root")
    // Stands for the .git an older install copied from the clone.
    os.write(installed / ".git" / "HEAD", "ref: refs/heads/trunk\n", createFolders = true)
    SkillMetadata.writeSkillMetadata(
      installed,
      metadata(none[GitBranch], none[String]).withRepoUrl(RepoUrl(s"file://$repo").some),
    )

    runUpdate(project, List(installed.last), UpdateMode.Normal, Set(SkillLocation.Project))
    val gitAfterUpdate = os.exists(installed / ".git")
    val content        = os.read(installed / "SKILL.md")
    val meta           = SkillMetadata.readSkillMetadata(installed)
    val hash           = SkillHash.directoryHash(installed).toOption
    runUpdate(project, List(installed.last), UpdateMode.Force, Set(SkillLocation.Project))

    Result.all(
      List(
        Result.assert(!gitAfterUpdate).log("Expected no .git after update"),
        Result.assert(content.contains("root content")).log(s"SKILL.md: $content"),
        meta.flatMap(_.installedHash) ==== hash,
        Result.assert(!os.exists(installed / ".git")).log("Expected no .git after a forced update"),
      )
    )
  }

  private def testLocalGitLeftOut: Result = withTemp { dir =>
    val source    = dir / "local-repo"
    writeSkill(source, "local repo content")
    git(source, List("init"))
    commitAll(source, "Local skill")
    val project   = dir / "project"
    val installed = project / ".claude" / "skills" / s"${dir.last}-local-repo"
    writeSkill(installed, "old local")
    SkillMetadata.writeSkillMetadata(
      installed,
      SkillSourceMetadata(
        source = source.toString,
        sourceType = SkillSourceType.Local,
        repoUrl = none[RepoUrl],
        branch = none[GitBranch],
        authMethod = none[GitAuthMethod],
        subpath = none[String],
        localPath = source.toString.some,
        commit = none[GitCommitHash],
        sourceHash = none[ContentHash],
        installedHash = none[ContentHash],
        installedAt = "2026-09-05T12:53:00.000Z",
        checkedAt = none[String],
      )
    )

    runUpdate(project, List(installed.last), UpdateMode.Normal, Set(SkillLocation.Project))

    Result.all(
      List(
        Result.assert(!os.exists(installed / ".git")).log("Expected no .git after update"),
        Result.assert(os.read(installed / "SKILL.md").contains("local repo content")),
        Result.assert(os.exists(source / ".git")).log("Expected the source .git to be kept"),
      )
    )
  }

}
