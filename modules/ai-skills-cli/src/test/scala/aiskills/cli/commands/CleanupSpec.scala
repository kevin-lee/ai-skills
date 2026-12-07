package aiskills.cli.commands

import aiskills.core.*
import aiskills.core.utils.{SkillMetadata, Skills}
import cats.syntax.all.*
import Cleanup.{Confirmation, NotCheckedReason, SourceCheck}
import GitClone.{CloneError, CloneRequest, CloneSuccess, Interactivity}
import hedgehog.*
import hedgehog.runner.*

object CleanupSpec extends Properties {

  override def tests: List[Test] = List(
    example("checkLocalSource: no recorded local path is not checked", testLocalNoPath),
    example("checkLocalSource: a missing local folder is not checked", testLocalFolderMissing),
    example("checkLocalSource: a local folder without SKILL.md is gone", testLocalSkillFileMissing),
    example("checkLocalSource: a local folder with SKILL.md is present", testLocalPresent),
    example("checkRepoSource: SKILL.md at the subpath is present", testRepoPresent),
    example("checkRepoSource: no SKILL.md anywhere with the skill name is gone", testRepoGone),
    example("checkRepoSource: SKILL.md with the skill name at another path is moved", testRepoMoved),
    example("checkRepoSource: a missing repo-root SKILL.md is gone", testRepoRootGone),
    example("run with AssumeYes removes only orphaned skills", testAssumeYes),
    example("run with Ask and no terminal removes nothing", testAskNoTerminal),
    example("run with Ask removes only the skills that the user chooses", testAskChooseSubset),
    example("run with Ask keeps all skills when the user cancels", testAskCancelled),
    example("run removes an orphaned grouped skill and its empty group folder", testGroupedOrphan),
    example("run checks only the skills in the flag scopes", testScopeFlags),
    example("run with no orphaned skills does not call choose", testNoOrphans),
    example("checkRepoSource: the repo root is not a moved skill", testRepoRootNotMoved),
    example("run with Ask keeps all skills when the user does not confirm", testAskNotConfirmed),
    example("run keeps a Git skill without a repo URL", testMissingRepoUrl),
    example("run refuses a flat skill whose folder also holds a group", testMixedFolderRefused),
    example("scopeInteractivity: AssumeYes never allows the scope prompt", testScopeInteractivity),
    example("run with AssumeYes and no scope flag checks both scopes", testAssumeYesBothScopes),
    example("run updates AGENTS.md after it removes a Universal skill", testAgentsMdUpdated),
    example("checkSources: a missing branch is not checked with the BranchMissing reason", testBranchMissingReason),
    example("checkSources: a repository that cannot be cloned is not checked with CloneFailed", testCloneFailedReason),
    example(
      "checkRepoSource: with several moved candidates, the first path in sorted order wins",
      testMovedFirstSorted
    ),
  )

  // ---------------------------------------------------------------------------
  // Helpers

  private def withTemp(test: os.Path => Result): Result = {
    val dir = os.temp.dir(prefix = "aiskills-cleanup-test-")
    try { test(dir) }
    finally { os.remove.all(dir) }
  }

  private def writeSkill(path: os.Path, body: String): Unit = {
    os.makeDir.all(path)
    os.write(path / "SKILL.md", s"---\nname: ${path.last}\ndescription: test\n---\n$body\n")
  }

  private def git(cwd: os.Path, args: List[String]): Unit = {
    val _ = os
      .proc(
        "git",
        "-c",
        "user.name=Cleanup Test",
        "-c",
        "user.email=cleanup-test@example.invalid",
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

  private def gitMeta(repoUrl: String, subpath: Option[String], branch: Option[GitBranch]): SkillSourceMetadata =
    SkillSourceMetadata(
      source = repoUrl,
      sourceType = SkillSourceType.Git,
      repoUrl = RepoUrl(repoUrl).some,
      branch = branch,
      authMethod = none[GitAuthMethod],
      subpath = subpath,
      localPath = none[String],
      commit = none[GitCommitHash],
      sourceHash = none[ContentHash],
      installedHash = none[ContentHash],
      installedAt = "2026-12-07T10:00:00.000Z",
      checkedAt = none[String],
    )

  private def localMeta(localPath: Option[String]): SkillSourceMetadata =
    SkillSourceMetadata(
      source = localPath.getOrElse("local"),
      sourceType = SkillSourceType.Local,
      repoUrl = none[RepoUrl],
      branch = none[GitBranch],
      authMethod = none[GitAuthMethod],
      subpath = none[String],
      localPath = localPath,
      commit = none[GitCommitHash],
      sourceHash = none[ContentHash],
      installedHash = none[ContentHash],
      installedAt = "2026-12-07T10:00:00.000Z",
      checkedAt = none[String],
    )

  final private case class Fixture(repo: os.Path, project: os.Path, skillsDir: os.Path) {
    def repoUrl: String = s"file://$repo"
  }

  /** A `file://` remote with `skills/present` and `other/moved`, and a project to install into. */
  private def fixture(dir: os.Path): Fixture = {
    val repo    = dir / "remote"
    writeSkill(repo / "skills" / "present", "present")
    writeSkill(repo / "other" / "moved", "moved")
    git(repo, List("init", "--initial-branch=trunk"))
    commitAll(repo, "Skills")
    val project = dir / "project"
    Fixture(repo, project, project / ".claude" / "skills")
  }

  private def install(path: os.Path, meta: Option[SkillSourceMetadata]): os.Path = {
    writeSkill(path, "installed")
    meta.foreach(SkillMetadata.writeSkillMetadata(path, _))
    path
  }

  private def projectSkills(f: Fixture): List[Skill] =
    Skills.skillsInDir(f.skillsDir, Agent.Claude, SkillLocation.Project)

  private val noChoose: List[Skill] => Either[Int, List[Skill]] =
    skills => sys.error(s"choose must not be called: ${skills.map(_.name)}")

  private def runIn(
    f: Fixture,
    skills: List[Skill],
    confirmation: Confirmation,
    flagLocations: Set[SkillLocation],
    interactivity: Interactivity,
    clone: CloneRequest => Either[CloneError, CloneSuccess],
    choose: List[Skill] => Either[Int, List[Skill]],
  ): Either[Int, List[Skill]] =
    os.dynamicPwd.withValue(f.project) {
      Cleanup.run(skills, confirmation, flagLocations, interactivity, clone, choose)
    }

  // ---------------------------------------------------------------------------
  // checkLocalSource

  private def testLocalNoPath: Result =
    Cleanup.checkLocalSource(localMeta(none[String])) ==== SourceCheck.NotChecked(NotCheckedReason.MissingLocalPath)

  private def testLocalFolderMissing: Result = withTemp { dir =>
    val missing = (dir / "gone").toString
    Cleanup.checkLocalSource(localMeta(missing.some)) ====
      SourceCheck.NotChecked(NotCheckedReason.LocalSourceMissing(missing))
  }

  private def testLocalSkillFileMissing: Result = withTemp { dir =>
    val folder = dir / "src"
    os.makeDir.all(folder)
    Cleanup.checkLocalSource(localMeta(folder.toString.some)) ==== SourceCheck.Gone(folder.toString)
  }

  private def testLocalPresent: Result = withTemp { dir =>
    val folder = dir / "src"
    writeSkill(folder, "local")
    Cleanup.checkLocalSource(localMeta(folder.toString.some)) ==== SourceCheck.Present
  }

  // ---------------------------------------------------------------------------
  // checkRepoSource

  private def testRepoPresent: Result = withTemp { dir =>
    val f = fixture(dir)
    Cleanup.checkRepoSource(f.repo, "skills/present".some) ==== SourceCheck.Present
  }

  private def testRepoGone: Result = withTemp { dir =>
    val f = fixture(dir)
    Cleanup.checkRepoSource(f.repo, "skills/gone".some) ==== SourceCheck.Gone("skills/gone")
  }

  private def testRepoMoved: Result = withTemp { dir =>
    val f = fixture(dir)
    Cleanup.checkRepoSource(f.repo, "skills/moved".some) ==== SourceCheck.Moved("other/moved")
  }

  private def testRepoRootGone: Result = withTemp { dir =>
    val f = fixture(dir)
    Cleanup.checkRepoSource(f.repo, none[String]) ==== SourceCheck.Gone(".")
  }

  // ---------------------------------------------------------------------------
  // run

  private def testAssumeYes: Result = withTemp { dir =>
    val f            = fixture(dir)
    val localNoSkill = dir / "local-no-skill"
    os.makeDir.all(localNoSkill)
    val present      = install(f.skillsDir / "present", gitMeta(f.repoUrl, "skills/present".some, none).some)
    val gone         = install(f.skillsDir / "gone", gitMeta(f.repoUrl, "skills/gone".some, none).some)
    val moved        = install(f.skillsDir / "moved", gitMeta(f.repoUrl, "skills/moved".some, none).some)
    val unmanaged    = install(f.skillsDir / "unmanaged", none)
    val localGone    = install(f.skillsDir / "local-gone", localMeta(localNoSkill.toString.some).some)
    val localMissing = install(f.skillsDir / "local-missing", localMeta((dir / "nowhere").toString.some).some)
    val cloneFails   =
      install(f.skillsDir / "clone-fails", gitMeta(s"file://${dir / "no-repo"}", "skills/x".some, none).some)
    val noBranch     =
      install(f.skillsDir / "no-branch", gitMeta(f.repoUrl, "skills/gone".some, GitBranch("nope").some).some)

    val result = runIn(
      f,
      projectSkills(f),
      Confirmation.AssumeYes,
      Set(SkillLocation.Project),
      Interactivity.NotAllowed,
      GitClone.cloneRepoWithUi,
      noChoose,
    )

    Result.all(
      List(
        result.map(_.map(_.name).sorted) ==== List("gone", "local-gone").asRight[Int],
        Result.assert(!os.exists(gone)).log("gone"),
        Result.assert(!os.exists(localGone)).log("local-gone"),
        Result.assert(os.exists(present)).log("present"),
        Result.assert(os.exists(moved)).log("moved"),
        Result.assert(os.exists(unmanaged)).log("unmanaged"),
        Result.assert(os.exists(localMissing)).log("local-missing"),
        Result.assert(os.exists(cloneFails)).log("clone-fails"),
        Result.assert(os.exists(noBranch)).log("no-branch"),
      )
    )
  }

  private def testAskNoTerminal: Result = withTemp { dir =>
    val f    = fixture(dir)
    val gone = install(f.skillsDir / "gone", gitMeta(f.repoUrl, "skills/gone".some, none).some)

    val result = runIn(
      f,
      projectSkills(f),
      Confirmation.Ask,
      Set.empty,
      Interactivity.NotAllowed,
      GitClone.cloneRepoWithUi,
      noChoose,
    )

    Result.all(
      List(
        result ==== List.empty[Skill].asRight[Int],
        Result.assert(os.exists(gone)).log("gone"),
      )
    )
  }

  private def testAskChooseSubset: Result = withTemp { dir =>
    val f       = fixture(dir)
    val goneOne = install(f.skillsDir / "gone-one", gitMeta(f.repoUrl, "skills/gone-one".some, none).some)
    val goneTwo = install(f.skillsDir / "gone-two", gitMeta(f.repoUrl, "skills/gone-two".some, none).some)
    val present = install(f.skillsDir / "present", gitMeta(f.repoUrl, "skills/present".some, none).some)
    val offered = List.newBuilder[String]

    val result = runIn(
      f,
      projectSkills(f),
      Confirmation.Ask,
      Set(SkillLocation.Project),
      Interactivity.Allowed,
      GitClone.cloneRepoWithUi,
      skills => {
        offered ++= skills.map(_.name)
        skills.filter(_.name === "gone-one").asRight[Int]
      },
    )

    Result.all(
      List(
        offered.result().sorted ==== List("gone-one", "gone-two"),
        result.map(_.map(_.name)) ==== List("gone-one").asRight[Int],
        Result.assert(!os.exists(goneOne)).log("gone-one"),
        Result.assert(os.exists(goneTwo)).log("gone-two"),
        Result.assert(os.exists(present)).log("present"),
      )
    )
  }

  private def testAskCancelled: Result = withTemp { dir =>
    val f    = fixture(dir)
    val gone = install(f.skillsDir / "gone", gitMeta(f.repoUrl, "skills/gone".some, none).some)

    val result = runIn(
      f,
      projectSkills(f),
      Confirmation.Ask,
      Set(SkillLocation.Project),
      Interactivity.Allowed,
      GitClone.cloneRepoWithUi,
      _ => 0.asLeft[List[Skill]],
    )

    Result.all(
      List(
        result ==== 0.asLeft[List[Skill]],
        Result.assert(os.exists(gone)).log("gone"),
      )
    )
  }

  private def testGroupedOrphan: Result = withTemp { dir =>
    val f        = fixture(dir)
    val groupDir = f.skillsDir / "grp"
    os.write(groupDir / ".claude-plugin" / "plugin.json", """{"name":"grp"}""", createFolders = true)
    val grouped  = install(
      groupDir / "skills" / "gone",
      gitMeta(f.repoUrl, "skills/gone".some, none).withGroup(GroupName("grp").some).some,
    )

    val result = runIn(
      f,
      projectSkills(f),
      Confirmation.AssumeYes,
      Set(SkillLocation.Project),
      Interactivity.NotAllowed,
      GitClone.cloneRepoWithUi,
      noChoose,
    )

    Result.all(
      List(
        result.map(_.map(_.qualifiedName)) ==== List("grp:gone").asRight[Int],
        Result.assert(!os.exists(grouped)).log("grouped skill"),
        Result.assert(!os.exists(groupDir)).log("group folder"),
      )
    )
  }

  private def testScopeFlags: Result = withTemp { dir =>
    val f      = fixture(dir)
    val gone   = install(f.skillsDir / "gone", gitMeta(f.repoUrl, "skills/gone".some, none).some)
    val clones = List.newBuilder[RepoUrl]

    val result = runIn(
      f,
      projectSkills(f),
      Confirmation.AssumeYes,
      Set(SkillLocation.Global),
      Interactivity.NotAllowed,
      request => {
        clones += request.repoUrl
        GitClone.cloneRepoWithUi(request)
      },
      noChoose,
    )

    Result.all(
      List(
        result ==== List.empty[Skill].asRight[Int],
        clones.result() ==== List.empty[RepoUrl],
        Result.assert(os.exists(gone)).log("gone"),
      )
    )
  }

  private def testNoOrphans: Result = withTemp { dir =>
    val f       = fixture(dir)
    val present = install(f.skillsDir / "present", gitMeta(f.repoUrl, "skills/present".some, none).some)

    val result = runIn(
      f,
      projectSkills(f),
      Confirmation.Ask,
      Set(SkillLocation.Project),
      Interactivity.Allowed,
      GitClone.cloneRepoWithUi,
      noChoose,
    )

    Result.all(
      List(
        result ==== List.empty[Skill].asRight[Int],
        Result.assert(os.exists(present)).log("present"),
      )
    )
  }

  private def testRepoRootNotMoved: Result = withTemp { dir =>
    val f = fixture(dir)
    writeSkill(f.repo, "root")
    Cleanup.checkRepoSource(f.repo, s"skills/${f.repo.last}".some) ==== SourceCheck.Gone(s"skills/${f.repo.last}")
  }

  private def testAskNotConfirmed: Result = withTemp { dir =>
    val f    = fixture(dir)
    val gone = install(f.skillsDir / "gone", gitMeta(f.repoUrl, "skills/gone".some, none).some)

    val result = runIn(
      f,
      projectSkills(f),
      Confirmation.Ask,
      Set(SkillLocation.Project),
      Interactivity.Allowed,
      GitClone.cloneRepoWithUi,
      _ => List.empty[Skill].asRight[Int],
    )

    Result.all(
      List(
        result ==== List.empty[Skill].asRight[Int],
        Result.assert(os.exists(gone)).log("gone"),
      )
    )
  }

  private def testMissingRepoUrl: Result = withTemp { dir =>
    val f      = fixture(dir)
    val noUrl  = install(
      f.skillsDir / "no-url",
      gitMeta(f.repoUrl, "skills/gone".some, none).withRepoUrl(none[RepoUrl]).some,
    )
    val clones = List.newBuilder[RepoUrl]

    val result = runIn(
      f,
      projectSkills(f),
      Confirmation.AssumeYes,
      Set(SkillLocation.Project),
      Interactivity.NotAllowed,
      request => {
        clones += request.repoUrl
        GitClone.cloneRepoWithUi(request)
      },
      noChoose,
    )

    Result.all(
      List(
        result ==== List.empty[Skill].asRight[Int],
        clones.result() ==== List.empty[RepoUrl],
        Result.assert(os.exists(noUrl)).log("no-url"),
      )
    )
  }

  private def testMixedFolderRefused: Result = withTemp { dir =>
    val f     = fixture(dir)
    val mixed = install(f.skillsDir / "mixed", gitMeta(f.repoUrl, "skills/mixed".some, none).some)
    os.write(mixed / ".claude-plugin" / "plugin.json", """{"name":"mixed"}""", createFolders = true)
    val inner = install(mixed / "skills" / "present", gitMeta(f.repoUrl, "skills/present".some, none).some)

    val result = runIn(
      f,
      projectSkills(f),
      Confirmation.AssumeYes,
      Set(SkillLocation.Project),
      Interactivity.NotAllowed,
      GitClone.cloneRepoWithUi,
      noChoose,
    )

    Result.all(
      List(
        result ==== List.empty[Skill].asRight[Int],
        Result.assert(os.exists(mixed / "SKILL.md")).log("mixed flat skill"),
        Result.assert(os.exists(inner)).log("grouped skill in the mixed folder"),
      )
    )
  }

  private def testScopeInteractivity: Result =
    Result.all(
      List(
        Cleanup.scopeInteractivity(Confirmation.AssumeYes, Interactivity.Allowed) ==== Interactivity.NotAllowed,
        Cleanup.scopeInteractivity(Confirmation.AssumeYes, Interactivity.NotAllowed) ==== Interactivity.NotAllowed,
        Cleanup.scopeInteractivity(Confirmation.Ask, Interactivity.Allowed) ==== Interactivity.Allowed,
        Cleanup.scopeInteractivity(Confirmation.Ask, Interactivity.NotAllowed) ==== Interactivity.NotAllowed,
      )
    )

  private def testAssumeYesBothScopes: Result = withTemp { dir =>
    val f          = fixture(dir)
    val project    = install(f.skillsDir / "gone-project", gitMeta(f.repoUrl, "skills/gone-project".some, none).some)
    // A global skill in the temporary folder, so that the user's real global skills are never touched.
    val globalPath =
      install(dir / "global" / "gone-global", gitMeta(f.repoUrl, "skills/gone-global".some, none).some)
    val global     = Skill("gone-global", "test", SkillLocation.Global, Agent.Claude, globalPath)

    val result = runIn(
      f,
      projectSkills(f) :+ global,
      Confirmation.AssumeYes,
      Set.empty,
      Interactivity.NotAllowed,
      GitClone.cloneRepoWithUi,
      noChoose,
    )

    Result.all(
      List(
        result.map(_.map(_.name).sorted) ==== List("gone-global", "gone-project").asRight[Int],
        Result.assert(!os.exists(project)).log("gone-project"),
        Result.assert(!os.exists(globalPath)).log("gone-global"),
      )
    )
  }

  private def testAgentsMdUpdated: Result = withTemp { dir =>
    val f         = fixture(dir)
    val universal = f.project / ".agents" / "skills"
    val _         = install(universal / "present", gitMeta(f.repoUrl, "skills/present".some, none).some)
    val gone      = install(universal / "gone", gitMeta(f.repoUrl, "skills/gone".some, none).some)
    os.write(
      f.project / "AGENTS.md",
      "# AGENTS\n\n<skills_system>\n<skill>\n<name>gone</name>\n</skill>\n</skills_system>\n",
      createFolders = true,
    )

    val result   = runIn(
      f,
      Skills.skillsInDir(universal, Agent.Universal, SkillLocation.Project),
      Confirmation.AssumeYes,
      Set(SkillLocation.Project),
      Interactivity.NotAllowed,
      GitClone.cloneRepoWithUi,
      noChoose,
    )
    val agentsMd = os.read(f.project / "AGENTS.md")

    Result.all(
      List(
        result.map(_.map(_.name)) ==== List("gone").asRight[Int],
        Result.assert(!os.exists(gone)).log("gone"),
        Result.assert(agentsMd.contains("<name>present</name>")).log(agentsMd),
        Result.assert(!agentsMd.contains("<name>gone</name>")).log(agentsMd),
      )
    )
  }

  private def checkOne(f: Fixture, name: String, meta: SkillSourceMetadata): List[SourceCheck] = {
    val path = install(f.skillsDir / name, meta.some)
    Cleanup
      .checkSources(
        List((Skill(name, "test", SkillLocation.Project, Agent.Claude, path), meta)),
        Interactivity.NotAllowed,
        GitClone.cloneRepoWithUi,
      )
      .map(_.check)
  }

  private def testBranchMissingReason: Result = withTemp { dir =>
    val f = fixture(dir)
    checkOne(f, "no-branch", gitMeta(f.repoUrl, "skills/gone".some, GitBranch("nope").some)) ====
      List(SourceCheck.NotChecked(NotCheckedReason.BranchMissing(GitBranch("nope"))))
  }

  private def testCloneFailedReason: Result = withTemp { dir =>
    val f = fixture(dir)
    checkOne(f, "clone-fails", gitMeta(s"file://${dir / "no-repo"}", "skills/x".some, none)) ====
      List(SourceCheck.NotChecked(NotCheckedReason.CloneFailed))
  }

  private def testMovedFirstSorted: Result = withTemp { dir =>
    val f = fixture(dir)
    writeSkill(f.repo / "zz" / "moved", "zz")
    writeSkill(f.repo / "aa" / "moved", "aa")
    commitAll(f.repo, "More candidates")
    Cleanup.checkRepoSource(f.repo, "skills/moved".some) ==== SourceCheck.Moved("aa/moved")
  }
}
