package aiskills.cli.commands

import aiskills.core.utils.{SkillGroups, SkillMetadata}
import aiskills.core.{
  Agent,
  GitBranch,
  GroupName,
  InstallOptions,
  ReadOptions,
  RemoveOptions,
  Skill,
  SkillLayout,
  SkillLocation,
  SyncOptions
}
import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*

object GroupedSkillsIntegrationSpec extends Properties {

  override def tests: List[Test] = List(
    example("install: Claude and Codex get the plugin layout for grouped skills", testInstallPluginLayout),
    example("install: other agents get flat folders with the group in .aiskills.json", testInstallFlatLayout),
    example("install: a skill with no group stays flat in Claude", testInstallUngrouped),
    example("install: AGENTS.md lists grouped skills as group:skill", testInstallAgentsMd),
    example("install: warns when Codex and Universal both get a grouped skill", testInstallCodexWarning),
    example("install: no Codex warning without Universal", testInstallNoCodexWarning),
    example("install from a Git source keeps the groups", testInstallSpecificGroupedSkill),
    example("list: grouped skills show group:skill", testListQualified),
    example("read: group:skill prints the skill", testReadQualified),
    example("remove: group:skill removes one skill and keeps the group", testRemoveOneSkill),
    example("remove: the last skill of a group removes the group folder", testRemoveLastSkill),
    example("remove: a group name removes all skills in the group", testRemoveWholeGroup),
    example("sync: Claude plugin layout to Gemini flat keeps the group", testSyncPluginToFlat),
    example("sync: Gemini flat to Codex plugin layout", testSyncFlatToPlugin),
    example("sync: group:skill selects one skill", testSyncQualified),
    example("update scopeTargets: group:skill, group and an ambiguous name", testUpdateScopeTargets),
    example("install --yes: reinstalling the same source overwrites grouped skills", testReinstallOverwrites),
    example("install --yes: unrelated ungrouped skills with the same name still overwrite", testUngroupedOverwrite),
    example("update: a grouped skill in the plugin layout gets the new files and keeps its group", testUpdatePlugin),
    example("update: a grouped skill in a flat folder gets the new files and keeps its group", testUpdateFlat),
    example("renameSuggestion: group-skill only for a grouped skill in a flat folder", testRenameSuggestion),
    example("install: a group whose folder is a flat skill is refused", testGroupOntoFlatRefused),
    example("install --yes: a flat skill whose folder is a group is refused", testFlatOntoGroupRefused),
    example("install --yes: a clash with another group in a flat folder is skipped", testYesGroupClashSkipped),
    example("sync --yes: a clash with another group in a flat folder is skipped", testSyncGroupClashSkipped),
    example("sync: a group whose folder is a flat skill is refused", testSyncFolderClashRefused),
    example("list: a folder with a flat skill and a group shows both", testListMixedFolder),
    example("remove: a flat skill in a folder that is also a group is refused", testRemoveMixedRefused),
    example("read resolveReadTargets: found, missing and ambiguous names", testResolveReadTargets),
    example("remove planRemoval: ambiguous, not found, and a refused mixed folder", testPlanRemoval),
    example("sync: a plugin folder skill without .aiskills.json goes flat without a group", testSyncNoMetadata),
    example("install --yes: the skipped skills are listed at the end", testYesSkippedSummary),
    example("install --yes: a single skill folder does not replace a grouped skill", testSingleSkillYesClash),
  )

  private def withTemp(test: os.Path => Result): Result = {
    val dir = os.temp.dir(prefix = "aiskills-grouped-test-")
    try test(dir)
    finally os.remove.all(dir)
  }

  private def writeSkill(path: os.Path, name: String): Unit =
    os.write(
      path / "SKILL.md",
      s"---\nname: $name\ndescription: $name test\n---\n$name content\n",
      createFolders = true
    )

  /** Capture stdout and stderr, including `System.err`, which the warnings use. */
  private def captureOut(f: => Unit): String = {
    val buffer      = new java.io.ByteArrayOutputStream()
    val originalErr = System.err
    val errStream   = new java.io.PrintStream(buffer, true, "UTF-8")
    System.setErr(errStream)
    try Console.withOut(buffer)(Console.withErr(buffer)(f))
    finally System.setErr(originalErr)
    buffer.toString("UTF-8")
  }

  private def git(cwd: os.Path, args: List[String]): Unit = {
    val _ = os
      .proc(
        "git",
        "-c",
        "user.name=Group Test",
        "-c",
        "user.email=group-test@example.invalid",
        "-c",
        "commit.gpgsign=false",
        "-c",
        "core.hooksPath=/dev/null",
        args,
      )
      .call(cwd = cwd, stdout = os.Pipe, stderr = os.Pipe)
  }

  /** A source repo with a marketplace: group `one` (review, lint), group `two` (deploy), and `solo` with no group. */
  private def writeSourceRepo(repo: os.Path): Unit = {
    os.write(
      repo / ".claude-plugin" / "marketplace.json",
      """{"name":"m","plugins":[
        |{"name":"one","source":"./plugins/one"},
        |{"name":"two","source":"./","skills":["./plugins/two/skills/deploy"]}]}""".stripMargin,
      createFolders = true,
    )
    writeSkill(repo / "plugins" / "one" / "skills" / "review", "review")
    writeSkill(repo / "plugins" / "one" / "skills" / "lint", "lint")
    writeSkill(repo / "plugins" / "two" / "skills" / "deploy", "deploy")
    writeSkill(repo / "extra" / "solo", "solo")
  }

  private def installOptions(agents: List[Agent]): InstallOptions =
    InstallOptions(branch = none[GitBranch], locations = Set(SkillLocation.Project), agent = agents.some, yes = true)

  private def install(dir: os.Path, agents: List[Agent]): (os.Path, String) = {
    val repo    = dir / "src"
    writeSourceRepo(repo)
    val project = dir / "project"
    os.makeDir.all(project)
    val out     = captureOut {
      os.dynamicPwd.withValue(project)(Install.installSkill(repo.toString, installOptions(agents)))
    }
    (project, out)
  }

  private def groupOf(skillDir: os.Path): Option[GroupName] =
    SkillMetadata.readSkillMetadata(skillDir).flatMap(_.group)

  private def testInstallPluginLayout: Result = withTemp { dir =>
    val (project, out) = install(dir, List(Agent.Claude, Agent.Codex))
    Result.all(
      List(".claude", ".codex").flatMap { agentDir =>
        val skills = project / agentDir / "skills"
        List(
          Result.assert(os.exists(skills / "one" / ".claude-plugin" / "plugin.json")).log(s"$agentDir\n$out"),
          Result.assert(os.read(skills / "one" / ".claude-plugin" / "plugin.json").contains("\"one\"")),
          Result.assert(os.exists(skills / "one" / "skills" / "review" / "SKILL.md")),
          Result.assert(os.exists(skills / "one" / "skills" / "lint" / "SKILL.md")),
          Result.assert(os.exists(skills / "two" / "skills" / "deploy" / "SKILL.md")),
          Result.assert(!os.exists(skills / "review")),
          groupOf(skills / "one" / "skills" / "review") ==== GroupName("one").some,
        )
      }
    )
  }

  private def testInstallFlatLayout: Result = withTemp { dir =>
    val (project, out) = install(dir, List(Agent.Gemini))
    val skills         = project / ".gemini" / "skills"
    Result.all(
      List(
        Result.assert(os.exists(skills / "review" / "SKILL.md")).log(out),
        Result.assert(!os.exists(skills / "one")),
        groupOf(skills / "review") ==== GroupName("one").some,
        groupOf(skills / "deploy") ==== GroupName("two").some,
        groupOf(skills / "solo") ==== none[GroupName],
      )
    )
  }

  private def testInstallUngrouped: Result = withTemp { dir =>
    val (project, _) = install(dir, List(Agent.Claude))
    val skills       = project / ".claude" / "skills"
    Result.all(
      List(
        Result.assert(os.exists(skills / "solo" / "SKILL.md")),
        groupOf(skills / "solo") ==== none[GroupName],
      )
    )
  }

  private def testInstallAgentsMd: Result = withTemp { dir =>
    val (project, _) = install(dir, List(Agent.Codex))
    val agentsMd     = os.read(project / "AGENTS.md")
    Result.all(
      List(
        Result.assert(agentsMd.contains("<name>one:review</name>")).log(agentsMd),
        Result.assert(agentsMd.contains("<name>two:deploy</name>")),
        Result.assert(agentsMd.contains("<name>solo</name>")),
      )
    )
  }

  private val codexWarning = "Codex reads both .codex/skills and .agents/skills"

  private def testInstallCodexWarning: Result = withTemp { dir =>
    val (_, out) = install(dir, List(Agent.Universal, Agent.Codex))
    Result.all(
      List(
        Result.assert(out.contains(codexWarning)).log(out),
        Result.assert(out.contains("one:review")),
      )
    )
  }

  private def testInstallNoCodexWarning: Result = withTemp { dir =>
    val (_, out) = install(dir, List(Agent.Codex))
    Result.assert(!out.contains(codexWarning)).log(out)
  }

  private def testInstallSpecificGroupedSkill: Result = withTemp { dir =>
    val repo    = dir / "src"
    writeSourceRepo(repo)
    git(repo, List("init", "-q"))
    git(repo, List("add", "-A"))
    git(repo, List("commit", "-q", "-m", "init"))
    git(dir, List("clone", "--quiet", "--bare", repo.toString, (dir / "src.git").toString))
    val project = dir / "project"
    os.makeDir.all(project)
    val out     = captureOut {
      os.dynamicPwd.withValue(project) {
        Install.installSkill(s"file://${dir / "src.git"}", installOptions(List(Agent.Claude)))
      }
    }
    Result
      .assert(os.exists(project / ".claude" / "skills" / "one" / "skills" / "review" / "SKILL.md"))
      .log(out)
  }

  private def testListQualified: Result = withTemp { dir =>
    val (project, _) = install(dir, List(Agent.Claude))
    val names        = os.dynamicPwd.withValue(project) {
      ListCmd.collectSkills(List(Agent.Claude), List(SkillLocation.Project)).map(_.qualifiedName).sorted
    }
    names ==== List("one:lint", "one:review", "solo", "two:deploy")
  }

  private def testReadQualified: Result = withTemp { dir =>
    val (project, _) = install(dir, List(Agent.Claude))
    val out          = captureOut {
      os.dynamicPwd.withValue(project) {
        Read.readSkill(
          List("one:lint"),
          ReadOptions(locations = Set(SkillLocation.Project), agent = List(Agent.Claude).some),
        )
      }
    }
    Result.all(List(Result.assert(out.contains("lint content")).log(out), Result.assert(out.contains("one:lint"))))
  }

  private def removeOptions(agent: Agent): RemoveOptions =
    RemoveOptions(locations = Set(SkillLocation.Project), agent = List(agent).some, yes = true)

  private def testRemoveOneSkill: Result = withTemp { dir =>
    val (project, _) = install(dir, List(Agent.Claude))
    val skills       = project / ".claude" / "skills"
    val out          = captureOut {
      os.dynamicPwd.withValue(project)(Remove.removeSkill("one:review", removeOptions(Agent.Claude)))
    }
    Result.all(
      List(
        Result.assert(!os.exists(skills / "one" / "skills" / "review")).log(out),
        Result.assert(os.exists(skills / "one" / "skills" / "lint" / "SKILL.md")),
        Result.assert(os.exists(skills / "one" / ".claude-plugin" / "plugin.json")),
      )
    )
  }

  private def testRemoveLastSkill: Result = withTemp { dir =>
    val (project, _) = install(dir, List(Agent.Claude))
    val skills       = project / ".claude" / "skills"
    val out          = captureOut {
      os.dynamicPwd.withValue(project)(Remove.removeSkill("two:deploy", removeOptions(Agent.Claude)))
    }
    Result.all(
      List(
        Result.assert(!os.exists(skills / "two")).log(out),
        Result.assert(os.exists(skills / "one" / "skills" / "review" / "SKILL.md")),
      )
    )
  }

  private def testRemoveWholeGroup: Result = withTemp { dir =>
    val (project, _) = install(dir, List(Agent.Claude, Agent.Gemini))
    val out          = captureOut {
      os.dynamicPwd.withValue(project) {
        Remove.removeSkill("one", removeOptions(Agent.Claude))
        Remove.removeSkill("one", removeOptions(Agent.Gemini))
      }
    }
    Result.all(
      List(
        Result.assert(!os.exists(project / ".claude" / "skills" / "one")).log(out),
        Result.assert(!os.exists(project / ".gemini" / "skills" / "review")),
        Result.assert(!os.exists(project / ".gemini" / "skills" / "lint")),
        Result.assert(os.exists(project / ".gemini" / "skills" / "deploy" / "SKILL.md")),
        Result.assert(os.exists(project / ".claude" / "skills" / "two" / "skills" / "deploy" / "SKILL.md")),
      )
    )
  }

  private def syncOptions(names: List[String], from: Agent, to: Agent): SyncOptions =
    SyncOptions(
      skillNames = names,
      from = (SkillLocation.Project, from).some,
      to = List(to).some,
      targetLocations = Set(SkillLocation.Project),
      yes = true,
    )

  private def testSyncPluginToFlat: Result = withTemp { dir =>
    val (project, _) = install(dir, List(Agent.Claude))
    val out          = captureOut {
      os.dynamicPwd.withValue(project)(Sync.syncSkills(syncOptions(Nil, Agent.Claude, Agent.Gemini)))
    }
    val skills       = project / ".gemini" / "skills"
    Result.all(
      List(
        Result.assert(os.exists(skills / "review" / "SKILL.md")).log(out),
        Result.assert(!os.exists(skills / "one")),
        groupOf(skills / "review") ==== GroupName("one").some,
        Result.assert(out.contains("Synced: one:review")),
      )
    )
  }

  private def testSyncFlatToPlugin: Result = withTemp { dir =>
    val (project, _) = install(dir, List(Agent.Gemini))
    val out          = captureOut {
      os.dynamicPwd.withValue(project)(Sync.syncSkills(syncOptions(Nil, Agent.Gemini, Agent.Codex)))
    }
    val skills       = project / ".codex" / "skills"
    Result.all(
      List(
        Result.assert(os.exists(skills / "one" / "skills" / "review" / "SKILL.md")).log(out),
        Result.assert(os.exists(skills / "one" / ".claude-plugin" / "plugin.json")),
        Result.assert(os.exists(skills / "solo" / "SKILL.md")),
      )
    )
  }

  private def testSyncQualified: Result = withTemp { dir =>
    val (project, _) = install(dir, List(Agent.Claude))
    val out          = captureOut {
      os.dynamicPwd.withValue(project)(Sync.syncSkills(syncOptions(List("one:lint"), Agent.Claude, Agent.Codex)))
    }
    val skills       = project / ".codex" / "skills"
    Result.all(
      List(
        Result.assert(os.exists(skills / "one" / "skills" / "lint" / "SKILL.md")).log(out),
        Result.assert(!os.exists(skills / "one" / "skills" / "review")),
      )
    )
  }

  private def testUpdateScopeTargets: Result = {
    def sk(name: String, group: String): Skill =
      Skill(name, "", SkillLocation.Project, Agent.Claude, os.pwd / group / name, GroupName(group).some)
    val skills                                 = List(sk("review", "one"), sk("lint", "one"), sk("review", "two"))
    val byRef                                  = Update.scopeTargets(skills, List("two:review", "one"), Set.empty)
    val ambig                                  = Update.scopeTargets(skills, List("review"), Set.empty)
    Result.all(
      List(
        byRef.targets.map(_.qualifiedName).sorted ==== List("one:lint", "one:review", "two:review"),
        byRef.missing ==== Nil,
        ambig.targets ==== Nil,
        Result.assert(ambig.missing.exists(_.contains("one:review, two:review"))).log(ambig.missing.toString),
      )
    )
  }

  private def readSkillMd(path: os.Path): String = os.read(path / "SKILL.md")

  private def changeSource(repo: os.Path, text: String): Unit =
    os.write
      .over(
        repo / "plugins" / "one" / "skills" / "review" / "SKILL.md",
        s"---\nname: review\ndescription: review test\n---\n$text\n",
      )

  private def testReinstallOverwrites: Result = withTemp { dir =>
    val (project, _) = install(dir, List(Agent.Claude, Agent.Gemini))
    changeSource(dir / "src", "review v2")
    val out          = captureOut {
      os.dynamicPwd.withValue(project) {
        Install.installSkill((dir / "src").toString, installOptions(List(Agent.Claude, Agent.Gemini)))
      }
    }
    Result.all(
      List(
        Result
          .assert(readSkillMd(project / ".claude" / "skills" / "one" / "skills" / "review").contains("review v2"))
          .log(out),
        Result.assert(readSkillMd(project / ".gemini" / "skills" / "review").contains("review v2")),
      )
    )
  }

  private def testUngroupedOverwrite: Result = withTemp { dir =>
    writeSkill(dir / "a" / "review", "review")
    os.write.over(dir / "a" / "review" / "SKILL.md", "---\nname: review\ndescription: a\n---\nfrom a\n")
    writeSkill(dir / "b" / "review", "review")
    os.write.over(dir / "b" / "review" / "SKILL.md", "---\nname: review\ndescription: b\n---\nfrom b\n")
    val project = dir / "project"
    os.makeDir.all(project)
    val out     = captureOut {
      os.dynamicPwd.withValue(project) {
        Install.installSkill((dir / "a" / "review").toString, installOptions(List(Agent.Gemini)))
        Install.installSkill((dir / "b" / "review").toString, installOptions(List(Agent.Gemini)))
      }
    }
    Result.assert(readSkillMd(project / ".gemini" / "skills" / "review").contains("from b")).log(out)
  }

  private def updateOne(project: os.Path, name: String): String = captureOut {
    os.dynamicPwd.withValue(project) {
      Update.updateSkills(List(name), Update.UpdateMode.Normal, Set(SkillLocation.Project))
    }
  }

  private def testUpdatePlugin: Result = withTemp { dir =>
    val (project, _) = install(dir, List(Agent.Claude))
    changeSource(dir / "src", "review v2")
    val out          = updateOne(project, "one:review")
    val skillDir     = project / ".claude" / "skills" / "one" / "skills" / "review"
    Result.all(
      List(
        Result.assert(readSkillMd(skillDir).contains("review v2")).log(out),
        groupOf(skillDir) ==== GroupName("one").some,
        Result.assert(!os.exists(project / ".claude" / "skills" / "review")),
      )
    )
  }

  private def testUpdateFlat: Result = withTemp { dir =>
    val (project, _) = install(dir, List(Agent.Gemini))
    changeSource(dir / "src", "review v2")
    val out          = updateOne(project, "one:review")
    val skillDir     = project / ".gemini" / "skills" / "review"
    Result.all(
      List(
        Result.assert(readSkillMd(skillDir).contains("review v2")).log(out),
        groupOf(skillDir) ==== GroupName("one").some,
      )
    )
  }

  private def testRenameSuggestion: Result =
    Result.all(
      List(
        Install.renameSuggestion(SkillLayout.Flat, GroupName("one").some, "review") ==== "one-review",
        Install.renameSuggestion(SkillLayout.Flat, none[GroupName], "review") ==== "review-copy",
        Install.renameSuggestion(SkillLayout.PluginDir, GroupName("one").some, "review") ==== "review-copy",
        Install.renameSuggestion(SkillLayout.PluginDir, none[GroupName], "review") ==== "review-copy",
      )
    )

  /** Groups `one` and `two`, each with a skill `review`. */
  private def writeClashRepo(repo: os.Path): Unit = {
    os.write(
      repo / ".claude-plugin" / "marketplace.json",
      """{"name":"m","plugins":[{"name":"one","source":"./plugins/one"},{"name":"two","source":"./plugins/two"}]}""",
      createFolders = true,
    )
    List("one", "two").foreach { g =>
      os.write(
        repo / "plugins" / g / "skills" / "review" / "SKILL.md",
        s"---\nname: review\ndescription: review in $g\n---\nreview from $g\n",
        createFolders = true,
      )
    }
  }

  private def writeFlatSkillOne(dir: os.Path): os.Path = {
    val skill = dir / "flat" / "one"
    os.write(skill / "SKILL.md", "---\nname: one\ndescription: flat one\n---\nflat one\n", createFolders = true)
    skill
  }

  private def installInto(project: os.Path, source: os.Path, agents: List[Agent]): String = captureOut {
    os.dynamicPwd.withValue(project)(Install.installSkill(source.toString, installOptions(agents)))
  }

  private def newProject(dir: os.Path): os.Path = {
    val project = dir / "project"
    os.makeDir.all(project)
    project
  }

  private def testGroupOntoFlatRefused: Result = withTemp { dir =>
    val project = newProject(dir)
    writeSourceRepo(dir / "src")
    val _       = installInto(project, writeFlatSkillOne(dir), List(Agent.Claude))
    val out     = installInto(project, dir / "src", List(Agent.Claude))
    val skills  = project / ".claude" / "skills"
    Result.all(
      List(
        Result.assert(!os.exists(skills / "one" / ".claude-plugin")).log(out),
        Result.assert(!os.exists(skills / "one" / "skills")),
        Result.assert(os.read(skills / "one" / "SKILL.md").contains("flat one")),
        Result.assert(out.contains("Error")).log(out),
        Result.assert(os.exists(skills / "two" / "skills" / "deploy" / "SKILL.md")),
      )
    )
  }

  private def testFlatOntoGroupRefused: Result = withTemp { dir =>
    val project = newProject(dir)
    writeSourceRepo(dir / "src")
    val _       = installInto(project, dir / "src", List(Agent.Claude))
    val out     = installInto(project, writeFlatSkillOne(dir), List(Agent.Claude))
    val skills  = project / ".claude" / "skills"
    Result.all(
      List(
        Result.assert(os.exists(skills / "one" / "skills" / "review" / "SKILL.md")).log(out),
        Result.assert(!os.exists(skills / "one" / "SKILL.md")),
        Result.assert(out.contains("Error")).log(out),
      )
    )
  }

  private def testYesGroupClashSkipped: Result = withTemp { dir =>
    val project = newProject(dir)
    writeClashRepo(dir / "src")
    val out     = installInto(project, dir / "src", List(Agent.Gemini))
    val review  = project / ".gemini" / "skills" / "review"
    Result.all(
      List(
        Result.assert(os.read(review / "SKILL.md").contains("review from one")).log(out),
        groupOf(review) ==== GroupName("one").some,
        Result.assert(out.contains("two:review") && out.contains("one:review")).log(out),
        Result.assert(out.contains("Skipped")).log(out),
      )
    )
  }

  private def testSyncGroupClashSkipped: Result = withTemp { dir =>
    val project = newProject(dir)
    writeClashRepo(dir / "src")
    val _       = installInto(project, dir / "src", List(Agent.Claude))
    val out     = captureOut {
      os.dynamicPwd.withValue(project)(Sync.syncSkills(syncOptions(Nil, Agent.Claude, Agent.Gemini)))
    }
    val review  = project / ".gemini" / "skills" / "review"
    Result.all(
      List(
        Result.assert(os.read(review / "SKILL.md").contains("review from one")).log(out),
        Result.assert(out.contains("Skipped")).log(out),
      )
    )
  }

  private def testSyncFolderClashRefused: Result = withTemp { dir =>
    val project = newProject(dir)
    writeSourceRepo(dir / "src")
    val _       = installInto(project, dir / "src", List(Agent.Claude))
    val _       = installInto(project, writeFlatSkillOne(dir), List(Agent.Codex))
    val out     = captureOut {
      os.dynamicPwd.withValue(project)(Sync.syncSkills(syncOptions(List("one"), Agent.Claude, Agent.Codex)))
    }
    val one     = project / ".codex" / "skills" / "one"
    Result.all(
      List(
        Result.assert(!os.exists(one / "skills")).log(out),
        Result.assert(os.read(one / "SKILL.md").contains("flat one")),
        Result.assert(out.contains("Error")).log(out),
      )
    )
  }

  /** `.claude/skills/one` with a flat skill `one` and the group `one` with skill `review`, as an older build made. */
  private def writeMixedFolder(project: os.Path): os.Path = {
    val one = project / ".claude" / "skills" / "one"
    os.write(one / "SKILL.md", "---\nname: one\ndescription: flat one\n---\nflat one\n", createFolders = true)
    os.write(one / ".claude-plugin" / "plugin.json", """{"name":"one"}""", createFolders = true)
    writeSkill(one / "skills" / "review", "review")
    one
  }

  private def testListMixedFolder: Result = withTemp { dir =>
    val project = newProject(dir)
    val _       = writeMixedFolder(project)
    val names   = os.dynamicPwd.withValue(project) {
      ListCmd.collectSkills(List(Agent.Claude), List(SkillLocation.Project)).map(_.qualifiedName).sorted
    }
    names ==== List("one", "one:review")
  }

  private def testRemoveMixedRefused: Result = withTemp { dir =>
    val project = newProject(dir)
    val one     = writeMixedFolder(project)
    val out     = captureOut {
      os.dynamicPwd.withValue(project)(Remove.removeSkill("one", removeOptions(Agent.Claude)))
    }
    Result.all(
      List(
        Result.assert(os.exists(one / "skills" / "review" / "SKILL.md")).log(out),
        Result.assert(out.contains("Error")).log(out),
      )
    )
  }

  private def plainSkill(name: String, group: Option[String], path: os.Path): Skill =
    Skill(name, "", SkillLocation.Project, Agent.Claude, path, group.map(GroupName(_)))

  private def testResolveReadTargets: Result = {
    val one    = plainSkill("review", "one".some, os.pwd / "one")
    val two    = plainSkill("review", "two".some, os.pwd / "two")
    val lint   = plainSkill("lint", "one".some, os.pwd / "lint")
    val result = Read.resolveReadTargets(List("one:review", "nope", "review", "lint"), List(one, two, lint))
    Result.all(
      List(
        result.resolved ==== List(one, lint),
        result.missing ==== List("nope"),
        result.ambiguous.length ==== 1,
        Result.assert(result.ambiguous.headOption.exists(_.contains("one:review, two:review"))),
      )
    )
  }

  private def testPlanRemoval: Result = withTemp { dir =>
    val target    = (Agent.Claude, SkillLocation.Project)
    val other     = (Agent.Gemini, SkillLocation.Project)
    val mixedPath = dir / "one"
    os.makeDir.all(mixedPath / ".claude-plugin")
    val mixed     = plainSkill("one", none[String], mixedPath)
    val normal    = plainSkill("two", none[String], dir / "two")
    val ambiguous = Remove.planRemoval(
      List(target -> SkillGroups.SkillRefError.Ambiguous("review", List("a:review", "b:review")).asLeft)
    )
    val notFound  = Remove.planRemoval(List(target -> SkillGroups.SkillRefError.NotFound("x").asLeft))
    val removal   = Remove.planRemoval(
      List(target -> List(mixed, normal).asRight, other -> SkillGroups.SkillRefError.NotFound("x").asLeft)
    )
    Result.all(
      List(
        Result.assert(ambiguous match {
          case Remove.RemovalPlan.Ambiguous(m) => m.contains("a:review, b:review")
          case _ => false
        }),
        notFound ==== Remove.RemovalPlan.NotFound(List(target)),
        Result
          .assert(removal match {
            case Remove.RemovalPlan.Remove(List(s), List(refused), List(nf)) =>
              s === normal && refused.contains("one") && nf === other
            case _ => false
          })
          .log(removal.toString),
      )
    )
  }

  private def testSyncNoMetadata: Result = withTemp { dir =>
    val project = newProject(dir)
    val skills  = project / ".claude" / "skills"
    os.write(skills / "grp" / ".claude-plugin" / "plugin.json", """{"name":"grp"}""", createFolders = true)
    writeSkill(skills / "grp" / "skills" / "review", "review")
    val out     = captureOut {
      os.dynamicPwd.withValue(project)(Sync.syncSkills(syncOptions(Nil, Agent.Claude, Agent.Gemini)))
    }
    val target  = project / ".gemini" / "skills" / "review"
    Result.all(
      List(
        Result.assert(os.exists(target / "SKILL.md")).log(out),
        groupOf(target) ==== none[GroupName],
        Result.assert(out.contains("Synced: grp:review")),
      )
    )
  }

  private def testYesSkippedSummary: Result = withTemp { dir =>
    val project = newProject(dir)
    writeClashRepo(dir / "src")
    val out     = installInto(project, dir / "src", List(Agent.Gemini))
    Result.all(
      List(
        Result.assert(out.contains("Skipped 1 skill(s) because of a name clash with --yes")).log(out),
        Result.assert(out.contains("two:review (clashes with one:review)")).log(out),
        Result.assert(out.contains("Installation complete: 1 skill(s) installed")).log(out),
      )
    )
  }

  private def testSingleSkillYesClash: Result = withTemp { dir =>
    val project = newProject(dir)
    writeSourceRepo(dir / "src")
    val _       = installInto(project, dir / "src", List(Agent.Gemini))
    val single  = dir / "single" / "review"
    os.write(single / "SKILL.md", "---\nname: review\ndescription: single\n---\nsingle review\n", createFolders = true)
    val out     = installInto(project, single, List(Agent.Gemini))
    val review  = project / ".gemini" / "skills" / "review"
    Result.all(
      List(
        Result.assert(!os.read(review / "SKILL.md").contains("single review")).log(out),
        groupOf(review) ==== GroupName("one").some,
        Result.assert(out.contains("clashes with 'one:review'")).log(out),
      )
    )
  }
}
