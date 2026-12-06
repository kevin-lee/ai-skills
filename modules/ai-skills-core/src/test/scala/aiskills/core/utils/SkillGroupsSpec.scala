package aiskills.core.utils

import aiskills.core.{Agent, GroupName, Skill, SkillLayout, SkillLocation, SkillSourceMetadata, SkillSourceType}
import aiskills.core.utils.SkillGroups.SkillRefError
import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import io.circe.parser.decode
import io.circe.syntax.*

object SkillGroupsSpec extends Properties {

  override def tests: List[Test] = List(
    example("skillPath: PluginDir with a group uses <group>/skills/<skill>", testSkillPathPluginDir),
    example("skillPath: Flat, or no group, uses <skill>", testSkillPathFlat),
    example("groupLayout: Claude and Codex use PluginDir, the others Flat", testGroupLayout),
    example("ensureGroupManifest: writes the manifest name and keeps an existing manifest", testEnsureManifest),
    example("removeGroupIfEmpty: removes an empty group folder", testRemoveEmptyGroup),
    example("removeGroupIfEmpty: keeps a group folder that still has a skill", testKeepGroupWithSkill),
    example("removeGroupIfEmpty: keeps a group folder with other files", testKeepGroupWithOtherFiles),
    example("detectSourceGroups: marketplace plugins with skills lists", testMarketplaceSkillsList),
    example("detectSourceGroups: marketplace plugin without skills uses its source folder", testMarketplaceSource),
    example("detectSourceGroups: first marketplace plugin wins and a warning is given", testMarketplaceConflict),
    example("detectSourceGroups: nearest .claude-plugin manifest", testNearestClaudeManifest),
    example("detectSourceGroups: .codex-plugin and .cursor-plugin manifests", testCodexCursorManifest),
    example("detectSourceGroups: root plugin.json with the Agent Plugins $schema", testAgentPluginsManifest),
    example("detectSourceGroups: root plugin.json without the $schema is ignored", testUnrelatedPluginJson),
    example("detectSourceGroups: invalid group name is ignored with a warning", testInvalidGroupName),
    example("detectSourceGroups: no manifest gives no group", testNoManifest),
    example("resolveRef: group:skill", testResolveQualified),
    example("resolveRef: bare name in one group", testResolveBareOneGroup),
    example("resolveRef: bare name in two groups is ambiguous", testResolveAmbiguous),
    example("resolveRef: bare name that is only a group gives the whole group", testResolveGroup),
    example("resolveRef: unknown name is not found", testResolveNotFound),
    example("codexDuplicates: grouped Codex skill also in Universal", testCodexDuplicates),
    example("skillsInDir: finds flat and plugin layout skills with their groups", testSkillsInDir),
    example("skillsInDir: a plugin folder without skills/ gives no skill", testPluginWithoutSkillsDir),
    example("SkillSourceMetadata: old JSON without group decodes with no group", testMetadataBackwardCompat),
    example("SkillSourceMetadata: group survives a JSON round trip", testMetadataRoundTrip),
    example("Skill.qualifiedName: group:name or name", testQualifiedName),
    example("detectSourceGroups: marketplace paths outside the repo are ignored", testMarketplacePathSafety),
    property("parseRef: qualifiedName with a group parses back to the group and name", propParseQualified),
    property("parseRef: a name without ':' is a bare reference", propParseBare),
    property("resolveRef: a bare name never gives skills from more than one group", propBareOneGroup),
    property("skillPath: always inside the skills folder", propSkillPathInside),
    example("folderClash: a group in the plugin layout on a flat skill folder", testClashGroupOnSkill),
    example("folderClash: a flat skill on a group folder", testClashSkillOnGroup),
    example("folderClash: a flat layout grouped skill on a group folder", testClashFlatGroupedOnGroup),
    example("folderClash: no clash", testNoClash),
    example("foreignSkill: a skill of another group is foreign", testForeignOtherGroup),
    example("foreignSkill: the same group is not foreign", testForeignSameGroup),
    example("foreignSkill: the same source and path is not foreign", testForeignSameOrigin),
    example("foreignSkill: ungrouped skills of different sources are not foreign", testForeignBothUngrouped),
    example("foreignSkill: no skill in the folder", testForeignNoSkill),
    example("existingSkillName: group:skill from the metadata", testExistingSkillName),
    example("skillsInDir: a folder with a flat skill and a group lists both", testSkillsInMixedDir),
  )

  private def withTempDir[A](f: os.Path => A): A = {
    val dir = os.temp.dir(prefix = "aiskills-groups-test-")
    try f(dir)
    finally os.remove.all(dir)
  }

  private def writeSkill(dir: os.Path, name: String): Unit =
    os.write(dir / "SKILL.md", s"---\nname: $name\ndescription: $name skill\n---\n\n# $name\n", createFolders = true)

  private def skillDir(dir: os.Path, name: String): os.Path = {
    writeSkill(dir, name)
    dir
  }

  private def writeJson(path: os.Path, json: String): Unit = os.write(path, json, createFolders = true)

  private def skillFor(name: String, group: Option[String], agent: Agent): Skill =
    Skill(name, "", SkillLocation.Project, agent, os.pwd / name, group.map(GroupName(_)))

  private def skill(name: String, group: Option[String]): Skill = skillFor(name, group, Agent.Claude)

  private val G = GroupName("grp")

  def testSkillPathPluginDir: Result = {
    val dir = os.root / "s"
    SkillGroups.skillPath(dir, SkillLayout.PluginDir, G.some, "review") ==== dir / "grp" / "skills" / "review"
  }

  def testSkillPathFlat: Result = {
    val dir = os.root / "s"
    Result.all(
      List(
        SkillGroups.skillPath(dir, SkillLayout.Flat, G.some, "review") ==== dir / "review",
        SkillGroups.skillPath(dir, SkillLayout.PluginDir, none[GroupName], "review") ==== dir / "review",
      )
    )
  }

  def testGroupLayout: Result =
    Agent.all.map(a => a -> Agent.groupLayout(a)).toMap ==== Map(
      Agent.Universal   -> SkillLayout.Flat,
      Agent.Claude      -> SkillLayout.PluginDir,
      Agent.Cursor      -> SkillLayout.Flat,
      Agent.Codex       -> SkillLayout.PluginDir,
      Agent.Antigravity -> SkillLayout.Flat,
      Agent.Gemini      -> SkillLayout.Flat,
      Agent.Windsurf    -> SkillLayout.Flat,
      Agent.Copilot     -> SkillLayout.Flat,
    )

  def testEnsureManifest: Result = withTempDir { dir =>
    SkillGroups.ensureGroupManifest(dir, G)
    val manifest = dir / "grp" / ".claude-plugin" / "plugin.json"
    val first    = SkillGroups.readManifestName(manifest)
    os.write.over(manifest, """{"name":"grp","description":"kept"}""")
    SkillGroups.ensureGroupManifest(dir, G)
    Result.all(List(first ==== "grp".some, Result.assert(os.read(manifest).contains("kept"))))
  }

  def testRemoveEmptyGroup: Result = withTempDir { dir =>
    SkillGroups.ensureGroupManifest(dir, G)
    os.makeDir.all(dir / "grp" / "skills")
    SkillGroups.removeGroupIfEmpty(dir, G)
    Result.assert(!os.exists(dir / "grp"))
  }

  def testKeepGroupWithSkill: Result = withTempDir { dir =>
    SkillGroups.ensureGroupManifest(dir, G)
    writeSkill(dir / "grp" / "skills" / "review", "review")
    SkillGroups.removeGroupIfEmpty(dir, G)
    Result.assert(os.exists(dir / "grp" / "skills" / "review" / "SKILL.md"))
  }

  def testKeepGroupWithOtherFiles: Result = withTempDir { dir =>
    SkillGroups.ensureGroupManifest(dir, G)
    os.write(dir / "grp" / "hooks.json", "{}")
    SkillGroups.removeGroupIfEmpty(dir, G)
    Result.assert(os.exists(dir / "grp" / "hooks.json"))
  }

  def testMarketplaceSkillsList: Result = withTempDir { repo =>
    val xlsx   = skillDir(repo / "skills" / "xlsx", "xlsx")
    val art    = skillDir(repo / "skills" / "art", "art")
    val free   = skillDir(repo / "skills" / "free", "free")
    writeJson(
      repo / ".claude-plugin" / "marketplace.json",
      """{"name":"m","plugins":[
        |{"name":"document-skills","source":"./","skills":["./skills/xlsx"]},
        |{"name":"example-skills","source":"./","skills":["./skills/art"]}]}""".stripMargin,
    )
    val result = SkillGroups.detectSourceGroups(repo, List(xlsx, art, free))
    Result.all(
      List(
        result.byDir ==== Map(xlsx -> GroupName("document-skills"), art -> GroupName("example-skills")),
        result.warnings ==== Nil,
      )
    )
  }

  def testMarketplaceSource: Result = withTempDir { repo =>
    val a     = skillDir(repo / "plugins" / "tools" / "skills" / "a", "a")
    val other = skillDir(repo / "other" / "b", "b")
    writeJson(
      repo / ".claude-plugin" / "marketplace.json",
      """{"name":"m","plugins":[{"name":"tools","source":"./plugins/tools"}]}""",
    )
    SkillGroups.detectSourceGroups(repo, List(a, other)).byDir ==== Map(a -> GroupName("tools"))
  }

  def testMarketplaceConflict: Result = withTempDir { repo =>
    val a      = skillDir(repo / "skills" / "a", "a")
    writeJson(
      repo / ".claude-plugin" / "marketplace.json",
      """{"name":"m","plugins":[
        |{"name":"first","source":"./","skills":["./skills/a"]},
        |{"name":"second","source":"./","skills":["./skills/a"]}]}""".stripMargin,
    )
    val result = SkillGroups.detectSourceGroups(repo, List(a))
    Result.all(
      List(
        result.byDir ==== Map(a -> GroupName("first")),
        result.warnings.length ==== 1,
        Result.assert(result.warnings.headOption.exists(_.contains("Using 'first'"))),
      )
    )
  }

  def testNearestClaudeManifest: Result = withTempDir { repo =>
    writeJson(repo / ".claude-plugin" / "plugin.json", """{"name":"outer"}""")
    writeJson(repo / "inner" / ".claude-plugin" / "plugin.json", """{"name":"inner"}""")
    val a = skillDir(repo / "inner" / "skills" / "a", "a")
    val b = skillDir(repo / "skills" / "b", "b")
    SkillGroups.detectSourceGroups(repo, List(a, b)).byDir ==== Map(a -> GroupName("inner"), b -> GroupName("outer"))
  }

  def testCodexCursorManifest: Result = withTempDir { repo =>
    writeJson(repo / "x" / ".codex-plugin" / "plugin.json", """{"name":"from-codex"}""")
    writeJson(repo / "y" / ".cursor-plugin" / "plugin.json", """{"name":"from-cursor"}""")
    val a = skillDir(repo / "x" / "skills" / "a", "a")
    val b = skillDir(repo / "y" / "skills" / "b", "b")
    SkillGroups.detectSourceGroups(repo, List(a, b)).byDir ==== Map(
      a -> GroupName("from-codex"),
      b -> GroupName("from-cursor"),
    )
  }

  def testAgentPluginsManifest: Result = withTempDir { repo =>
    writeJson(
      repo / "plugin.json",
      """{"$schema":"https://agent-plugins.org/schemas/1.0.0/plugin.schema.json","name":"portable"}""",
    )
    val a = skillDir(repo / "skills" / "a", "a")
    SkillGroups.detectSourceGroups(repo, List(a)).byDir ==== Map(a -> GroupName("portable"))
  }

  def testUnrelatedPluginJson: Result = withTempDir { repo =>
    writeJson(repo / "plugin.json", """{"name":"npm-package"}""")
    val a = skillDir(repo / "skills" / "a", "a")
    SkillGroups.detectSourceGroups(repo, List(a)).byDir ==== Map.empty[os.Path, GroupName]
  }

  def testInvalidGroupName: Result = withTempDir { repo =>
    writeJson(repo / ".claude-plugin" / "plugin.json", """{"name":"My Plugin"}""")
    val a      = skillDir(repo / "skills" / "a", "a")
    val result = SkillGroups.detectSourceGroups(repo, List(a))
    Result.all(
      List(
        result.byDir ==== Map.empty[os.Path, GroupName],
        Result.assert(result.warnings.exists(_.contains("Ignored group 'My Plugin'"))),
      )
    )
  }

  def testNoManifest: Result = withTempDir { repo =>
    val a = skillDir(repo / "skills" / "a", "a")
    SkillGroups.detectSourceGroups(repo, List(a)) ==== SkillGroups.SourceGroups(Map.empty, Nil)
  }

  private val refSkills = List(
    skill("review", "one".some),
    skill("review", "two".some),
    skill("lint", "one".some),
    skill("plain", none[String]),
  )

  def testResolveQualified: Result =
    SkillGroups.resolveRef("two:review", refSkills) ==== List(skill("review", "two".some)).asRight

  def testResolveBareOneGroup: Result =
    SkillGroups.resolveRef("lint", refSkills) ==== List(skill("lint", "one".some)).asRight

  def testResolveAmbiguous: Result =
    SkillGroups.resolveRef("review", refSkills) ==== SkillRefError
      .Ambiguous("review", List("one:review", "two:review"))
      .asLeft

  def testResolveGroup: Result =
    SkillGroups.resolveRef("one", refSkills) ==== List(skill("review", "one".some), skill("lint", "one".some)).asRight

  def testResolveNotFound: Result =
    Result.all(
      List(
        SkillGroups.resolveRef("nope", refSkills) ==== SkillRefError.NotFound("nope").asLeft,
        SkillGroups.resolveRef("one:nope", refSkills) ==== SkillRefError.NotFound("one:nope").asLeft,
      )
    )

  def testCodexDuplicates: Result = {
    val codex     = List(skillFor("review", "grp".some, Agent.Codex), skillFor("solo", none[String], Agent.Codex))
    val universal =
      List(skillFor("review", "grp".some, Agent.Universal), skillFor("solo", none[String], Agent.Universal))
    SkillGroups.codexDuplicates(codex, universal) ==== List(skillFor("review", "grp".some, Agent.Codex))
  }

  def testSkillsInDir: Result = withTempDir { dir =>
    writeSkill(dir / "flat", "flat")
    writeSkill(dir / "flat-grouped", "flat-grouped")
    SkillMetadata.writeSkillMetadata(dir / "flat-grouped", metadata(G.some))
    SkillGroups.ensureGroupManifest(dir, G)
    writeSkill(dir / "grp" / "skills" / "review", "review")
    val found = Skills
      .skillsInDir(dir, Agent.Claude, SkillLocation.Project)
      .map(s => (s.qualifiedName, s.path))
      .sortBy(_._1)
    found ==== List(
      ("flat", dir / "flat"),
      ("grp:flat-grouped", dir / "flat-grouped"),
      ("grp:review", dir / "grp" / "skills" / "review"),
    )
  }

  def testPluginWithoutSkillsDir: Result = withTempDir { dir =>
    SkillGroups.ensureGroupManifest(dir, G)
    writeSkill(dir / "grp" / "review", "review")
    Skills.skillsInDir(dir, Agent.Claude, SkillLocation.Project) ==== Nil
  }

  private def metadata(group: Option[GroupName]): SkillSourceMetadata = metadataWith(group, "owner/repo", "skills/x")

  private def metadataWith(group: Option[GroupName], source: String, subpath: String): SkillSourceMetadata =
    SkillSourceMetadata(
      source = source,
      sourceType = SkillSourceType.Git,
      repoUrl = none,
      branch = none,
      authMethod = none,
      subpath = subpath.some,
      localPath = none,
      commit = none,
      sourceHash = none,
      installedHash = none,
      installedAt = "2026-12-07T00:00:00Z",
      checkedAt = none,
      group = group,
    )

  def testMetadataBackwardCompat: Result = {
    val json =
      """{"source":"owner/repo","sourceType":"git","subpath":"skills/x","installedAt":"2026-12-07T00:00:00Z"}"""
    decode[SkillSourceMetadata](json).map(_.group) ==== none[GroupName].asRight
  }

  def testMetadataRoundTrip: Result = {
    val m = metadata(G.some)
    decode[SkillSourceMetadata](m.asJson.noSpaces) ==== m.asRight
  }

  def testQualifiedName: Result =
    Result.all(
      List(
        skill("review", "grp".some).qualifiedName ==== "grp:review",
        skill("review", none[String]).qualifiedName ==== "review",
      )
    )

  def testMarketplacePathSafety: Result = withTempDir { root =>
    val repo    = root / "repo"
    val inside  = skillDir(repo / "skills" / "a", "a")
    val outside = skillDir(root / "outside" / "b", "b")
    writeJson(
      repo / ".claude-plugin" / "marketplace.json",
      """{"name":"m","plugins":[
        |{"name":"escape-source","source":"../outside"},
        |{"name":"escape-skill","source":"./","skills":["../outside/b","../../x"]}]}""".stripMargin,
    )
    SkillGroups.detectSourceGroups(repo, List(inside, outside)).byDir ==== Map.empty[os.Path, GroupName]
  }

  /** A valid skill or group name: 1 to 3 parts of a-z and 0-9, joined by '-'. */
  private val genName: Gen[String] =
    Gen
      .string(Gen.choice1(Gen.char('a', 'z'), Gen.char('0', '9')), Range.linear(1, 8))
      .list(Range.linear(1, 3))
      .map(_.mkString("-"))

  def propParseQualified: Property =
    for {
      group <- genName.log("group")
      name  <- genName.log("name")
    } yield SkillGroups.parseRef(SkillGroups.qualifiedName(GroupName(group).some, name)) ==== SkillGroups
      .SkillRef
      .Qualified(GroupName(group), name)

  def propParseBare: Property =
    for {
      name <- genName.log("name")
    } yield SkillGroups.parseRef(name) ==== SkillGroups.SkillRef.Bare(name)

  def propBareOneGroup: Property =
    for {
      names  <- Gen.element1("a", "b", "c").list(Range.linear(1, 10)).log("names")
      groups <- Gen.element1(none[String], "x".some, "y".some).list(Range.singleton(names.length)).log("groups")
      query  <- Gen.element1("a", "b", "c", "x", "y", "z").log("query")
    } yield {
      val skills = names.zip(groups).map { case (n, g) => skill(n, g) }
      SkillGroups.resolveRef(query, skills) match {
        case Right(found) => Result.assert(found.map(_.group).distinct.length <= 1).log(found.toString)
        case Left(_) => Result.success
      }
    }

  def propSkillPathInside: Property =
    for {
      name   <- genName.log("name")
      group  <- genName.option.log("group")
      layout <- Gen.element1(SkillLayout.Flat, SkillLayout.PluginDir).log("layout")
    } yield {
      val dir = os.root / "skills"
      val p   = SkillGroups.skillPath(dir, layout, group.map(GroupName(_)), name)
      Result.all(List(Result.assert(p.startsWith(dir)), p.last ==== name))
    }

  def testClashGroupOnSkill: Result = withTempDir { dir =>
    writeSkill(dir / "grp", "grp")
    SkillGroups.folderClash(dir, SkillLayout.PluginDir, G.some, "review") ==== SkillGroups
      .FolderClash
      .GroupOnSkill(G, dir / "grp")
      .some
  }

  def testClashSkillOnGroup: Result = withTempDir { dir =>
    SkillGroups.ensureGroupManifest(dir, G)
    SkillGroups.folderClash(dir, SkillLayout.PluginDir, none[GroupName], "grp") ==== SkillGroups
      .FolderClash
      .SkillOnGroup("grp", dir / "grp")
      .some
  }

  def testClashFlatGroupedOnGroup: Result = withTempDir { dir =>
    SkillGroups.ensureGroupManifest(dir, G)
    SkillGroups.folderClash(dir, SkillLayout.Flat, GroupName("other").some, "grp") ==== SkillGroups
      .FolderClash
      .SkillOnGroup("grp", dir / "grp")
      .some
  }

  def testNoClash: Result = withTempDir { dir =>
    writeSkill(dir / "review", "review")
    Result.all(
      List(
        SkillGroups.folderClash(dir, SkillLayout.PluginDir, G.some, "review") ==== none,
        SkillGroups.folderClash(dir, SkillLayout.Flat, none[GroupName], "review") ==== none,
      )
    )
  }

  private def installedSkill(dir: os.Path, group: Option[GroupName], subpath: String): Unit = {
    writeSkill(dir, dir.last)
    SkillMetadata.writeSkillMetadata(dir, metadataWith(group, "owner/repo", subpath))
  }

  def testForeignOtherGroup: Result = withTempDir { dir =>
    installedSkill(dir / "review", GroupName("one").some, "plugins/one/review")
    SkillGroups.foreignSkill(
      dir / "review",
      GroupName("two").some,
      metadata(GroupName("two").some).some
    ) ==== "one:review".some
  }

  def testForeignSameGroup: Result = withTempDir { dir =>
    installedSkill(dir / "review", G.some, "a")
    SkillGroups.foreignSkill(dir / "review", G.some, none) ==== none
  }

  def testForeignSameOrigin: Result = withTempDir { dir =>
    installedSkill(dir / "review", none[GroupName], "plugins/one/review")
    val incoming = metadataWith(G.some, "owner/repo", "plugins/one/review")
    SkillGroups.foreignSkill(dir / "review", G.some, incoming.some) ==== none
  }

  def testForeignBothUngrouped: Result = withTempDir { dir =>
    installedSkill(dir / "review", none[GroupName], "a")
    SkillGroups.foreignSkill(dir / "review", none[GroupName], metadataWith(none, "other/repo", "a").some) ==== none
  }

  def testForeignNoSkill: Result = withTempDir { dir =>
    SkillGroups.foreignSkill(dir / "review", G.some, none) ==== none
  }

  def testExistingSkillName: Result = withTempDir { dir =>
    installedSkill(dir / "review", G.some, "a")
    writeSkill(dir / "plain", "plain")
    Result.all(
      List(
        SkillGroups.existingSkillName(dir / "review") ==== "grp:review",
        SkillGroups.existingSkillName(dir / "plain") ==== "plain",
      )
    )
  }

  def testSkillsInMixedDir: Result = withTempDir { dir =>
    writeSkill(dir / "grp", "grp")
    SkillGroups.ensureGroupManifest(dir, G)
    writeSkill(dir / "grp" / "skills" / "review", "review")
    Skills.skillsInDir(dir, Agent.Claude, SkillLocation.Project).map(_.qualifiedName).sorted ==== List(
      "grp",
      "grp:review",
    )
  }
}
