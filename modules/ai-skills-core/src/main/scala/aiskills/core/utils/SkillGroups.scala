package aiskills.core.utils

import aiskills.core.{GroupName, Skill, SkillLayout, SkillSourceMetadata}
import cats.syntax.all.*
import io.circe.Json
import io.circe.parser.parse

import scala.util.Try

/** Skill groups: where a grouped skill lives in a skills folder, how a source repo declares groups, and how a user
  * names a skill as `skill`, `group:skill` or `group`.
  */
object SkillGroups {

  val PluginManifestDir: String  = ".claude-plugin"
  val PluginManifestFile: String = "plugin.json"
  val GroupSkillsDir: String     = "skills"

  private val AgentPluginsSchemaPrefix: String = "https://agent-plugins.org/schemas/"

  private val MarketplaceManifestPaths: List[os.RelPath] = List(os.RelPath(".claude-plugin/marketplace.json"))

  /** Plugin manifests that give a group to the skills below them, in the order they are tried in one folder. */
  private val PluginManifestPaths: List[os.RelPath] = List(
    os.RelPath(".claude-plugin/plugin.json"),
    os.RelPath(".codex-plugin/plugin.json"),
    os.RelPath(".cursor-plugin/plugin.json"),
  )

  /** `group:name` for a grouped skill, or `name`. */
  def qualifiedName(group: Option[GroupName], name: String): String =
    group.fold(name)(g => s"${g.value}:$name")

  /** A valid group name follows the same rule as a skill name, because it becomes a folder name. */
  def toGroupName(name: String): Option[GroupName] =
    if SkillNameValidation.validate(name).isEmpty then GroupName(name).some else none[GroupName]

  // ---------------------------------------------------------------------------
  // Layout in a skills folder
  // ---------------------------------------------------------------------------

  /** The folder of the skill `name` in `skillsDir` for the given layout and group. */
  def skillPath(skillsDir: os.Path, layout: SkillLayout, group: Option[GroupName], name: String): os.Path =
    (layout, group) match {
      case (SkillLayout.PluginDir, Some(g)) => skillsDir / g.value / GroupSkillsDir / name
      case (SkillLayout.PluginDir, None) | (SkillLayout.Flat, _) => skillsDir / name
    }

  /** Create `<skillsDir>/<group>/skills/` and write `<skillsDir>/<group>/.claude-plugin/plugin.json` with the group
    * name, unless a manifest is there.
    */
  def ensureGroupManifest(skillsDir: os.Path, group: GroupName): Unit = {
    os.makeDir.all(skillsDir / group.value / GroupSkillsDir)
    val manifest = skillsDir / group.value / PluginManifestDir / PluginManifestFile
    if os.exists(manifest) then ()
    else os.write(manifest, Json.obj("name" -> Json.fromString(group.value)).spaces2 + "\n", createFolders = true)
  }

  /** Remove `<skillsDir>/<group>` when its `skills/` folder has no skill left and the folder holds nothing else than
    * the plugin manifest that aiskills writes. A folder with other content is kept.
    */
  def removeGroupIfEmpty(skillsDir: os.Path, group: GroupName): Unit = {
    val groupDir     = skillsDir / group.value
    val skillsSub    = groupDir / GroupSkillsDir
    val noSkills     = !os.exists(skillsSub) || Try(os.list(skillsSub).isEmpty).getOrElse(false)
    val onlyOurs     =
      Try(os.list(groupDir).forall(p => p.last === PluginManifestDir || p.last === GroupSkillsDir)).getOrElse(false)
    val manifest     = groupDir / PluginManifestDir
    val manifestOnly =
      !os.exists(manifest) || Try(os.list(manifest).forall(_.last === PluginManifestFile)).getOrElse(false)
    if os.isDir(groupDir) && noSkills && onlyOurs && manifestOnly then os.remove.all(groupDir) else ()
  }

  /** A skill folder and a group folder that need the same path in one skills folder. */
  enum FolderClash {

    /** The folder of the group is a flat skill with the same name. */
    case GroupOnSkill(group: GroupName, dir: os.Path)

    /** The folder of the flat skill is a group with the same name. */
    case SkillOnGroup(name: String, dir: os.Path)
  }

  /** The clash, if any, when the skill `name` (in `group`) is written to `skillsDir` with `layout`. A grouped skill in
    * the plugin layout needs `<skillsDir>/<group>` as a group folder. A flat skill needs `<skillsDir>/<name>` as a
    * skill folder.
    */
  def folderClash(
    skillsDir: os.Path,
    layout: SkillLayout,
    group: Option[GroupName],
    name: String
  ): Option[FolderClash] =
    (layout, group) match {
      case (SkillLayout.PluginDir, Some(g)) =>
        val dir = skillsDir / g.value
        if os.exists(dir / "SKILL.md") then FolderClash.GroupOnSkill(g, dir).some else none[FolderClash]
      case (SkillLayout.PluginDir, None) | (SkillLayout.Flat, _) =>
        val dir = skillsDir / name
        if isGroupFolder(dir) then FolderClash.SkillOnGroup(name, dir).some else none[FolderClash]
    }

  def renderFolderClash(clash: FolderClash): String =
    clash match {
      case FolderClash.GroupOnSkill(group, dir) =>
        s"Group '${group.value}' needs the folder ${Dirs.displayPath(dir)}, but the skill '${group.value}' is in it. Remove the skill '${group.value}', or install the group for another agent."
      case FolderClash.SkillOnGroup(name, dir) =>
        s"Skill '$name' needs the folder ${Dirs.displayPath(dir)}, but the group '$name' is in it. Remove the group '$name', or install the skill for another agent."
    }

  /** A folder that has a plugin manifest folder, so it is (or is also) a group folder. */
  def isGroupFolder(dir: os.Path): Boolean =
    Try(os.isDir(dir / PluginManifestDir)).getOrElse(false)

  /** The name (`group:skill` or `skill`) of the skill in `existingDir` when it is a different skill than the incoming
    * one: its group differs, and it does not come from the same place (same `source`, `subpath` and `localPath`). A
    * reinstall or an update of the same skill is not a clash. None when there is no skill in `existingDir`.
    */
  def foreignSkill(
    existingDir: os.Path,
    incomingGroup: Option[GroupName],
    incoming: Option[SkillSourceMetadata],
  ): Option[String] =
    if !os.exists(existingDir / "SKILL.md") then none[String]
    else {
      val meta          = SkillMetadata.readSkillMetadata(existingDir)
      val existingGroup = meta.flatMap(_.group)
      val sameOrigin    = (meta, incoming) match {
        case (Some(m), Some(i)) => m.source === i.source && m.subpath === i.subpath && m.localPath === i.localPath
        case (Some(_), None) | (None, _) => false
      }
      if existingGroup === incomingGroup || sameOrigin then none[String]
      else qualifiedName(existingGroup, existingDir.last).some
    }

  /** The name (`group:skill` or `skill`) of the skill in a folder, from its metadata. */
  def existingSkillName(skillDir: os.Path): String =
    qualifiedName(SkillMetadata.readSkillMetadata(skillDir).flatMap(_.group), skillDir.last)

  /** The group of a plugin folder in a skills folder: the manifest `name`, or the folder name. None when the folder
    * is not a plugin folder (no `.claude-plugin/plugin.json` or no `skills/` folder).
    */
  def pluginDirGroup(dir: os.Path): Option[GroupName] = {
    val manifest = dir / PluginManifestDir / PluginManifestFile
    if os.exists(manifest) && Try(os.isDir(dir / GroupSkillsDir))
      .getOrElse(false) then readManifestName(manifest).flatMap(toGroupName).orElse(toGroupName(dir.last))
    else none[GroupName]
  }

  // ---------------------------------------------------------------------------
  // Groups in a source repo
  // ---------------------------------------------------------------------------

  /** The groups found in a source repo.
    * @param byDir
    *   the group of each skill folder that has one
    * @param warnings
    *   problems found while reading the manifests. They do not stop the install
    */
  final case class SourceGroups(byDir: Map[os.Path, GroupName], warnings: List[String])

  /** Find the group of each skill folder in `repoDir`.
    *
    *  1. `.claude-plugin/marketplace.json`: each plugin in `plugins` gives its `name` to the skills in its `skills`
    *     list (paths relative to its `source`), or, without `skills`, to all skills under its `source` folder. When 2
    *     plugins list the same skill, the first one wins.
    *  2. Otherwise the nearest plugin manifest above the skill folder, up to `repoDir`: `.claude-plugin/plugin.json`,
    *     `.codex-plugin/plugin.json`, `.cursor-plugin/plugin.json`, or a `plugin.json` with an Agent Plugins
    *     `$schema`.
    *
    * A name that is not a valid skill name is ignored with a warning.
    */
  def detectSourceGroups(repoDir: os.Path, skillDirs: List[os.Path]): SourceGroups = {
    val (fromMarketplace, marketplaceWarnings) = marketplaceGroups(repoDir, skillDirs)

    val (fromManifests, manifestWarnings) =
      skillDirs
        .filterNot(fromMarketplace.contains)
        .foldLeft((Map.empty[os.Path, GroupName], List.empty[String])) {
          case ((acc, warnings), skillDir) =>
            nearestManifestName(repoDir, skillDir) match {
              case Some((manifest, name)) =>
                toGroupName(name) match {
                  case Some(group) => (acc + (skillDir -> group), warnings)
                  case None =>
                    (acc, warnings :+ invalidGroupWarning(name, manifest.relativeTo(repoDir).toString))
                }
              case None => (acc, warnings)
            }
        }

    SourceGroups(fromMarketplace ++ fromManifests, (marketplaceWarnings ++ manifestWarnings).distinct)
  }

  private def invalidGroupWarning(name: String, where: String): String =
    s"Ignored group '$name' in $where: it is not a valid skill name (a-z, 0-9 and -, 1-64 characters)"

  private def marketplaceGroups(
    repoDir: os.Path,
    skillDirs: List[os.Path],
  ): (Map[os.Path, GroupName], List[String]) =
    MarketplaceManifestPaths
      .map(repoDir / _)
      .filter(p => Try(os.isFile(p)).getOrElse(false))
      .flatMap(p => readJson(p).map(p -> _))
      .foldLeft((Map.empty[os.Path, GroupName], List.empty[String])) {
        case ((acc, warnings), (manifestPath, json)) =>
          val where   = manifestPath.relativeTo(repoDir).toString
          val plugins = json.hcursor.downField("plugins").focus.flatMap(_.asArray).getOrElse(Vector.empty).toList
          plugins.foldLeft((acc, warnings)) {
            case ((acc2, warnings2), plugin) =>
              val c      = plugin.hcursor
              val name   = c.get[String]("name").toOption
              val source = c.get[String]("source").toOption
              (name, source) match {
                case (Some(n), Some(src)) =>
                  toGroupName(n) match {
                    case None => (acc2, warnings2 :+ invalidGroupWarning(n, where))
                    case Some(group) =>
                      val members = pluginMembers(repoDir, src, c.get[List[String]]("skills").toOption, skillDirs)
                      members.foldLeft((acc2, warnings2)) {
                        case ((acc3, warnings3), skillDir) =>
                          acc3.get(skillDir) match {
                            case Some(existing) if existing =!= group =>
                              val rel = skillDir.relativeTo(repoDir).toString
                              (
                                acc3,
                                warnings3 :+ s"Skill '$rel' is in plugins '${existing.value}' and '${group.value}' in $where. Using '${existing.value}'",
                              )
                            case Some(_) => (acc3, warnings3)
                            case None => (acc3 + (skillDir -> group), warnings3)
                          }
                      }
                  }
                case _ =>
                  // A plugin from another repo (object source) or without a name gives no group here.
                  (acc2, warnings2)
              }
          }
      }

  /** The skill folders of one marketplace plugin. Paths that leave the repo are ignored. */
  private def pluginMembers(
    repoDir: os.Path,
    source: String,
    skills: Option[List[String]],
    skillDirs: List[os.Path],
  ): List[os.Path] =
    resolveInside(repoDir, repoDir, source).fold(List.empty[os.Path]) { root =>
      skills match {
        case Some(paths) =>
          val wanted = paths.flatMap(resolveInside(repoDir, root, _)).toSet
          skillDirs.filter(wanted.contains)
        case None =>
          skillDirs.filter(_.startsWith(root))
      }
    }

  private def resolveInside(repoDir: os.Path, base: os.Path, relative: String): Option[os.Path] =
    Try(base / os.RelPath(relative.stripPrefix("./").stripSuffix("/") match {
      case "" => "."
      case other => other
    })).toOption.filter(_.startsWith(repoDir))

  /** The nearest plugin manifest above `skillDir`, from its parent up to `repoDir`, and its `name`. */
  private def nearestManifestName(repoDir: os.Path, skillDir: os.Path): Option[(os.Path, String)] =
    Iterator
      .iterate(skillDir / os.up)(_ / os.up)
      .takeWhile(dir => dir.startsWith(repoDir))
      .map(manifestNameIn)
      .collectFirst { case Some(found) => found }

  private def manifestNameIn(dir: os.Path): Option[(os.Path, String)] = {
    val vendor = PluginManifestPaths
      .map(dir / _)
      .find(p => Try(os.isFile(p)).getOrElse(false))
      .flatMap(p => readManifestName(p).map(p -> _))
    vendor.orElse {
      val root = dir / PluginManifestFile
      if Try(os.isFile(root)).getOrElse(false) then readJson(root).flatMap { json =>
        val c        = json.hcursor
        val schemaOk = c.get[String]("$schema").toOption.exists(_.startsWith(AgentPluginsSchemaPrefix))
        if schemaOk then c.get[String]("name").toOption.map(root -> _) else none[(os.Path, String)]
      }
      else none[(os.Path, String)]
    }
  }

  private def readJson(path: os.Path): Option[Json] =
    Try(os.read(path)).toOption.flatMap(raw => parse(raw).toOption)

  /** The `name` field of a JSON manifest. */
  def readManifestName(path: os.Path): Option[String] =
    readJson(path).flatMap(_.hcursor.get[String]("name").toOption).map(_.trim).filter(_.nonEmpty)

  // ---------------------------------------------------------------------------
  // Names that users type
  // ---------------------------------------------------------------------------

  /** A skill as a user names it in a command. */
  enum SkillRef {

    /** `skill`, or `group` for all skills in the group when no skill has this name */
    case Bare(name: String)

    /** `group:skill` */
    case Qualified(group: GroupName, name: String)
  }

  enum SkillRefError {
    case NotFound(input: String)

    /** A bare name that matches skills in more than one group */
    case Ambiguous(input: String, candidates: List[String])
  }

  def parseRef(input: String): SkillRef =
    input.indexOf(':') match {
      case -1 => SkillRef.Bare(input)
      case i => SkillRef.Qualified(GroupName(input.substring(0, i)), input.substring(i + 1))
    }

  /** The skills that a reference names.
    *
    *  - `group:skill`: the skills with this group and name.
    *  - `skill`: the skills with this name, when they are all in the same group (or all ungrouped). When they are
    *    in more than 1 group, the result is `Ambiguous`.
    *  - `group`: when no skill has the name, all skills in the group with this name.
    */
  def resolveRef(input: String, skills: List[Skill]): Either[SkillRefError, List[Skill]] =
    parseRef(input) match {
      case SkillRef.Qualified(group, name) =>
        skills.filter(s => s.name === name && s.group.exists(_ === group)) match {
          case Nil => SkillRefError.NotFound(input).asLeft
          case found => found.asRight
        }

      case SkillRef.Bare(name) =>
        skills.filter(_.name === name) match {
          case Nil =>
            skills.filter(_.group.exists(_.value === name)) match {
              case Nil => SkillRefError.NotFound(input).asLeft
              case found => found.asRight
            }
          case found =>
            val groups = found.map(_.group).distinct
            if groups.length > 1 then SkillRefError
              .Ambiguous(input, groups.map(g => qualifiedName(g, name)).sorted)
              .asLeft
            else found.asRight
        }
    }

  /** A message for a reference error. */
  def renderRefError(error: SkillRefError): String =
    error match {
      case SkillRefError.NotFound(input) => s"Skill '$input' not found"
      case SkillRefError.Ambiguous(input, candidates) =>
        s"Skill name '$input' is in more than one group. Use one of: ${candidates.mkString(", ")}"
    }

  // ---------------------------------------------------------------------------
  // Codex reads both .codex/skills and .agents/skills
  // ---------------------------------------------------------------------------

  /** Grouped Codex skills that are also in the Universal folder with the same group and name. Codex reads both
    * folders, so it can list such a skill twice: `<group>:<skill>` and `<skill>`.
    */
  def codexDuplicates(codexSkills: List[Skill], universalSkills: List[Skill]): List[Skill] =
    codexSkills.filter { c =>
      c.group.isDefined && universalSkills.exists(u => u.name === c.name && u.group === c.group)
    }
}
