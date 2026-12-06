package aiskills.core.utils

import aiskills.core.{Agent, GroupName, Skill, SkillLocation, SkillLocationInfo}
import cats.syntax.all.*

import scala.util.Try

object Skills {

  /** Check if a path is a directory (follows symlinks). Returns false for broken symlinks. */
  private def isDirectoryOrSymlinkToDirectory(path: os.Path): Boolean =
    Try(os.isDir(path)).getOrElse(false)

  private def toSkill(
    skillDir: os.Path,
    agent: Agent,
    location: SkillLocation,
    group: Option[GroupName],
  ): Option[Skill] = {
    val skillPath = skillDir / "SKILL.md"
    if !os.exists(skillPath) then none[Skill]
    else {
      val content = os.read(skillPath)
      Skill(
        name = skillDir.last,
        description = Yaml.extractYamlField(content, "description"),
        location = location,
        agent = agent,
        path = skillDir,
        group = group,
      ).some
    }
  }

  /** The skills in one skills folder, in both layouts:
    *
    *  - `<dir>/<skill>/SKILL.md`: the group, if any, comes from `.aiskills.json`.
    *  - `<dir>/<group>/.claude-plugin/plugin.json` + `<dir>/<group>/skills/<skill>/SKILL.md`: the group comes from
    *    the manifest name, or the folder name.
    */
  def skillsInDir(dir: os.Path, agent: Agent, location: SkillLocation): List[Skill] =
    if !os.exists(dir) then Nil
    else
      Try(os.list(dir).toList).getOrElse(Nil).filter(isDirectoryOrSymlinkToDirectory).flatMap { entry =>
        // A folder can hold both a flat skill and a group (an older aiskills build made such folders). List both.
        val flat    =
          if os.exists(entry / "SKILL.md") then toSkill(
            entry,
            agent,
            location,
            SkillMetadata.readSkillMetadata(entry).flatMap(_.group)
          ).toList
          else Nil
        val grouped =
          SkillGroups.pluginDirGroup(entry) match {
            case Some(group) =>
              val skillsSub = entry / SkillGroups.GroupSkillsDir
              Try(os.list(skillsSub).toList)
                .getOrElse(Nil)
                .filter(isDirectoryOrSymlinkToDirectory)
                .flatMap(toSkill(_, agent, location, group.some).toList)
            case None => Nil
          }
        flat ++ grouped
      }

  /** Find all installed skills across all agent directories. No deduplication. */
  def findAllSkills(): List[Skill] =
    Dirs.getSearchDirs().flatMap { case (dir, agent, location) => skillsInDir(dir, agent, location) }

  /** Find a specific skill by name (`skill` or `group:skill`). Returns the first match in priority order. */
  def findSkill(skillName: String): Option[SkillLocationInfo] =
    Dirs
      .getSearchDirs()
      .iterator
      .flatMap {
        case (dir, agent, location) =>
          SkillGroups.resolveRef(skillName, skillsInDir(dir, agent, location)).toOption.toList.flatten
      }
      .nextOption()
      .map { skill =>
        val skillPath = skill.path / "SKILL.md"
        SkillLocationInfo(
          path = skillPath,
          baseDir = skill.path,
          source = skill.path / os.up,
          agent = skill.agent,
          location = skill.location,
        )
      }

  /** Find all skills installed for a specific agent. */
  def findSkillsByAgent(agent: Agent, location: SkillLocation): List[Skill] =
    skillsInDir(Dirs.getSkillsDir(agent, location), agent, location)
}
