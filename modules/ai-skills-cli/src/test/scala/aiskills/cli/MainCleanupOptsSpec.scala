package aiskills.cli

import aiskills.cli.commands.Cleanup.{CleanupOptions, Confirmation}
import aiskills.core.SkillLocation
import com.monovore.decline.{Command, Help}
import hedgehog.*
import hedgehog.runner.*

object MainCleanupOptsSpec extends Properties {

  override def tests: List[Test] = List(
    example("no flags: Ask, no scope flag", testNoFlags),
    example("--yes: AssumeYes, no scope flag", testYesLong),
    example("-y: AssumeYes, no scope flag", testYesShort),
    example("--project: Ask, project scope", testProject),
    example("-g: Ask, global scope", testGlobalShort),
    example("-p -g: Ask, both scopes", testBothScopes),
    example("--project --yes: AssumeYes, project scope", testProjectYes),
    example("an unknown flag is an error", testUnknownFlag),
  )

  private def parse(args: List[String]): Either[Help, CleanupOptions] =
    Command("cleanup", "test")(Main.cleanupOpts).parse(args)

  private def testNoFlags: Result =
    parse(Nil) ==== Right(CleanupOptions(Confirmation.Ask, Set.empty))

  private def testYesLong: Result =
    parse(List("--yes")) ==== Right(CleanupOptions(Confirmation.AssumeYes, Set.empty))

  private def testYesShort: Result =
    parse(List("-y")) ==== Right(CleanupOptions(Confirmation.AssumeYes, Set.empty))

  private def testProject: Result =
    parse(List("--project")) ==== Right(CleanupOptions(Confirmation.Ask, Set(SkillLocation.Project)))

  private def testGlobalShort: Result =
    parse(List("-g")) ==== Right(CleanupOptions(Confirmation.Ask, Set(SkillLocation.Global)))

  private def testBothScopes: Result =
    parse(List("-p", "-g")) ====
      Right(CleanupOptions(Confirmation.Ask, Set(SkillLocation.Project, SkillLocation.Global)))

  private def testProjectYes: Result =
    parse(List("--project", "--yes")) ==== Right(CleanupOptions(Confirmation.AssumeYes, Set(SkillLocation.Project)))

  private def testUnknownFlag: Result =
    Result.assert(parse(List("--force")).isLeft)
}
