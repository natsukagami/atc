package atc.commands

import atc.TestEnv
import atc.config.{Config, ProjectTrust}

import java.nio.file.Files

class ConfigCommandsSuite extends munit.FunSuite:
  test("a project config that is a link, or lies in a linked .atc, is not written"):
    // A repository can ship either, pointing the write at a file of the user's.
    val atcDir = TestEnv.tempDir("atc-home")
    val victim = TestEnv.tempDir("atc-victim").resolve("settings.json").nn
    Files.writeString(victim, """{ "model": "kept" }""")
    def refused(config: java.nio.file.Path): Unit =
      val root = config.getParent.nn.getParent.nn
      val e = intercept[IllegalArgumentException]:
        ConfigCommands.editConfigs(root, atcDir, List(config))(Config.setTopLevel(config, "model", ujson.Str("x")))(())
      assert(e.getMessage.nn.contains("is a symbolic link"), e.getMessage)
      assertEquals(Files.readString(victim), """{ "model": "kept" }""")
    val linkedFile = TestEnv.tempDir("atc-project")
    Files.createDirectories(linkedFile.resolve(".atc"))
    assume(TestEnv.trySymbolicLink(Config.projectPath(linkedFile), victim), "symbolic links are unavailable")
    refused(Config.projectPath(linkedFile))
    val linkedDir = TestEnv.tempDir("atc-project")
    Files.writeString(victim.resolveSibling("config.json"), """{ "model": "kept" }""")
    Files.createSymbolicLink(linkedDir.resolve(".atc"), victim.getParent)
    refused(Config.projectPath(linkedDir))
    assertEquals(Files.readString(victim.resolveSibling("config.json")), """{ "model": "kept" }""")
    // The global config is the user's own: a link they made there is written through.
    val global = atcDir.resolve("config.json").nn
    Files.createSymbolicLink(global, victim)
    ConfigCommands.editConfigs(
      linkedFile,
      atcDir,
      List(global)
    )(Config.setTopLevel(global, "model", ujson.Str("x")))(())
    assertEquals(ujson.read(Files.readString(victim))("model").str, "x")

  test("a config edit keeps a trusted project trusted, and a failed one restores the files and the trust"):
    val atcDir = TestEnv.tempDir("atc-home")
    def project(trusted: Boolean) =
      val root = TestEnv.tempDir("atc-project")
      Files.createDirectories(root.resolve(".atc"))
      Files.writeString(Config.projectPath(root), """{ "commands": ["ls"] }""")
      if trusted then ProjectTrust.trust(root, atcDir)
      root
    def webSearch(root: java.nio.file.Path) = Config.setTopLevel(Config.projectPath(root), "webSearch", ujson.True)
    val trusted = project(trusted = true)
    ConfigCommands.editConfigs(trusted, atcDir, List(Config.projectPath(trusted)))(webSearch(trusted))(())
    assertEquals(ProjectTrust.pending(trusted, atcDir), None, "the user's own edit keeps it trusted")
    val untrusted = project(trusted = false)
    ConfigCommands.editConfigs(untrusted, atcDir, List(Config.projectPath(untrusted)))(webSearch(untrusted))(())
    assert(ProjectTrust.pending(untrusted, atcDir).isDefined, "and does not trust one that was not")
    val config = Config.projectPath(trusted)
    val before = Files.readString(config)
    val global = atcDir.resolve("config.json").nn
    intercept[IllegalStateException]:
      ConfigCommands.editConfigs(trusted, atcDir, List(config, global)) {
        Config.setTopLevel(config, "hosts", ujson.Arr("example.com"))
        Config.setTopLevel(global, "model", ujson.Str("m"))
      }(throw IllegalStateException("the reload failed"))
    assertEquals(Files.readString(config), before)
    assert(!Files.exists(global), "the global config it created is gone")
    assertEquals(ProjectTrust.pending(trusted, atcDir), None)
