package atc.commands

import atc.App
import atc.config.{Config, Configuration, Origin, ProjectTrust}
import atc.platform.PlatformPath

import java.nio.file.{Files, Path}
import scala.util.control.NonFatal

/** Read-only view of the active configuration. */
final class ConfigCommands(app: App):
  import app.{models, tui}

  def run(arg: String): Unit =
    if arg.trim.isEmpty || arg.trim == "show" then show()
    else tui.error("Usage: /config (view the current configuration)")

  private def show(): Unit =
    val current = models.configuration
    tui.println("config layers, in order:")
    current.layers.foreach(l => tui.println(l.describe))
    val keys = current.keys
    if keys.sources.nonEmpty then
      tui.println(s"key bindings: ${keys.names.mkString(", ")} (from ${keys.sources.mkString(", ")})")
    val config = app.agent.config
    val settings = List(
      "safeMode" -> config.safeMode.toString,
      "executionTimeoutMs" -> config.executionTimeoutMs.fold("none")(_.toString),
      "maxToolCalls" -> config.maxToolCalls.toString,
      "respectGitignore" -> config.respectGitignore.toString,
      "predictInput" -> config.predictInput.toString,
      "notifications" -> config.notifications,
      "webSearch" -> current.settings.webSearch.contains(true).toString,
      "autoCompactThreshold" -> config.autoCompactThreshold.toString,
      "compactKeepRatio" -> config.compactKeepRatio.toString,
      "apiReference" -> config.apiReference,
    )
    tui.println(settings.map((key, value) => s"$key=$value").mkString(" "))
    tui.println(app.policy.configSummary.linesIterator.map(atc.perms.PermissionRequest.visible).mkString("\n"))
    tui.println(s"open permission scopes: ${app.policy.openScopeCount}")

object ConfigCommands:
  /** A path under `cwd` relative to it, others as [[PlatformPath.display]] shows them. */
  private[commands] def display(cwd: Path, path: Path): String =
    val abs = path.toAbsolutePath.nn.normalize.nn
    if abs.startsWith(cwd) then cwd.relativize(abs).toString else PlatformPath.display(abs)

  /** The note on a value of `key` saved to `path`, naming a config file that comes after it in
    * `configuration`, sets the key too and so wins over it at the next start. */
  private[commands] def saved(configuration: Configuration, cwd: Path, key: String, path: Path): String =
    def same(p: Path) = p.toAbsolutePath.nn.normalize == path.toAbsolutePath.nn.normalize
    val later = configuration.layers.dropWhile(!_.path.exists(same)).drop(1)
      .filter(l => l.origin != Origin.Session && l.defines(key)).flatMap(_.path).lastOption
    s" (saved to ${display(cwd, path)}" +
      later.fold("")(p => s"; ${display(cwd, p)} also sets $key and wins at the next start") + ")"

  /** Change config files with `write`, then run `use` (which loads them), so that a failure of
    * either leaves the files as they were. `files` are those `write` may change; the global
    * config of `atcDir` among them is created first when it is missing. A project the user
    * trusted stays trusted when its config is among them, and one that was not trusted is not:
    * the user's own edit must not make it ask again. It is trusted again once the files hold
    * their final text, before `use` reads them. On failure the files get their text back, those
    * created are deleted, trust is restored the same way, and the failure is thrown again. */
  private[commands] def editConfigs[A](cwd: Path, atcDir: Path, files: List[Path])(write: => Unit)(use: => A): A =
    val global = atcDir.resolve("config.json").nn
    // A repository can ship `.atc`, or the config in it, as a link that points the write at
    // another file. The global config is the user's own and may be a link they made; it is
    // told apart by its name, since a link to it would resolve to the same file.
    def named(p: Path) = p.toAbsolutePath.nn.normalize
    files.filterNot(named(_) == named(global)).foreach: path =>
      List(path, path.getParent.nn).find(Files.isSymbolicLink(_)).foreach: link =>
        throw IllegalArgumentException(s"$link is a symbolic link; atc does not write a project config through it")
    val originals = files.distinct.filter(Files.exists(_)).map(p => p -> Files.readString(p).nn)
    val created = if files.contains(global) && !Files.exists(global) then Config.ensureGlobal(global) else Nil
    val project = Config.projectRoot(cwd).map(Config.projectPath)
    val trusted = project.exists(p => files.exists(Config.samePath(_, p))) && ProjectTrust.pending(cwd, atcDir).isEmpty
    def retrust(): Unit = if trusted then ProjectTrust.trust(cwd, atcDir)
    try
      write
      retrust()
      use
    catch
      case NonFatal(e) =>
        // Every step runs although one fails, and the failure that started it is what is thrown.
        def restoring(step: => Unit): Unit =
          try step
          catch case NonFatal(failure) => e.addSuppressed(failure)
        originals.foreach((p, text) => restoring(Files.writeString(p, text)))
        created.foreach(p => restoring(Files.deleteIfExists(p)))
        restoring(retrust())
        throw e
