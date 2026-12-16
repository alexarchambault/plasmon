package plasmon.integration

import com.google.gson.Gson
import org.eclipse.lsp4j as l
import org.eclipse.lsp4j.services.LanguageServer

import java.io.OutputStream
import java.util.concurrent.{Future as JFuture, TimeUnit}

import scala.concurrent.duration.FiniteDuration
import scala.jdk.CollectionConverters.*

/** Everything a test asks a running plasmon server to do.
  *
  * There are two implementations, one per [[TestMode]]: [[ServerDriver.Lsp]] sends LSP requests the
  * way the editor extension does, [[ServerDriver.Cli]] runs `plasmon <command>` in the workspace
  * the way a terminal does. Tests are written against this interface alone, so the same test body -
  * checked against the same fixtures - covers both entry points.
  *
  * The two are genuinely separate ways in, down to the connection: a server for
  * [[ServerDriver.Cli]] is started with `--lsp=false`, so it has no client at all - it works out
  * its workspace from where it was started, and every last thing a test does to it, from opening a
  * document to shutting it down, goes over the command socket.
  */
trait ServerDriver {
  def mode: TestMode
  def workspace: os.Path

  /** Stops the server, and lets it get on with shutting down. */
  def stopServer(): Unit

  /** Starts the build tool `toolId`, discovered under `discoverId` from `currentFile`. */
  def loadBuildTool(discoverId: String, toolId: String, currentFile: os.Path): Unit

  /** Loads every module of every loaded build tool, and indexes them. */
  def loadAllModules(toplevelCacheOnly: Boolean): Unit

  /** Loads the module `currentFile` belongs to. */
  def loadModuleOf(currentFile: os.Path): Unit

  /** Compiles the module `currentFile` belongs to, whether or not compilation succeeds. */
  def compile(currentFile: os.Path): Unit

  /** Re-indexes the loaded modules. */
  def index(): Unit

  /** Tells the server a file was opened in the editor, holding `content`.
    *
    * Returns the workspace edits the server asks for in reaction - a package clause for a new,
    * empty file, typically - once they have been applied to disk. `expectedEdits` is how many to
    * wait for: over LSP they come back on their own as `workspace/applyEdit` requests, so with 0
    * there is nothing to wait for.
    */
  def didOpen(
    path: os.Path,
    version: Int,
    content: String,
    expectedEdits: Int = 0,
    timeout: FiniteDuration = TestUtil.baseTimeout
  ): Seq[l.WorkspaceEdit]

  /** Tells the server the editor's copy of a file now holds `content`. */
  def didChange(path: os.Path, version: Int, content: String): Unit

  /** `null` when there is nothing to show. */
  def hover(path: os.Path, pos: l.Position): l.Hover
  def definition(path: os.Path, pos: l.Position): Seq[l.Location]
  def completion(path: os.Path, pos: l.Position): l.CompletionList
  def signatureHelp(path: os.Path, pos: l.Position): l.SignatureHelp
  def codeLens(path: os.Path): Seq[l.CodeLens]
  def documentHighlight(path: os.Path, pos: l.Position): Seq[l.DocumentHighlight]
  def typeDefinition(path: os.Path, pos: l.Position): Seq[l.Location]
  def selectionRange(path: os.Path, pos: l.Position): Seq[l.SelectionRange]

  /** `null` when there are none. */
  def semanticTokens(path: os.Path): l.SemanticTokens

  /** The inlay hints of the whole file. */
  def inlayHints(path: os.Path): Seq[l.InlayHint]

  /** The code actions of a range
    *
    * `diagnostics` are those an editor would pass along, the ones it was sent for the file. The
    * command line has the presentation compiler type check the file instead.
    */
  def codeActions(
    path: os.Path,
    range: l.Range,
    diagnostics: Seq[l.Diagnostic],
    only: Seq[String] = Nil
  ): Seq[l.CodeAction]

  /** The range of the symbol to rename at `pos`, if it can be renamed. */
  def prepareRename(path: os.Path, pos: l.Position): Option[l.Range]

  /** Renames the symbol at `pos`, and applies the resulting edit to the files on disk.
    *
    * Left when the server refused.
    */
  def rename(path: os.Path, pos: l.Position, newName: String): Either[String, l.WorkspaceEdit]

  /** Waits for a build to report diagnostics for `path`, as the client would see them published. */
  def awaitDiagnostics(path: os.Path, timeout: FiniteDuration): l.PublishDiagnosticsParams
}

object ServerDriver {

  private def identifier(path: os.Path): l.TextDocumentIdentifier =
    new l.TextDocumentIdentifier(path.toNIO.toUri.toASCIIString)

  private def languageIdOf(path: os.Path): String =
    if (path.last.endsWith(".java")) "java" else "scala"

  final case class Lsp(
    lsp: LanguageServer,
    workspace: os.Path,
    client: l.services.LanguageClient,
    /** Completes when the connection ends, one way or another. */
    listening: JFuture[Void]
  ) extends ServerDriver {

    def mode = TestMode.Lsp

    def stopServer(): Unit = {
      lsp.shutdown().get(10L, TimeUnit.SECONDS)
      lsp.exit()
    }

    def executeCommand(command: String, arguments: Object*): Object = {
      val params = new l.ExecuteCommandParams
      params.setCommand(command)
      params.setArguments(arguments.toList.asJava)
      lsp.getWorkspaceService.executeCommand(params).get()
    }

    def loadBuildTool(discoverId: String, toolId: String, currentFile: os.Path): Unit = {
      val res = executeCommand(
        "plasmon/loadBuildTool",
        discoverId,
        toolId,
        currentFile.toNIO.toUri.toASCIIString
      )
      val obj     = new Gson().toJsonTree(res).getAsJsonObject
      val success = obj.get("success").getAsBoolean
      if (!success) {
        val error = Option(obj.get("error")).filter(!_.isJsonNull).map(_.getAsString)
        sys.error(s"Error loading build tool $toolId / $discoverId: ${error.getOrElse("")}")
      }
    }

    def loadAllModules(toplevelCacheOnly: Boolean): Unit = {
      executeCommand("plasmon/loadAllModules", Boolean.box(toplevelCacheOnly))
    }

    def loadModuleOf(currentFile: os.Path): Unit = {
      val currentFileUri = currentFile.toNIO.toUri.toASCIIString
      val res            = executeCommand("plasmon/listModulesOf", currentFileUri)
      val modules = new Gson()
        .toJsonTree(res)
        .getAsJsonArray
        .asScala
        .map(_.getAsJsonObject)
        .filter(_.has("uri"))
        .toVector
      if (modules.isEmpty)
        sys.error(s"No module found for $currentFile")
      // Same as `plasmon module load`: nothing to do if the file already has a module loaded,
      // else the best candidate, which comes first
      if (!modules.exists(_.get("alreadyLoaded").getAsBoolean)) {
        val module = modules.head

        val loadRes = executeCommand(
          "plasmon/loadModule",
          module.get("workspace").getAsString,
          module.get("server").getAsString,
          module.get("uri").getAsString
        )
        val loadObj = new Gson().toJsonTree(loadRes).getAsJsonObject
        if (loadObj.has("error") && !loadObj.get("error").getAsString.isEmpty)
          sys.error(
            s"Error loading module ${module.get("label").getAsString}: " +
              loadObj.get("error").getAsString
          )
      }
    }

    def compile(currentFile: os.Path): Unit = {
      executeCommand("plasmon/compile", currentFile.toNIO.toUri.toASCIIString)
    }

    def index(): Unit = {
      executeCommand("plasmon/index")
    }

    def didOpen(
      path: os.Path,
      version: Int,
      content: String,
      expectedEdits: Int,
      timeout: FiniteDuration
    ): Seq[l.WorkspaceEdit] = {
      val mockClientOpt = client match {
        case client0: MockLanguageClient => Some(client0)
        case _ =>
          if (expectedEdits > 0)
            sys.error(s"Cannot wait for workspace edits with language client $client")
          None
      }
      // Marked before the notification goes out: the edits come back on their own, and could
      // already have landed by the time we look
      val seenBefore = mockClientOpt.fold(0)(_.appliedEditCount)

      lsp.getTextDocumentService.didOpen(
        new l.DidOpenTextDocumentParams(
          new l.TextDocumentItem(
            path.toNIO.toUri.toASCIIString,
            languageIdOf(path),
            version,
            content
          )
        )
      )

      if (expectedEdits <= 0) Nil
      else {
        val edits = mockClientOpt.get.awaitAppliedEdits(seenBefore, expectedEdits, timeout)
        if (edits.length < expectedEdits)
          sys.error(
            s"Expected $expectedEdits workspace edit(s) after opening $path, got ${edits.length}"
          )
        edits
      }
    }

    def didChange(path: os.Path, version: Int, content: String): Unit =
      lsp.getTextDocumentService.didChange(
        new l.DidChangeTextDocumentParams(
          new l.VersionedTextDocumentIdentifier(path.toNIO.toUri.toASCIIString, version),
          List(new l.TextDocumentContentChangeEvent(content)).asJava
        )
      )

    def hover(path: os.Path, pos: l.Position): l.Hover =
      lsp.getTextDocumentService
        .hover(new l.HoverParams(identifier(path), pos))
        .get()

    def definition(path: os.Path, pos: l.Position): Seq[l.Location] = {
      val resp = lsp.getTextDocumentService
        .definition(new l.DefinitionParams(identifier(path), pos))
        .get()
      if (resp == null) Nil
      else {
        assert(resp.isLeft, s"Expected locations, got location links ($resp)")
        resp.getLeft.asScala.toSeq
      }
    }

    def completion(path: os.Path, pos: l.Position): l.CompletionList = {
      val resp = lsp.getTextDocumentService
        .completion(
          new l.CompletionParams(
            identifier(path),
            pos,
            new l.CompletionContext(l.CompletionTriggerKind.Invoked)
          )
        )
        .get()
      assert(resp != null, "Expected a completion response")
      assert(resp.isRight, s"Expected a completion list, got a list of items ($resp)")
      resp.getRight
    }

    def signatureHelp(path: os.Path, pos: l.Position): l.SignatureHelp =
      lsp.getTextDocumentService
        .signatureHelp(new l.SignatureHelpParams(identifier(path), pos))
        .get()

    def codeLens(path: os.Path): Seq[l.CodeLens] =
      Option(
        lsp.getTextDocumentService
          .codeLens(new l.CodeLensParams(identifier(path)))
          .get()
      ).toSeq.flatMap(_.asScala.toSeq)

    def documentHighlight(path: os.Path, pos: l.Position): Seq[l.DocumentHighlight] =
      Option(
        lsp.getTextDocumentService
          .documentHighlight(new l.DocumentHighlightParams(identifier(path), pos))
          .get()
      ).toSeq.flatMap(_.asScala.toSeq)

    def typeDefinition(path: os.Path, pos: l.Position): Seq[l.Location] = {
      val resp = lsp.getTextDocumentService
        .typeDefinition(new l.TypeDefinitionParams(identifier(path), pos))
        .get()
      if (resp == null) Nil
      else {
        assert(resp.isLeft, s"Expected locations, got location links ($resp)")
        resp.getLeft.asScala.toSeq
      }
    }

    def selectionRange(path: os.Path, pos: l.Position): Seq[l.SelectionRange] =
      Option(
        lsp.getTextDocumentService
          .selectionRange(new l.SelectionRangeParams(identifier(path), List(pos).asJava))
          .get()
      ).toSeq.flatMap(_.asScala.toSeq)

    def semanticTokens(path: os.Path): l.SemanticTokens =
      lsp.getTextDocumentService
        .semanticTokensFull(new l.SemanticTokensParams(identifier(path)))
        .get()

    def inlayHints(path: os.Path): Seq[l.InlayHint] = {
      val lineCount = os.read(path).linesWithSeparators.length
      val range     = new l.Range(new l.Position(0, 0), new l.Position(lineCount, 0))
      Option(
        lsp.getTextDocumentService
          .inlayHint(new l.InlayHintParams(identifier(path), range))
          .get()
      ).toSeq.flatMap(_.asScala.toSeq)
    }

    def codeActions(
      path: os.Path,
      range: l.Range,
      diagnostics: Seq[l.Diagnostic],
      only: Seq[String]
    ): Seq[l.CodeAction] = {
      val context = new l.CodeActionContext(diagnostics.asJava)
      if (only.nonEmpty)
        context.setOnly(only.asJava)
      Option(
        lsp.getTextDocumentService
          .codeAction(new l.CodeActionParams(identifier(path), range, context))
          .get()
      ).toSeq.flatMap(_.asScala).map { either =>
        assert(either.isRight, s"Expected a code action, got $either")
        either.getRight
      }
    }

    def prepareRename(path: os.Path, pos: l.Position): Option[l.Range] =
      Option(
        lsp.getTextDocumentService
          .prepareRename(new l.PrepareRenameParams(identifier(path), pos))
          .get()
      ).map { resp =>
        assert(resp.isFirst, s"Expected a range, got $resp")
        resp.getFirst
      }

    def rename(path: os.Path, pos: l.Position, newName: String): Either[String, l.WorkspaceEdit] =
      try {
        val edit = lsp.getTextDocumentService
          .rename(new l.RenameParams(identifier(path), pos, newName))
          .get()
        WorkspaceEdits.applyToDisk(edit)
        Right(edit)
      }
      catch {
        case e: java.util.concurrent.ExecutionException
            if e.getCause.isInstanceOf[org.eclipse.lsp4j.jsonrpc.ResponseErrorException] =>
          Left(e.getCause.getMessage)
      }

    /** Sends the client settings, the way VS Code does for those of a section it synchronizes. */
    def didChangeConfiguration(settings: com.google.gson.JsonElement): Unit =
      lsp.getWorkspaceService.didChangeConfiguration(new l.DidChangeConfigurationParams(settings))

    def awaitDiagnostics(path: os.Path, timeout: FiniteDuration): l.PublishDiagnosticsParams =
      client match {
        case client0: MockLanguageClient =>
          client0.awaitDiagnostics(path, timeout).getOrElse {
            sys.error(s"No diagnostics published for $path after $timeout")
          }
        case other =>
          sys.error(s"Cannot wait for diagnostics with language client $other")
      }
  }

  final case class Cli(
    workspace: os.Path,
    errOpt: Option[OutputStream]
  ) extends ServerDriver {

    def mode = TestMode.Cli

    def stopServer(): Unit =
      run("exit")

    /** Waits for the server to be listening on its command socket.
      *
      * Stands in for the `initialize` round trip an LSP client would have made: the server was
      * started with `--lsp=false`, so nothing so far has waited for it to be up, and its socket
      * appears a moment before it is ready to answer on it.
      */
    def awaitReady(timeout: FiniteDuration): Unit = {
      val deadline = System.currentTimeMillis() + timeout.toMillis
      def helper(): Unit =
        try TestUtil.serverCommandOutput(workspace, errOpt)("about")
        catch {
          case e: os.SubprocessException =>
            if (System.currentTimeMillis() >= deadline)
              throw new Exception(s"Server in $workspace not answering after $timeout", e)
            Thread.sleep(100L)
            helper()
        }
      helper()
    }

    private def commandLine(command: Seq[os.Shellable]): String =
      "plasmon " + command.flatMap(_.value).mkString(" ")

    /** Failures come back as a bare exit code, so name the command that produced it - what went
      * wrong is in the server output the test log already carries.
      */
    private def failing[T](command: Seq[os.Shellable])(f: => T): T =
      try f
      catch {
        case e: os.SubprocessException =>
          throw new Exception(
            s"${commandLine(command)} failed (exit code ${e.result.exitCode})",
            e
          )
      }

    private def run(command: os.Shellable*): Unit =
      failing(command)(TestUtil.runServerCommand(workspace, errOpt)(command*))

    private def output(command: os.Shellable*): String =
      failing(command)(TestUtil.serverCommandOutput(workspace, errOpt)(command*))

    private def json[T](cls: Class[T])(command: os.Shellable*): T = {
      val out = output(command*)
      if (out.trim.isEmpty)
        sys.error(s"No JSON output from ${commandLine(command)}")
      new Gson().fromJson(out, cls)
    }

    private def position(pos: l.Position): Seq[os.Shellable] = Seq[os.Shellable](
      "--line",
      pos.getLine.toString,
      "--col",
      pos.getCharacter.toString
    )

    def loadBuildTool(discoverId: String, toolId: String, currentFile: os.Path): Unit =
      run("build-tool", "load", "--discover-id", discoverId, "--id", toolId, currentFile)

    def loadAllModules(toplevelCacheOnly: Boolean): Unit =
      run("module", "load-all", s"--toplevel-cache-only=$toplevelCacheOnly")

    def loadModuleOf(currentFile: os.Path): Unit =
      run("module", "load", currentFile)

    /** `module load`, returning what it said about the modules it loaded or found loaded. */
    def loadModuleOfOutput(currentFile: os.Path): String = {
      val command = Seq[os.Shellable]("module", "load", currentFile)
      failing(command)(TestUtil.serverCommandOutputs(workspace, errOpt)(command*))._2
    }

    /** `module list`, as printed for humans. */
    def listModulesOfText(currentFile: os.Path): String =
      output("module", "list", currentFile)

    /** `module list --json`, one JSON object per module the file belongs to. */
    def listModulesOf(currentFile: os.Path): Seq[com.google.gson.JsonObject] =
      json(classOf[com.google.gson.JsonArray])("module", "list", "--json", currentFile)
        .asScala
        .map(_.getAsJsonObject)
        .toVector

    // Matches what plasmon/compile does: it reports a failed build, it doesn't raise it
    def compile(currentFile: os.Path): Unit =
      run("compile", "--fail-on-error=false", currentFile)

    def index(): Unit =
      run("index")

    // The server reads the editor's copy off a file rather than being handed it as an argument,
    // which is also how a terminal would pass an unsaved draft around
    private def withContentFile[T](path: os.Path, content: String)(f: os.Path => T): T = {
      val contentFile = os.temp(content, suffix = "-" + path.last)
      try f(contentFile)
      finally os.remove(contentFile)
    }

    def didOpen(
      path: os.Path,
      version: Int,
      content: String,
      expectedEdits: Int,
      timeout: FiniteDuration
    ): Seq[l.WorkspaceEdit] = {
      val edits = withContentFile(path, content) { contentFile =>
        json(classOf[Array[l.WorkspaceEdit]])(
          "lsp",
          "did-open",
          "--json",
          "--content-file",
          contentFile,
          "--version",
          version.toString,
          path
        ).toSeq
      }
      if (edits.length < expectedEdits)
        sys.error(
          s"Expected $expectedEdits workspace edit(s) after opening $path, got ${edits.length}"
        )
      edits
    }

    def didChange(path: os.Path, version: Int, content: String): Unit =
      withContentFile(path, content) { contentFile =>
        run("lsp", "did-change", "--content-file", contentFile, path)
      }

    def hover(path: os.Path, pos: l.Position): l.Hover =
      json(classOf[l.Hover])(Seq[os.Shellable]("lsp", "hover", "--json") ++ position(pos) :+ path*)

    def definition(path: os.Path, pos: l.Position): Seq[l.Location] =
      json(classOf[Array[l.Location]])(
        Seq[os.Shellable]("lsp", "definition", "--json") ++ position(pos) :+ path*
      ).toSeq

    /** `lsp definition` without `--json`: its plain text output, what a user reads. */
    def definitionText(path: os.Path, pos: l.Position): String =
      output(Seq[os.Shellable]("lsp", "definition") ++ position(pos) :+ path*)

    /** `lsp hover` on a file passed as-is, rather than as a path - like a URI with `--uri`, or a
      * `…/foo.jar!path/in/archive` path.
      */
    def hoverRaw(fileArgs: Seq[String], pos: l.Position): l.Hover =
      json(classOf[l.Hover])(
        Seq[os.Shellable]("lsp", "hover", "--json") ++ position(pos) :+ (fileArgs: os.Shellable)*
      )

    /** `lsp definition --archive-uris`: definitions in dependencies point inside their archive
      * (`file:///…/foo-sources.jar!path/in/archive`) rather than at their extracted copy.
      */
    def definitionArchiveUris(path: os.Path, pos: l.Position): Seq[l.Location] =
      json(classOf[Array[l.Location]])(
        Seq[os.Shellable]("lsp", "definition", "--json", "--archive-uris") ++ position(pos) :+ path*
      ).toSeq

    /** `lsp hover --auto`: loads a build tool and a module for the file first, if it has none.
      *
      * No counterpart on [[ServerDriver]] - there is nothing over LSP that corresponds to it, an
      * editor having loaded both long before it asks for a hover.
      */
    def hoverAuto(path: os.Path, pos: l.Position): l.Hover =
      json(classOf[l.Hover])(
        Seq[os.Shellable]("lsp", "hover", "--json", "--auto") ++ position(pos) :+ path*
      )

    /** `lsp definition --auto`, the counterpart of [[hoverAuto]]. */
    def definitionAuto(path: os.Path, pos: l.Position): Seq[l.Location] =
      json(classOf[Array[l.Location]])(
        Seq[os.Shellable]("lsp", "definition", "--json", "--auto") ++ position(pos) :+ path*
      ).toSeq

    def completion(path: os.Path, pos: l.Position): l.CompletionList =
      json(classOf[l.CompletionList])(
        Seq[os.Shellable]("lsp", "completion", "--json") ++ position(pos) :+ path*
      )

    def signatureHelp(path: os.Path, pos: l.Position): l.SignatureHelp =
      json(classOf[l.SignatureHelp])(
        Seq[os.Shellable]("lsp", "signature-help", "--json") ++ position(pos) :+ path*
      )

    def codeLens(path: os.Path): Seq[l.CodeLens] =
      json(classOf[Array[l.CodeLens]])("lsp", "code-lens", "--json", path).toSeq

    def documentHighlight(path: os.Path, pos: l.Position): Seq[l.DocumentHighlight] =
      json(classOf[Array[l.DocumentHighlight]])(
        Seq[os.Shellable]("lsp", "document-highlight", "--json") ++ position(pos) :+ path*
      ).toSeq

    def typeDefinition(path: os.Path, pos: l.Position): Seq[l.Location] =
      json(classOf[Array[l.Location]])(
        Seq[os.Shellable]("lsp", "type-definition", "--json") ++ position(pos) :+ path*
      ).toSeq

    def selectionRange(path: os.Path, pos: l.Position): Seq[l.SelectionRange] =
      json(classOf[Array[l.SelectionRange]])(
        Seq[os.Shellable]("lsp", "selection-range", "--json") ++ position(pos) :+ path*
      ).toSeq

    def codeActions(
      path: os.Path,
      range: l.Range,
      diagnostics: Seq[l.Diagnostic],
      only: Seq[String]
    ): Seq[l.CodeAction] = {
      val command = Seq[os.Shellable]("lsp", "code-action", "--json") ++
        position(range.getStart) ++
        Seq[os.Shellable](
          "--end-line",
          range.getEnd.getLine.toString,
          "--end-col",
          range.getEnd.getCharacter.toString
        ) ++
        only.flatMap(kind => Seq[os.Shellable]("--only", kind)) :+
        (path: os.Shellable)
      json(classOf[Array[l.CodeAction]])(command*).toSeq
    }

    def prepareRename(path: os.Path, pos: l.Position): Option[l.Range] =
      Option(
        json(classOf[l.Range])(
          Seq[os.Shellable]("lsp", "prepare-rename", "--json") ++ position(pos) :+ path*
        )
      )

    // The command applies the edit itself
    def rename(path: os.Path, pos: l.Position, newName: String): Either[String, l.WorkspaceEdit] = {
      val command = Seq[os.Shellable]("lsp", "rename", "--json", "--new-name", newName) ++
        position(pos) :+ (path: os.Shellable)
      try Right(new Gson().fromJson(output(command*), classOf[l.WorkspaceEdit]))
      catch {
        case e: Exception if e.getCause.isInstanceOf[os.SubprocessException] =>
          Left(e.getMessage)
      }
    }

    def inlayHints(path: os.Path): Seq[l.InlayHint] =
      json(classOf[Array[l.InlayHint]])("lsp", "inlay-hints", "--json", path).toSeq

    def semanticTokens(path: os.Path): l.SemanticTokens =
      new Gson().fromJson(
        output("lsp", "semantic-tokens", "--json", path),
        classOf[l.SemanticTokens]
      )

    def awaitDiagnostics(path: os.Path, timeout: FiniteDuration): l.PublishDiagnosticsParams = {
      val deadline = System.currentTimeMillis() + timeout.toMillis
      def attempt(): Option[l.PublishDiagnosticsParams] = {
        // --adjust=false: the raw diagnostics the build reported, which is what gets published
        val out = output("diagnostics", "--json", "--adjust=false", path)
        Option(new Gson().fromJson(out, classOf[Array[l.Diagnostic]]))
          .filter(_.nonEmpty)
          .map { diagnostics =>
            new l.PublishDiagnosticsParams(
              path.toNIO.toUri.toASCIIString,
              diagnostics.toList.asJava
            )
          }
      }
      def helper(): l.PublishDiagnosticsParams =
        attempt() match {
          case Some(params) => params
          case None =>
            if (System.currentTimeMillis() >= deadline)
              sys.error(s"No diagnostics reported for $path after $timeout")
            Thread.sleep(500L)
            helper()
        }
      helper()
    }
  }
}
