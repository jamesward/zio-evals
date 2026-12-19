package com.jamesward.zio_evals.inspector

import java.nio.charset.StandardCharsets
import java.nio.file.{ Files, Path as FilePath }
import scala.jdk.CollectionConverters.*
import scala.util.{ Try, Using }
import zio.*
import zio.http.*
import zio.http.template2.*
import zio.schema.Schema
import zio.schema.codec.JsonCodec
import com.jamesward.zio_evals.TrajectoryFiles
import com.jamesward.zio_evals.atif.AtifJson
import com.jamesward.tailwind4s.tw

// A local web app for exploring ATIF trajectories: each file's trajectories
// (prompt, outcome, time, tokens, calls), and every step, tool call and result
// in order, filterable, with a timeline, how long each took, the tokens it used,
// and its whole ATIF.
//
// Only on the loopback address, with no authentication: trajectories hold
// prompts, tool data and model output. It serves only the `.json` and `.jsonl`
// files (ATIF v2's `.atif.jsonl`) under the paths it's given:
//
//   runMain com.jamesward.zio_evals.inspector.TrajectoryInspector [--port 8078] [file-or-directory …]
//
// With no paths: `target/trajectories` (where `TrajectoryFiles` writes). The
// pages list every such file under the paths, flat, each named relative to
// the path it's under (`20261208-084949/arm/model/sample-1.atif.jsonl`).
// Its script (`inspector-js`, Scala.js) and stylesheet (Tailwind, compiled by
// tailwind4s for the classes of the pages and the script) are built with
// zio-evals and served from the classpath.
object TrajectoryInspector extends ZIOAppDefault:

  val DefaultPort = 8078

  // How deep under a directory the inspector looks (`<arm>/<model>/sample-1.atif.jsonl` is 3).
  private val Depth = 5

  // A file the inspector serves: its name on the pages (relative to the path it's under), and where it is.
  final case class Listed(name: String, file: FilePath)

  // The `.json` and `.jsonl` files under `roots`, newest first; a file of the roots is named by its file name.
  def files(roots: List[FilePath]): Task[List[Listed]] =
    ZIO.attemptBlocking:
      roots.map(_.toAbsolutePath.normalize).flatMap: root =>
        if Files.isRegularFile(root) then List(Listed(root.getFileName.toString, root))
        else under(root, Depth).map(f => Listed(root.relativize(f).toString, f))
      .distinctBy(_.file).sortBy(l => -Files.getLastModifiedTime(l.file).toMillis)

  // A directory it can't read is skipped, not a failure: it's one of many.
  private def under(dir: FilePath, depth: Int): List[FilePath] =
    val listed = Try(Using.resource(Files.list(dir))(_.iterator.asScala.toList)).getOrElse(Nil)
    listed.flatMap: p =>
      if Files.isDirectory(p) then (if depth > 1 then under(p, depth - 1) else Nil)
      else if served(p.getFileName.toString) && Files.isRegularFile(p) then List(p)
      else Nil

  private def served(name: String): Boolean = name.endsWith(".json") || name.endsWith(".jsonl")

  // The indexed files, each kept until it changes (its size or last change).
  final case class Cache(entries: Ref[Map[FilePath, ((Long, Long), TrajectoryIndex.Index)]]):
    def index(file: FilePath): Task[TrajectoryIndex.Index] =
      for
        stamp <- ZIO.attemptBlocking((Files.size(file), Files.getLastModifiedTime(file).toMillis))
        kept  <- entries.get.map(_.get(file).collect { case (s, index) if s == stamp => index })
        index <- kept.fold(
                   ZIO.attemptBlocking(TrajectoryIndex.of(Files.readString(file, StandardCharsets.UTF_8)))
                     .tap(index => entries.update(_.updated(file, (stamp, index))))
                 )(ZIO.succeed(_))
      yield index

  object Cache:
    val make: UIO[Cache] = Ref.make(Map.empty[FilePath, ((Long, Long), TrajectoryIndex.Index)]).map(Cache(_))

  private val Favicon =
    "data:image/svg+xml," + java.net.URLEncoder.encode(
      "<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 16 16'><rect width='16' height='16' rx='3' fill='#0e7490'/></svg>",
      StandardCharsets.UTF_8).replace("+", "%20")

  private def page(heading: String, contents: Modifier*): Dom =
    html(
      lang := "en",
      head(
        meta(charset := "UTF-8"),
        meta(name := "viewport", content := "width=device-width, initial-scale=1"),
        title(s"$heading · trajectories"),
        link(rel := "stylesheet", href := "/static/inspector.css"),
        // its icon, inline: a browser asks for /favicon.ico otherwise, which it doesn't serve
        link(rel := "icon", href := Favicon),
      ),
      body(
        `class` := tw"bg-slate-950 text-slate-200 text-sm antialiased",
        header(
          `class` := tw"sticky top-0 z-10 border-b border-slate-800 bg-slate-950/95 px-4 py-2 flex items-center gap-4",
          a(href := "/", `class` := tw"font-bold text-cyan-300", "trajectories"),
          span(`class` := tw"truncate text-slate-400", heading),
        ),
        zio.http.template2.main(`class` := tw"px-4 py-3", contents),
      ),
    )

  private def size(bytes: Long): String =
    if bytes < 1024 then s"$bytes B" else if bytes < 1024 * 1024 then f"${bytes / 1024.0}%.0f KB" else f"${bytes / 1048576.0}%.1f MB"

  private def viewHref(name: String): String =
    s"/view?file=${java.net.URLEncoder.encode(name, StandardCharsets.UTF_8)}"

  def filesPage(files: List[Listed]): Dom =
    page("files",
      if files.isEmpty then p(`class` := tw"text-slate-400", "No .json or .jsonl files under the inspector's paths.")
      else
        table(
          `class` := tw"w-full",
          thead(tr(`class` := tw"text-left text-slate-400", th("file"), th("size"), th("changed"))),
          tbody(files.map: listed =>
            val Listed(name, f) = listed
            tr(
              `class` := tw"border-t border-slate-800 hover:bg-slate-900",
              td(`class` := tw"py-1", a(href := viewHref(name), `class` := tw"text-cyan-300 hover:underline", name)),
              td(size(Files.size(f))),
              td(`class` := tw"text-slate-400", changed(Files.getLastModifiedTime(f).toInstant)),
            )),
        ),
      script(src := "/static/inspector.js", defer),
    )

  // A time in UTC, which the page's script shows in the browser's time zone.
  private[inspector] def changed(at: java.time.Instant): Dom =
    val utc = at.truncatedTo(java.time.temporal.ChronoUnit.SECONDS)
    time(Dom.attr("datetime", utc.toString), utc.toString.replace('T', ' ').replace("Z", " UTC"))

  def filePage(name: String): Dom =
    page(name,
      div(id := "app", data("file") := name, `class` := tw"space-y-4", p(`class` := tw"text-slate-400", "Reading the file…")),
      script(src := "/static/inspector.js", defer),
    )

  // Empty lists are written (the page reads `trajectories.length`); absent values are left out.
  private val apiJson = JsonCodec.Configuration(
    explicitEmptyCollections = JsonCodec.ExplicitConfig(encoding = true, decoding = false),
    explicitNulls = JsonCodec.ExplicitConfig(encoding = false, decoding = false),
  )

  private def json[A](a: A)(using schema: Schema[A]): Response =
    Response(
      body = Body.fromString(JsonCodec.jsonEncoder(apiJson)(schema).encodeJson(a, None).toString),
      headers = Headers(Header.ContentType(MediaType.application.json)),
    )

  def routes(roots: List[FilePath], cache: Cache): Routes[Any, Nothing] =
    // only the files under the inspector's paths are served
    def allowed(request: Request): IO[Response, Listed] =
      for
        name <- ZIO.fromOption(request.queryParam("file")).orElseFail(Response.badRequest("file is required"))
        all  <- files(roots).orElseFail(Response.internalServerError)
        file <- ZIO.fromOption(all.find(_.name == name)).orElseFail(Response.notFound(s"$name isn't one of the inspector's files"))
      yield file
    def failed(e: Throwable) = Response.internalServerError(Option(e.getMessage).getOrElse(e.getClass.getName))
    val assets: Routes[Any, Nothing] =
      // asked for again each time (no-cache): a browser would otherwise keep running an old build's script
      Routes.serveResources(Path.empty / "static", "zio-evals-inspector") @@ Middleware.addHeader(Header.CacheControl.NoCache)
    val app = Routes(
      Method.GET / Root -> handler(files(roots).mapBoth(failed, fs => Response.html(filesPage(fs)))),
      Method.GET / "view" -> handler((request: Request) => allowed(request).map(l => Response.html(filePage(l.name)))),
      Method.GET / "api" / "file" -> handler((request: Request) =>
        allowed(request).flatMap(l => cache.index(l.file).mapBoth(failed, i => json(i.summary)))),
      Method.GET / "api" / "entry" -> handler((request: Request) =>
        for
          file   <- allowed(request)
          i      <- ZIO.fromOption(request.queryParam("i").flatMap(_.toIntOption)).orElseFail(Response.badRequest("i is required"))
          index  <- cache.index(file.file).mapError(failed)
          detail <- ZIO.fromOption(index.details.lift(i)).orElseFail(Response.notFound(s"no entry $i"))
        yield json(detail)),
    )
    // the handlers fail with their response (a 400 or a 404): that response is what's sent
    (app ++ assets).handleError(identity)

  def run =
    for
      args   <- getArgs.map(_.toList)
      options = args.sliding(2).collect { case List(k, v) if k.startsWith("--") => k -> v }.toMap
      port    = options.get("--port").flatMap(_.toIntOption).getOrElse(DefaultPort)
      named   = args.zipWithIndex.filterNot((a, i) => a.startsWith("--") || (i > 0 && args(i - 1).startsWith("--"))).map(_._1)
      roots   = if named.isEmpty then List(TrajectoryFiles.DefaultDir) else named.map(FilePath.of(_))
      cache  <- Cache.make
      _      <- ZIO.logInfo(s"trajectory inspector on http://127.0.0.1:$port (no authentication: loopback only), files under ${roots.mkString(", ")}")
      _      <- Server.serve(routes(roots, cache)).provide(Server.defaultWith(_.binding("127.0.0.1", port)))
    yield ()
