package palawijohub.backend

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import upickle.default.{read, write}
import palawijohub.domain.*

/** Titik masuk Cask: routing HTTP (Tabel 3 artikel), sesi cookie, kontrol
  * akses 401/403, dan penyajian aset Scala.js. Logika bisnis didelegasikan ke
  * `Service`.
  */
object Main extends cask.MainRoutes:

  private val dbPath = sys.env.getOrElse("PALAWijoHUB_DB", "data/palawijohub.db")
  private val dbUrl =
    if dbPath == ":memory:" then "jdbc:sqlite:file:palawijohub-mem?mode=memory&cache=shared"
    else
      val path = Paths.get(dbPath).toAbsolutePath
      Option(path.getParent).foreach(parent => Files.createDirectories(parent))
      "jdbc:sqlite:" + path.toString

  private val repository = Repository(dbUrl)
  repository.inisialisasi() match
    case Left(galat) => throw new RuntimeException("Inisialisasi basis data gagal: " + galat.pesan)
    case Right(_)    => ()

  private val service = Service(repository)
  private val assets = Assets(sys.env.get("PALAWijoHUB_PUBLIC_DIR"))

  override def host: String = sys.env.getOrElse("HOST", "0.0.0.0")
  override def port: Int = sys.env.get("PORT").flatMap(_.toIntOption).getOrElse(8080)
  override def debugMode: Boolean = false

  private val cookieNama = "palawijohub_sesi"

  private val headerJson = Seq("Content-Type" -> "application/json; charset=utf-8")
  private val headerHtml = Seq(
    "Content-Type" -> "text/html; charset=utf-8",
    "Cache-Control" -> "no-cache",
    "X-Content-Type-Options" -> "nosniff",
    "Referrer-Policy" -> "same-origin",
    "Content-Security-Policy" -> "default-src 'self'; script-src 'self'; style-src 'self'; img-src 'self' data:; connect-src 'self'; base-uri 'none'; form-action 'self'"
  )

  private def json[T: upickle.default.Writer](nilai: T, status: Int = 200, headerTambahan: Seq[(String, String)] = Nil): cask.Response[String] =
    cask.Response(write(nilai), status, headerJson ++ headerTambahan)

  private def galatResponse(galat: GalatDomain): cask.Response[String] =
    val status = galat match
      case GalatDomain.TakOtorisasi(_)   => 401
      case GalatDomain.Dilarang(_)       => 403
      case GalatDomain.TidakDitemukan(_) => 404
      case GalatDomain.Validasi(_)       => 400
      case GalatDomain.Konflik(_)        => 409
      case GalatDomain.Penyimpanan(_)    => 500
    json(Api.ApiError(galat.kode, galat.pesan), status)

  private val batasBody = 1_000_000 // 1 MB cukup untuk seluruh permintaan API

  private def bacaJson[T: upickle.default.Reader](request: cask.Request): Either[Api.ApiError, T] =
    val teks = new String(request.bytes, StandardCharsets.UTF_8)
    if teks.length > batasBody then Left(Api.ApiError("json", "Body JSON terlalu besar."))
    else if teks.trim.isEmpty then Left(Api.ApiError("json", "Body JSON wajib diisi."))
    else
      try Right(read[T](teks))
      catch
        case _: Throwable =>
          Left(Api.ApiError("json", "Body JSON tidak valid atau bentuknya tidak sesuai."))

  // ---------------------------------------------------------------------------
  // Sesi cookie
  // ---------------------------------------------------------------------------

  private def tokenDari(request: cask.Request): Option[String] =
    // Nama header dapat dinormalisasi menjadi huruf kecil oleh lapisan HTTP.
    val raw = request.headers.get("Cookie")
      .orElse(request.headers.get("cookie"))
      .toSeq
      .flatten
      .mkString("; ")
    raw.split(";").map(_.trim).find(_.startsWith(cookieNama + "=")).map(_.drop(cookieNama.length + 1))

  private def sesi(request: cask.Request): Option[Pengguna] =
    tokenDari(request).flatMap(token => repository.penggunaDariToken(token))

  private def setCookie(token: String): (String, String) =
    s"Set-Cookie" -> s"$cookieNama=$token; Path=/; HttpOnly; SameSite=Lax"

  private def hapusCookie: (String, String) =
    "Set-Cookie" -> s"$cookieNama=; Path=/; HttpOnly; SameSite=Lax; Max-Age=0"

  private def denganSesi(token: String, info: Api.SesiInfo): cask.Response[String] =
    json(info, 200, Seq(setCookie(token)))

  // ---------------------------------------------------------------------------
  // Aset
  // ---------------------------------------------------------------------------

  private def aset(nama: String, mime: String): cask.Response[String] =
    assets.baca(nama) match
      case Some(isi) =>
        cask.Response(isi, 200, Seq("Content-Type" -> mime, "Cache-Control" -> "no-cache"))
      case None =>
        cask.Response(
          s"Aset $nama belum dibangun. Jalankan scripts/build.sh.",
          404,
          Seq("Content-Type" -> "text/plain; charset=utf-8")
        )

  @cask.get("/")
  def index(): cask.Response[String] =
    assets.baca("index.html") match
      case Some(html) => cask.Response(html, 200, headerHtml)
      case None =>
        cask.Response("index.html tidak ditemukan. Jalankan scripts/build.sh.", 500, Seq("Content-Type" -> "text/plain; charset=utf-8"))

  @cask.get("/app.js")
  def appJs(): cask.Response[String] = aset("app.js", "text/javascript; charset=utf-8")

  @cask.get("/app.css")
  def appCss(): cask.Response[String] = aset("app.css", "text/css; charset=utf-8")

  @cask.get("/favicon.svg")
  def favicon(): cask.Response[String] = aset("favicon.svg", "image/svg+xml")

  // ---------------------------------------------------------------------------
  // API (Tabel 3)
  // ---------------------------------------------------------------------------

  @cask.get("/api/health")
  def health(): cask.Response[String] =
    repository.snapshot() match
      case Right(_) => json(Api.HealthResponse("ok", Database.hariIni))
      case Left(galat) => galatResponse(galat)

  @cask.post("/api/register")
  def daftar(request: cask.Request): cask.Response[String] =
    bacaJson[Api.DaftarRequest](request) match
      case Left(galat) => json(galat, 400)
      case Right(body) =>
        service.daftar(body) match
          case Right(info) => denganSesi(repository.buatSesi(info.pengguna.id), info)
          case Left(galat) => galatResponse(galat)

  @cask.post("/api/login")
  def masuk(request: cask.Request): cask.Response[String] =
    bacaJson[Api.MasukRequest](request) match
      case Left(galat) => json(galat, 400)
      case Right(body) =>
        service.masuk(body) match
          case Right(info) => denganSesi(repository.buatSesi(info.pengguna.id), info)
          case Left(galat) => galatResponse(galat)

  @cask.post("/api/logout")
  def keluar(request: cask.Request): cask.Response[String] =
    tokenDari(request).foreach(token => service.keluar(token))
    json(Api.PesanResponse("Anda telah keluar."), 200, Seq(hapusCookie))

  /** Dipakai frontend saat halaman dimuat ulang agar sesi lama tetap aktif. */
  @cask.get("/api/session")
  def sesiAktif(request: cask.Request): cask.Response[String] =
    sesi(request) match
      case Some(pengguna) => json(Api.SesiInfo(pengguna, Database.hariIni))
      case None => json(Api.ApiError("tak_terotorisasi", "Anda harus masuk terlebih dahulu."), 401)

  @cask.get("/api/catalog")
  def katalog(request: cask.Request): cask.Response[String] =
    service.katalog(sesi(request)) match
      case Right(hasil) => json(hasil)
      case Left(galat)  => galatResponse(galat)

  @cask.post("/api/checkout")
  def checkout(request: cask.Request): cask.Response[String] =
    bacaJson[Api.CheckoutRequest](request) match
      case Left(galat) => json(galat, 400)
      case Right(body) =>
        service.checkout(sesi(request), body) match
          case Right(hasil) => json(hasil)
          case Left(galat)  => galatResponse(galat)

  @cask.get("/api/my-orders")
  def pesananSaya(request: cask.Request): cask.Response[String] =
    service.pesananSaya(sesi(request)) match
      case Right(hasil) => json(hasil)
      case Left(galat)  => galatResponse(galat)

  @cask.post("/api/orders/:id/cancel")
  def batalkan(id: String, request: cask.Request): cask.Response[String] =
    service.batalkan(sesi(request), id) match
      case Right(hasil) => json(hasil)
      case Left(galat)  => galatResponse(galat)

  @cask.get("/api/admin/state")
  def adminState(request: cask.Request): cask.Response[String] =
    service.adminState(sesi(request)) match
      case Right(hasil) => json(hasil)
      case Left(galat)  => galatResponse(galat)

  @cask.get("/api/admin/shortages")
  def adminKekurangan(request: cask.Request): cask.Response[String] =
    service.kekurangan(sesi(request)) match
      case Right(hasil) => json(hasil)
      case Left(galat)  => galatResponse(galat)

  @cask.post("/api/admin/procurements")
  def adminPengadaan(request: cask.Request): cask.Response[String] =
    bacaJson[Api.PengadaanRequest](request) match
      case Left(galat) => json(galat, 400)
      case Right(body) =>
        service.catatPengadaan(sesi(request), body) match
          case Right(hasil) => json(hasil)
          case Left(galat)  => galatResponse(galat)

  @cask.put("/api/admin/commodities/:id")
  def adminKomoditas(id: String, request: cask.Request): cask.Response[String] =
    bacaJson[Api.KomoditasRequest](request) match
      case Left(galat) => json(galat, 400)
      case Right(body) =>
        service.perbaruiKomoditas(sesi(request), id, body) match
          case Right(hasil) => json(hasil)
          case Left(galat)  => galatResponse(galat)

  @cask.post("/api/admin/orders/:id/process")
  def adminProses(id: String, request: cask.Request): cask.Response[String] =
    service.prosesPesanan(sesi(request), id) match
      case Right(hasil) => json(hasil)
      case Left(galat)  => galatResponse(galat)

  @cask.post("/api/admin/orders/:id/status")
  def adminStatus(id: String, request: cask.Request): cask.Response[String] =
    bacaJson[Api.StatusRequest](request) match
      case Left(galat) => json(galat, 400)
      case Right(body) =>
        service.ubahStatus(sesi(request), id, body.status) match
          case Right(hasil) => json(hasil)
          case Left(galat)  => galatResponse(galat)

  @cask.post("/api/admin/reset")
  def adminReset(request: cask.Request): cask.Response[String] =
    service.reset(sesi(request)) match
      case Right(hasil) => json(hasil)
      case Left(galat)  => galatResponse(galat)

  override def handleNotFound(request: cask.Request): cask.Response[cask.Response.Data] =
    if request.exchange.getRequestPath.startsWith("/api") then
      json(Api.ApiError("tidak_ditemukan", "Endpoint tidak ditemukan."), 404)
    else cask.Response("404 - halaman tidak ditemukan", 404, Seq("Content-Type" -> "text/plain; charset=utf-8"))

  override def handleMethodNotAllowed(request: cask.Request): cask.Response[cask.Response.Data] =
    if request.exchange.getRequestPath.startsWith("/api") then
      json(Api.ApiError("metode", "Metode HTTP tidak didukung untuk endpoint ini."), 405)
    else cask.Response("405 - metode tidak didukung", 405, Seq("Content-Type" -> "text/plain; charset=utf-8"))

  initialize()
