package palawijohub.frontend

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js
import scala.scalajs.js.Thenable.Implicits._
import scala.util.{Failure, Success}
import org.scalajs.dom
import upickle.default.{read, write, Writer}
import palawijohub.domain.*
import palawijohub.ui.*

/** Adaptor peramban: satu-satunya tempat yang menyentuh DOM, fetch, dan hash.
  * Semua keputusan tampilan tetap diambil oleh `State.perbarui` dan
  * `Renderer.render` yang murni.
  */
object Main:

  private val app = dom.document.getElementById("app").asInstanceOf[dom.html.Element]
  private val ruteAwal = Rute.dariHash(dom.window.location.hash)
  private var model = Model(halaman = ruteAwal.halaman, komoditasDipilih = ruteAwal.komoditasId)
  private var pesanTerakhir: Option[String] = None

  def main(args: Array[String]): Unit =
    app.addEventListener("click", (ev: dom.MouseEvent) => klik(ev))
    app.addEventListener("input", (ev: dom.Event) => ketik(ev))
    app.addEventListener("change", (ev: dom.Event) => ubah(ev))
    app.addEventListener("keydown", (ev: dom.KeyboardEvent) => kirimEnter(ev))
    dom.window.addEventListener("hashchange", _ =>
      kirim(Aksi.BukaRute(Rute.dariHash(dom.window.location.hash)))
    )
    kirim(Aksi.Muat)

  // ---------------------------------------------------------------------------
  // Transisi dan efek
  // ---------------------------------------------------------------------------

  private def kirim(aksi: Aksi): Unit =
    val (baru, efek) = State.perbarui(aksi, model)
    model = baru
    render()
    jalankan(efek)

  private def jalankan(efek: Efek): Unit = efek match
    case Efek.TidakAda => ()
    case Efek.MuatSesi => muatSesi()
    case Efek.MuatData => muatData()
    case Efek.KirimDaftar(request) =>
      kirimJson(Aksi.SesiDimuat, dom.HttpMethod.POST, "/api/register", request)(read[Api.SesiInfo](_))
    case Efek.KirimMasuk(request) =>
      kirimJson(Aksi.SesiDimuat, dom.HttpMethod.POST, "/api/login", request)(read[Api.SesiInfo](_))
    case Efek.KirimKeluar =>
      dom
        .fetch("/api/logout", permintaan(dom.HttpMethod.POST))
        .toFuture
        .flatMap(bacaRespons)
        .onComplete {
          case Success((ok, status, _)) =>
            if ok || status == 401 then kirim(Aksi.KeluarSelesai)
            else kirim(Aksi.KeluarSelesai)
          case Failure(_) =>
            kirim(Aksi.KeluarSelesai)
        }
    case Efek.KirimCheckout(request) =>
      kirimJson(Aksi.CheckoutSelesai, dom.HttpMethod.POST, "/api/checkout", request)(read[Api.CheckoutResponse](_))
    case Efek.KirimBatalkan(pesananId) =>
      kirimPesan(dom.HttpMethod.POST, s"/api/orders/$pesananId/cancel", OperasiMutasi.Batal)
    case Efek.KirimPengadaan(request) =>
      kirimPesanBerisi(dom.HttpMethod.POST, "/api/admin/procurements", request, OperasiMutasi.Pengadaan)
    case Efek.KirimProses(pesananId) =>
      kirimPesan(dom.HttpMethod.POST, s"/api/admin/orders/$pesananId/process", OperasiMutasi.Proses)
    case Efek.KirimStatus(pesananId, status) =>
      kirimPesanBerisi(
        dom.HttpMethod.POST,
        s"/api/admin/orders/$pesananId/status",
        Api.StatusRequest(status),
        OperasiMutasi.Status
      )
    case Efek.KirimKomoditas(komoditasId, request) =>
      kirimPesanBerisi(
        dom.HttpMethod.PUT,
        s"/api/admin/commodities/$komoditasId",
        request,
        OperasiMutasi.Komoditas
      )
    case Efek.KonfirmasiReset =>
      if dom.window.confirm("Reset seluruh data bisnis ke simulasi awal? Akun dan sesi tidak berubah.") then
        kirim(Aksi.ResetData)
    case Efek.KirimReset =>
      kirimPesan(dom.HttpMethod.POST, "/api/admin/reset", OperasiMutasi.Reset)
    case Efek.AturHash(rute) =>
      if dom.window.location.hash != rute.hash then dom.window.location.hash = rute.hash

  /** Memulihkan sesi dari cookie; bila tidak ada, tetap di halaman masuk. */
  private def muatSesi(): Unit =
    dom
      .fetch("/api/session", permintaan(dom.HttpMethod.GET))
      .toFuture
      .flatMap(bacaRespons)
      .onComplete {
        case Success((true, _, teks)) =>
          try kirim(Aksi.SesiDimuat(Right(read[Api.SesiInfo](teks))))
          catch case _: Throwable => kirim(Aksi.SesiKosong)
        case _ => kirim(Aksi.SesiKosong)
      }

  /** Muat data sesuai peran: admin satu snapshot penuh; pengguna katalog dan
    * pesanannya sendiri.
    */
  private def muatData(): Unit =
    if model.isAdmin then
      dom
        .fetch("/api/admin/state", permintaan(dom.HttpMethod.GET))
        .toFuture
        .flatMap(bacaRespons)
        .onComplete {
          case Success((true, _, teks)) =>
            try kirim(Aksi.AdminDimuat(Right(read[Api.AdminSnapshot](teks))))
            catch
              case _: Throwable =>
                kirim(Aksi.AdminDimuat(Left(Api.ApiError("json", "Snapshot server tidak dapat dibaca."))))
          case Success((false, 401, _)) =>
            kirim(Aksi.SesiHabis)
          case Success((false, status, teks)) =>
            kirim(Aksi.AdminDimuat(Left(galatDari(status, teks))))
          case Failure(_) =>
            kirim(Aksi.AdminDimuat(Left(Api.ApiError("jaringan", "Server tidak dapat dihubungi."))))
        }
    else
      dom
        .fetch("/api/catalog", permintaan(dom.HttpMethod.GET))
        .toFuture
        .flatMap(bacaRespons)
        .onComplete {
          case Success((true, _, teks)) =>
            try kirim(Aksi.KatalogDimuat(Right(read[Api.Katalog](teks))))
            catch
              case _: Throwable =>
                kirim(Aksi.KatalogDimuat(Left(Api.ApiError("json", "Katalog tidak dapat dibaca."))))
          case Success((false, 401, _)) =>
            kirim(Aksi.SesiHabis)
          case Success((false, status, teks)) =>
            kirim(Aksi.KatalogDimuat(Left(galatDari(status, teks))))
          case Failure(_) =>
            kirim(Aksi.KatalogDimuat(Left(Api.ApiError("jaringan", "Server tidak dapat dihubungi."))))
        }
      dom
        .fetch("/api/my-orders", permintaan(dom.HttpMethod.GET))
        .toFuture
        .flatMap(bacaRespons)
        .onComplete {
          case Success((true, _, teks)) =>
            try kirim(Aksi.PesananDimuat(Right(read[List[Api.PesananUser]](teks))))
            catch
              case _: Throwable =>
                kirim(Aksi.PesananDimuat(Left(Api.ApiError("json", "Pesanan tidak dapat dibaca."))))
          case Success((false, 401, _)) =>
            kirim(Aksi.SesiHabis)
          case Success((false, status, teks)) =>
            kirim(Aksi.PesananDimuat(Left(galatDari(status, teks))))
          case Failure(_) =>
            kirim(Aksi.PesananDimuat(Left(Api.ApiError("jaringan", "Server tidak dapat dihubungi."))))
        }

  private def kirimJson[Req: Writer, Res](
      aksiSelesai: Either[Api.ApiError, Res] => Aksi,
      metode: dom.HttpMethod,
      url: String,
      body: Req
  )(pembaca: String => Res): Unit =
    dom
      .fetch(url, permintaan(metode, Some(write(body))))
      .toFuture
      .flatMap(bacaRespons)
      .onComplete {
        case Success((true, _, teks)) =>
          try kirim(aksiSelesai(Right(pembaca(teks))))
          catch
            case _: Throwable =>
              kirim(aksiSelesai(Left(Api.ApiError("json", "Respons server tidak dapat dibaca."))))
        case Success((false, status, teks)) =>
          if status == 401 then kirim(Aksi.SesiHabis)
          else kirim(aksiSelesai(Left(galatDari(status, teks))))
        case Failure(_) =>
          kirim(aksiSelesai(Left(Api.ApiError("jaringan", "Server tidak dapat dihubungi."))))
      }

  /** Mutasi yang balikannya cukup PesanResponse. */
  private def kirimPesan(metode: dom.HttpMethod, url: String, operasi: OperasiMutasi): Unit =
    kirimJson(
      (hasil: Either[Api.ApiError, Api.PesanResponse]) => Aksi.MutasiSelesai(operasi, hasil),
      metode,
      url,
      Api.PesanResponse("")
    )(read[Api.PesanResponse](_))

  private def kirimPesanBerisi[Req: Writer](
      metode: dom.HttpMethod,
      url: String,
      body: Req,
      operasi: OperasiMutasi
  ): Unit =
    kirimJson(
      (hasil: Either[Api.ApiError, Api.PesanResponse]) => Aksi.MutasiSelesai(operasi, hasil),
      metode,
      url,
      body
    )(read[Api.PesanResponse](_))

  private def permintaan(metode: dom.HttpMethod, body: Option[String] = None): dom.RequestInit =
    val init = new dom.RequestInit {}
    init.method = metode
    body.foreach { teks =>
      init.headers = js.Dictionary("Content-Type" -> "application/json")
      init.body = teks
    }
    init

  private def bacaRespons(response: dom.Response) =
    response.text().toFuture.map(teks => (response.ok, response.status, teks))

  private def galatDari(status: Int, teks: String): Api.ApiError =
    try read[Api.ApiError](teks)
    catch
      case _: Throwable =>
        Api.ApiError("jaringan", s"Permintaan gagal (HTTP $status).")

  // ---------------------------------------------------------------------------
  // Adaptor kejadian DOM
  // ---------------------------------------------------------------------------

  private def klik(ev: dom.MouseEvent): Unit =
    val target = ev.target.asInstanceOf[dom.Element]
    if target == null then ()
    else
      val tombol = target.closest("[data-aksi]")
      if tombol == null then ()
      else
        ev.preventDefault()
        aksiDari(tombol)

  private def aksiDari(el: dom.Element): Unit =
    val nilai = Option(el.getAttribute("data-nilai")).getOrElse("")
    Option(el.getAttribute("data-aksi")).getOrElse("") match
      case "muat"                => kirim(Aksi.Muat)
      case "tutup-pesan"         => kirim(Aksi.TutupPesan)
      case "daftar"              => kirim(Aksi.Daftar)
      case "masuk"               => kirim(Aksi.Masuk)
      case "keluar"              => kirim(Aksi.Keluar)
      case "tambah-keranjang"    =>
        val id = Option(el.getAttribute("data-id")).getOrElse("")
        // Kartu etalase mengirim jumlah tetap; halaman produk memakai draft.
        val qty = Option(el.getAttribute("data-qty")).flatMap(_.toDoubleOption)
          .getOrElse(Validasi.bacaAngka(model.draft.qtyEtalase).getOrElse(1.0))
        kirim(Aksi.TambahKeranjang(id, qty))
      case "ubah-qty-keranjang"  =>
        val id = Option(el.getAttribute("data-id")).getOrElse("")
        val delta = Option(el.getAttribute("data-delta")).flatMap(_.toDoubleOption).getOrElse(0.0)
        kirim(Aksi.UbahQtyKeranjang(id, delta))
      case "hapus-item"          => kirim(Aksi.HapusItem(Option(el.getAttribute("data-id")).getOrElse("")))
      case "kosongkan-keranjang" => kirim(Aksi.KosongkanKeranjang)
      case "kirim-checkout"      => kirim(Aksi.KirimCheckout("ask"))
      case "checkout-wait"       => kirim(Aksi.KirimCheckout("wait"))
      case "batal-checkout"      => kirim(Aksi.BatalCheckout)
      case "batalkan-pesanan"    =>
        kirim(Aksi.BatalkanPesanan(Option(el.getAttribute("data-id")).getOrElse("")))
      case "pilih-kategori"      => kirim(Aksi.UbahKategoriEtalase(nilai))
      case "reset-etalase"       => kirim(Aksi.ResetEtalase)
      case "catat-pengadaan"     => kirim(Aksi.CatatPengadaan)
      case "proses-pesanan"      =>
        kirim(Aksi.ProsesPesanan(Option(el.getAttribute("data-id")).getOrElse("")))
      case "majukan-status"      =>
        val id = Option(el.getAttribute("data-id")).getOrElse("")
        val status = nilai.toLowerCase match
          case "dikemas" => StatusPesanan.Dikemas
          case "selesai" => StatusPesanan.Selesai
          case _         => StatusPesanan.Menunggu
        kirim(Aksi.MajukanStatus(id, status))
      case "simpan-komoditas"    =>
        kirim(Aksi.SimpanKomoditas(Option(el.getAttribute("data-id")).getOrElse("")))
      case "minta-reset"         => kirim(Aksi.MintaReset)
      case "siapkan-pengadaan"   =>
        val id = Option(el.getAttribute("data-id")).getOrElse("")
        val qty = Option(el.getAttribute("data-qty")).flatMap(_.toDoubleOption).getOrElse(0.0)
        kirim(Aksi.SiapkanPengadaan(id, qty))
      case _ => ()

  private def kirimEnter(ev: dom.KeyboardEvent): Unit =
    ev.target match
      case input: dom.html.Input if ev.key == "Enter" =>
        Option(input.getAttribute("data-submit")).foreach {
          case "masuk"  => kirim(Aksi.Masuk)
          case "daftar" => kirim(Aksi.Daftar)
          case _        => ()
        }
      case _ => ()

  private def ketik(ev: dom.Event): Unit =
    ev.target match
      case input: dom.html.Input =>
        Option(input.getAttribute("data-draft"))
          .flatMap(FieldDraft.dariSlug)
          .foreach(field => kirim(Aksi.UbahDraft(field, input.value)))
      case _ => ()

  private def ubah(ev: dom.Event): Unit =
    ev.target match
      case select: dom.html.Select =>
        Option(select.getAttribute("data-draft"))
          .flatMap(FieldDraft.dariSlug)
          .foreach(field => kirim(Aksi.UbahDraft(field, select.value)))
        Option(select.getAttribute("data-filter")).foreach { filter =>
          val nilai = select.value.toLowerCase
          filter match
            case "stok" =>
              kirim(Aksi.UbahFilterStok(FilterStok.values.find(_.toString.toLowerCase == nilai).getOrElse(FilterStok.Semua)))
            case "kartu" =>
              kirim(Aksi.UbahFilterKartu(FilterKartu.values.find(_.toString.toLowerCase == nilai).getOrElse(FilterKartu.Semua)))
            case "pesanan" =>
              kirim(Aksi.UbahFilterPesanan(FilterPesanan.values.find(_.toString.toLowerCase == nilai).getOrElse(FilterPesanan.Semua)))
            case "riwayat" =>
              kirim(Aksi.UbahFilterRiwayat(FilterRiwayat.values.find(_.toString.toLowerCase == nilai).getOrElse(FilterRiwayat.Semua)))
            case _ => ()
        }
      case _ => ()

  // ---------------------------------------------------------------------------
  // Render dan pemulihan fokus
  // ---------------------------------------------------------------------------

  private def render(): Unit =
    val aktif = Option(dom.document.activeElement)
    val id = aktif.flatMap(el => Option(el.asInstanceOf[dom.Element].id)).getOrElse("")
    val pilihan = aktif match
      case Some(input: dom.html.Input) =>
        try Some((input.selectionStart, input.selectionEnd))
        catch case _: Throwable => None
      case _ => None
    val gulir = dom.window.scrollY

    try
      app.innerHTML = Renderer.render(model)
    catch case _: Throwable => ()
    // URL mengikuti state: navigasi yang ditentukan transisi tidak perlu efek terpisah.
    val hashTarget = Rute(model.halaman, model.komoditasDipilih).hash
    if dom.window.location.hash != hashTarget then
      try dom.window.location.hash = hashTarget
      catch case _: Throwable => ()
    // Sebagian lingkungan (mis. pengujian DOM) tidak mengimplementasikan
    // scrollTo; kegagalan di sini tidak boleh membatalkan efek jaringan.
    try dom.window.scrollTo(0, gulir.toInt)
    catch case _: Throwable => ()
    jadwalkanTutupPesan()

    if id.nonEmpty then
      Option(dom.document.getElementById(id)).foreach {
        case input: dom.html.Input =>
          input.focus()
          pilihan.foreach { case (awal, akhir) =>
            try input.setSelectionRange(awal, akhir)
            catch case _: Throwable => ()
          }
        case el: dom.html.Element => el.focus()
        case _                    => ()
      }

  private def jadwalkanTutupPesan(): Unit =
    val teks = model.pesan.map(_.teks)
    if teks != pesanTerakhir then
      pesanTerakhir = teks
      model.pesan.foreach { pesan =>
        if pesan.jenis != JenisPesan.Galat then
          dom.window.setTimeout(
            () => if model.pesan.contains(pesan) then kirim(Aksi.TutupPesan),
            6000
          )
      }
