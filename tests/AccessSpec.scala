import java.nio.file.{Files, Path}
import palawijohub.backend.*
import palawijohub.domain.*
import munit.FunSuite
import upickle.default.write

/** Uji hak akses (artikel 4.9 tingkat 3): tanpa sesi ditolak, pengguna tidak
  * dapat memanggil endpoint admin, tidak ada kebocoran HPP/lot/laba, dan
  * pengguna hanya melihat/membatalkan pesanannya sendiri.
  */
class AccessSpec extends FunSuite:

  private var berkas: Option[Path] = None
  private var repoOpt: Option[Repository] = None
  private var serviceOpt: Option[Service] = None

  override def beforeEach(context: BeforeEach): Unit =
    val path = Files.createTempFile("palawijohub-akses-", ".db")
    Files.delete(path)
    berkas = Some(path)
    val repo = Repository("jdbc:sqlite:" + path.toString)
    repo.inisialisasi() match
      case Right(_) => ()
      case Left(g)  => fail("Inisialisasi gagal: " + g.pesan)
    repoOpt = Some(repo)
    serviceOpt = Some(Service(repo))

  override def afterEach(context: AfterEach): Unit =
    repoOpt = None
    serviceOpt = None
    berkas.foreach(p => Files.deleteIfExists(p))
    berkas = None

  private def repo: Repository = repoOpt.getOrElse(fail("harus ada"))
  private def service: Service = serviceOpt.getOrElse(fail("harus ada"))

  private def toko: Pengguna = repo.penggunaDariEmail("toko@palawijohub.id").getOrElse(fail("harus ada"))._1
  private def admin: Pengguna = repo.penggunaDariEmail("admin@palawijohub.id").getOrElse(fail("harus ada"))._1

  test("Tanpa sesi (None) seluruh endpoint ditolak 401"):
    assertEquals(service.katalog(None).swap.map(_.getClass.getSimpleName), Right("TakOtorisasi"))
    assertEquals(service.pesananSaya(None).swap.map(_.getClass.getSimpleName), Right("TakOtorisasi"))
    assertEquals(
      service.checkout(None, Api.CheckoutRequest(List(Api.ItemPermintaan("PAW-01", 10.0)), "ask")).swap.map(_.getClass.getSimpleName),
      Right("TakOtorisasi")
    )
    assertEquals(service.batalkan(None, "PSN-001").swap.map(_.getClass.getSimpleName), Right("TakOtorisasi"))
    assertEquals(service.adminState(None).swap.map(_.getClass.getSimpleName), Right("TakOtorisasi"))
    assertEquals(service.kekurangan(None).swap.map(_.getClass.getSimpleName), Right("TakOtorisasi"))
    assertEquals(
      service.catatPengadaan(None, Api.PengadaanRequest("PAW-01", 10.0, 1000.0, "x")).swap.map(_.getClass.getSimpleName),
      Right("TakOtorisasi")
    )
    assertEquals(service.reset(None).swap.map(_.getClass.getSimpleName), Right("TakOtorisasi"))

  test("Pengguna tidak dapat memanggil endpoint admin (403)"):
    assertEquals(service.adminState(Some(toko)).swap.map(_.getClass.getSimpleName), Right("Dilarang"))
    assertEquals(service.kekurangan(Some(toko)).swap.map(_.getClass.getSimpleName), Right("Dilarang"))
    assertEquals(
      service.catatPengadaan(Some(toko), Api.PengadaanRequest("PAW-01", 10.0, 1000.0, "x")).swap.map(_.getClass.getSimpleName),
      Right("Dilarang")
    )
    assertEquals(
      service.perbaruiKomoditas(Some(toko), "PAW-01", Api.KomoditasRequest(16000.0, 150.0)).swap.map(_.getClass.getSimpleName),
      Right("Dilarang")
    )
    assertEquals(service.prosesPesanan(Some(toko), "PSN-001").swap.map(_.getClass.getSimpleName), Right("Dilarang"))
    assertEquals(
      service.ubahStatus(Some(toko), "PSN-001", StatusPesanan.Dikemas).swap.map(_.getClass.getSimpleName),
      Right("Dilarang")
    )
    assertEquals(service.reset(Some(toko)).swap.map(_.getClass.getSimpleName), Right("Dilarang"))

  test("Admin tidak dapat checkout maupun pesananSaya (Tabel 1)"):
    assertEquals(service.pesananSaya(Some(admin)).swap.map(_.getClass.getSimpleName), Right("Dilarang"))
    assertEquals(
      service.checkout(Some(admin), Api.CheckoutRequest(List(Api.ItemPermintaan("PAW-01", 10.0)), "ask")).swap.map(_.getClass.getSimpleName),
      Right("Dilarang")
    )
    assert(service.katalog(Some(admin)).isRight) // admin boleh melihat katalog

  test("Tampilan pengguna tidak memuat HPP, lot, maupun laba"):
    val katalog = service.katalog(Some(toko)).getOrElse(fail("harus ada"))
    val jsonKatalog = write(katalog).toLowerCase
    assert(!jsonKatalog.contains("hpp"))
    assert(!jsonKatalog.contains("laba"))
    assert(!jsonKatalog.contains("lot"))

    service.checkout(Some(toko), Api.CheckoutRequest(List(Api.ItemPermintaan("PAW-01", 60.0)), "ask")) match
      case Right(response) =>
        val jsonPesanan = write(response.pesanan).toLowerCase
        assert(!jsonPesanan.contains("hpp"))
        assert(!jsonPesanan.contains("laba"))
        assert(!jsonPesanan.contains("biayakemasan"))
        assert(!jsonPesanan.contains("kemasan"))
        assert(!jsonPesanan.contains("lotid"))
        assert(!jsonPesanan.contains("userid"))
      case Left(g) => fail(s"Checkout gagal: $g")

    val daftar = service.pesananSaya(Some(toko)).getOrElse(fail("harus ada"))
    val jsonDaftar = write(daftar).toLowerCase
    assert(!jsonDaftar.contains("hpp"))
    assert(!jsonDaftar.contains("laba"))

  test("Pengguna hanya melihat dan membatalkan pesanannya sendiri"):
    val lain = repo.buatPengguna("lain@x.id", "Toko Lain", Auth.hashSandi("sandi123")).getOrElse(fail("harus ada"))
    service.checkout(Some(toko), Api.CheckoutRequest(List(Api.ItemPermintaan("PAW-03", 50.0)), "wait")) match
      case Right(_) => ()
      case Left(g)  => fail(s"Checkout gagal: $g")
    service.checkout(Some(lain), Api.CheckoutRequest(List(Api.ItemPermintaan("PAW-01", 300.0)), "wait")) match
      case Right(_) => ()
      case Left(g)  => fail(s"Checkout gagal: $g")

    val milikToko = service.pesananSaya(Some(toko)).getOrElse(fail("harus ada"))
    assertEquals(milikToko.size, 1)
    assert(!write(milikToko).contains("Beras Premium"))

    // Toko Lain tidak dapat membatalkan pesanan milik Toko.
    val idToko = milikToko.head.id
    assertEquals(service.batalkan(Some(lain), idToko).swap.map(_.getClass.getSimpleName), Right("Dilarang"))
    // Pemilik dapat membatalkan pesanannya sendiri.
    assert(service.batalkan(Some(toko), idToko).isRight)
    // Admin dapat membatalkan pesanan siapa pun.
    val idLain = service.pesananSaya(Some(lain)).getOrElse(fail("harus ada")).head.id
    assert(service.batalkan(Some(admin), idLain).isRight)

  test("Registrasi memvalidasi data dan menolak email duplikat"):
    service.daftar(Api.DaftarRequest("Toko Baru", "baru@x.id", "sandi123")) match
      case Right(info) => assertEquals(info.pengguna.peran, Peran.Pengguna)
      case Left(g)     => fail(s"Daftar gagal: $g")
    assertEquals(service.daftar(Api.DaftarRequest("Duplikat", "baru@x.id", "sandi123")).swap.map(_.getClass.getSimpleName), Right("Konflik"))
    assertEquals(service.daftar(Api.DaftarRequest("T", "email-tak-valid", "sandi123")).swap.map(_.getClass.getSimpleName), Right("Validasi"))
    assertEquals(service.daftar(Api.DaftarRequest("Toko Pendek", "pendek@x.id", "123")).swap.map(_.getClass.getSimpleName), Right("Validasi"))

  test("Login menolak sandi salah dan menerima sandi benar"):
    assertEquals(
      service.masuk(Api.MasukRequest("toko@palawijohub.id", "salah123")).swap.map(_.getClass.getSimpleName),
      Right("Validasi")
    )
    service.masuk(Api.MasukRequest("toko@palawijohub.id", "toko123")) match
      case Right(info) => assertEquals(info.pengguna.id, toko.id)
      case Left(g)     => fail(s"Masuk gagal: $g")

  test("Sesi: token berfungsi lalu tidak setelah keluar"):
    val token = repo.buatSesi(toko.id)
    assertEquals(repo.penggunaDariToken(token), Some(toko))
    assert(service.keluar(token).isRight)
    assertEquals(repo.penggunaDariToken(token), None)

  test("Reset hanya admin dan tidak menghapus akun"):
    assertEquals(service.reset(Some(toko)).swap.map(_.getClass.getSimpleName), Right("Dilarang"))
    assert(service.reset(Some(admin)).isRight)
    assert(repo.penggunaDariEmail("toko@palawijohub.id").isDefined)
