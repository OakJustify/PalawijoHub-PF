import java.nio.file.{Files, Path}
import palawijohub.backend.*
import palawijohub.domain.*
import munit.FunSuite

import scala.concurrent.{Await, Future, duration}
import scala.concurrent.ExecutionContext.Implicits.global

/** Uji integrasi SQLite: checkout atomik, jalur tunggu, proses admin,
  * pembatalan, reset, dan konkurensi (tidak ada stok negatif).
  */
class RepositorySpec extends FunSuite:

  private var berkas: Option[Path] = None
  private var repoOpt: Option[Repository] = None

  override def beforeEach(context: BeforeEach): Unit =
    val path = Files.createTempFile("palawijohub-repo-", ".db")
    Files.delete(path) // biarkan SQLite membuat berkas baru
    berkas = Some(path)
    val repo = Repository("jdbc:sqlite:" + path.toString)
    repo.inisialisasi() match
      case Right(_) => ()
      case Left(g)  => fail("Inisialisasi gagal: " + g.pesan)
    repoOpt = Some(repo)

  override def afterEach(context: AfterEach): Unit =
    repoOpt = None
    berkas.foreach(p => Files.deleteIfExists(p))
    berkas = None

  private def repo: Repository = repoOpt.getOrElse(fail("repository belum siap"))

  private def toko: Pengguna =
    repo.penggunaDariEmail("toko@palawijohub.id").getOrElse(fail("akun toko tidak ada"))._1

  private def snapshot: AppState = repo.snapshot().getOrElse(fail("snapshot gagal"))

  private def hppAlokasi(pesananId: String): List[Double] =
    val conn = Database.koneksi("jdbc:sqlite:" + berkas.getOrElse(fail("harus ada")).toString)
    try
      val ps = conn.prepareStatement("SELECT hpp_per_kg FROM lot_allocations WHERE order_id = ? ORDER BY lot_id")
      try
        ps.setString(1, pesananId)
        val rs = ps.executeQuery()
        val hasil = List.newBuilder[Double]
        try while rs.next() do hasil += rs.getDouble(1)
        finally rs.close()
        hasil.result()
      finally ps.close()
    finally conn.close()

  private def jumlahAlokasi(pesananId: String): Int =
    val conn = Database.koneksi("jdbc:sqlite:" + berkas.getOrElse(fail("harus ada")).toString)
    try
      val ps = conn.prepareStatement("SELECT COUNT(*) FROM lot_allocations WHERE order_id = ?")
      try
        ps.setString(1, pesananId)
        val rs = ps.executeQuery()
        try if rs.next() then rs.getInt(1) else 0
        finally rs.close()
      finally ps.close()
    finally conn.close()

  test("Seed: 7 komoditas, stok beras 250 kg, dua akun demo"):
    assertEquals(snapshot.komoditas.size, 7)
    assertEquals(InventoryLogic.stokDariLot(snapshot.lots, "PAW-01"), 250.0)
    val admin = repo.penggunaDariEmail("admin@palawijohub.id").getOrElse(fail("harus ada"))
    assertEquals(admin._1.peran, Peran.Admin)
    assert(Auth.verifikasiSandi("admin123", admin._2))
    assert(!Auth.verifikasiSandi("salah", admin._2))

  test("Sesi: buat, baca via token, lalu hapus"):
    val pengguna = toko
    val token = repo.buatSesi(pengguna.id)
    assertEquals(repo.penggunaDariToken(token), Some(pengguna))
    repo.hapusSesi(token)
    assertEquals(repo.penggunaDariToken(token), None)

  test("Checkout cukup: stok terpotong, alokasi dan mutasi tercatat, laba benar"):
    val hasil = repo.checkout(toko.id, toko.nama, List(Api.ItemPermintaan("PAW-01", 60.0)), "ask", "2026-12-16")
    hasil match
      case Right(response) =>
        assertEquals(response.status, "dibuat")
        val pesanan = response.pesanan.getOrElse(fail("pesanan kosong"))
        assertEquals(pesanan.subtotal, 900000.0)
        assertEquals(pesanan.diskon, 18000.0)
        assertEquals(InventoryLogic.stokDariLot(snapshot.lots, "PAW-01"), 190.0)
        assertEquals(jumlahAlokasi(pesanan.id), 1)
        // Jejak HPP per lot harus berisi HPP lot, bukan nol.
        assertEquals(hppAlokasi(pesanan.id), List(11800.0))
        assert(snapshot.mutasi.exists(m => m.jenis == JenisMutasi.Keluar && m.referensi == pesanan.id))
        val laba = snapshot.pesanan.head.laba
        assertEquals(laba, 169000.0)
        assert(!upickle.default.write(pesanan).contains("hpp"))
      case Left(g) => fail(s"Checkout gagal: $g")

  test("Checkout ask saat kurang: status 'kurang', tidak ada data berubah (atomik)"):
    val sebelum = snapshot
    val hasil = repo.checkout(
      toko.id,
      toko.nama,
      List(Api.ItemPermintaan("PAW-01", 60.0), Api.ItemPermintaan("PAW-03", 50.0)),
      "ask",
      "2026-12-16"
    )
    hasil match
      case Right(response) =>
        assertEquals(response.status, "kurang")
        val kekurangan = response.kekurangan
        assertEquals(kekurangan.map(_.komoditasId), List("PAW-03"))
        assertEquals(kekurangan.head.kekuranganKg, 10.0)
      case Left(g) => fail(s"Harusnya 'kurang', dapat: $g")
    val sesudah = snapshot
    assertEquals(sesudah.pesanan, sebelum.pesanan)
    assertEquals(InventoryLogic.stokDariLot(sesudah.lots, "PAW-03"), 40.0)

  test("Checkout wait saat kurang: Menunggu Pengadaan, stok utuh, HPP dan laba nol"):
    val hasil = repo.checkout(toko.id, toko.nama, List(Api.ItemPermintaan("PAW-03", 60.0)), "wait", "2026-12-16")
    hasil match
      case Right(response) =>
        assertEquals(response.status, "dibuat")
        val pesanan = response.pesanan.getOrElse(fail("harus ada"))
        assertEquals(pesanan.status, StatusPesanan.MenungguPengadaan)
        assertEquals(pesanan.diskon, 14400.0) // 2% dari 720.000, dibekukan
        assertEquals(InventoryLogic.stokDariLot(snapshot.lots, "PAW-03"), 40.0)
        val tersimpan = snapshot.pesanan.head
        assertEquals(tersimpan.laba, 0.0)
        assertEquals(tersimpan.items.head.hppPerKg, 0.0)
        assertEquals(jumlahAlokasi(pesanan.id), 0) // belum ada stok terpakai
      case Left(g) => fail(s"Checkout wait gagal: $g")

  test("Alur Tabel 5: wait 300 kg beras -> pengadaan 100 kg @12.500 -> proses -> laba 410.000"):
    val kurang = repo.checkout(toko.id, toko.nama, List(Api.ItemPermintaan("PAW-01", 300.0)), "wait", "2026-12-16")
    val id = kurang.map(_.pesanan.map(_.id)).getOrElse(None).getOrElse(fail("pesanan tidak dibuat"))
    assert(kurang.isRight)
    assertEquals(snapshot.pesanan.head.status, StatusPesanan.MenungguPengadaan)

    repo.catatPengadaan("PAW-01", 100.0, 12500.0, "Kebun Mitra", "2026-12-16") match
      case Right(hasil) => assertEquals(hasil.lotId, "LOT-008")
      case Left(g)      => fail(s"Pengadaan gagal: $g")

    repo.prosesPesanan(id, "2026-12-16") match
      case Right(pesanan) =>
        assertEquals(pesanan.status, StatusPesanan.Menunggu)
        assertEquals(pesanan.laba, 410000.0)
        assertEquals(InventoryLogic.stokDariLot(snapshot.lots, "PAW-01"), 50.0)
        assertEquals(jumlahAlokasi(id), 3) // LOT-01, LOT-02, LOT-008
        // Laba dan HPP hasil proses harus tersimpan, bukan hanya dikembalikan.
        assertEquals(snapshot.pesanan.find(_.id == id).map(_.laba), Some(410000.0))
        assert(math.abs(snapshot.pesanan.find(_.id == id).map(_.items.head.hppPerKg).getOrElse(0.0) - 3625000.0 / 300.0) < 0.01)
      case Left(g) => fail(s"Proses gagal: $g")

  test("Proses saat masih kurang ditolak tanpa perubahan"):
    val id = repo
      .checkout(toko.id, toko.nama, List(Api.ItemPermintaan("PAW-03", 50.0)), "wait", "2026-12-16")
      .map(_.pesanan.map(_.id)).getOrElse(None).getOrElse(fail("harus ada"))
    val sebelum = snapshot
    assert(repo.prosesPesanan(id, "2026-12-16").isLeft)
    assertEquals(snapshot, sebelum)

  test("ubahStatus mengikuti alur kemasan; lompatan ditolak"):
    val id = repo
      .checkout(toko.id, toko.nama, List(Api.ItemPermintaan("PAW-01", 60.0)), "ask", "2026-12-16")
      .map(_.pesanan.map(_.id)).getOrElse(None).getOrElse(fail("harus ada"))
    assert(repo.ubahStatus(id, StatusPesanan.Selesai).isLeft) // Menunggu -> Selesai
    assertEquals(repo.ubahStatus(id, StatusPesanan.Dikemas).map(_.status), Right(StatusPesanan.Dikemas))
    assertEquals(repo.ubahStatus(id, StatusPesanan.Selesai).map(_.status), Right(StatusPesanan.Selesai))
    // Pesanan MenungguPengadaan tidak boleh langsung Dikemas.
    val idTunggu = repo
      .checkout(toko.id, toko.nama, List(Api.ItemPermintaan("PAW-03", 50.0)), "wait", "2026-12-16")
      .map(_.pesanan.map(_.id)).getOrElse(None).getOrElse(fail("harus ada"))
    assert(repo.ubahStatus(idTunggu, StatusPesanan.Dikemas).isLeft)

  test("Batalkan: pemilik boleh pada Menunggu Pengadaan; stok terpotong tidak bisa; orang lain ditolak"):
    val idTunggu = repo
      .checkout(toko.id, toko.nama, List(Api.ItemPermintaan("PAW-03", 50.0)), "wait", "2026-12-16")
      .map(_.pesanan.map(_.id)).getOrElse(None).getOrElse(fail("harus ada"))
    repo.batalkan(toko, idTunggu) match
      case Right(pesanan) => assertEquals(pesanan.status, StatusPesanan.Dibatalkan)
      case Left(g)        => fail(s"Harusnya berhasil: $g")
    assert(snapshot.pesanan.exists(_.status == StatusPesanan.Dibatalkan)) // tetap tercatat

    val idTerisi = repo
      .checkout(toko.id, toko.nama, List(Api.ItemPermintaan("PAW-01", 60.0)), "ask", "2026-12-16")
      .map(_.pesanan.map(_.id)).getOrElse(None).getOrElse(fail("harus ada"))
    assert(repo.batalkan(toko, idTerisi).isLeft)

    val lain = repo.buatPengguna("lain@x.id", "Toko Lain", Auth.hashSandi("sandi123")).getOrElse(fail("harus ada"))
    assert(repo.batalkan(lain, idTunggu).isLeft)

  test("Pesanan Dibatalkan dikecualikan dari laporan"):
    val idTunggu = repo
      .checkout(toko.id, toko.nama, List(Api.ItemPermintaan("PAW-03", 50.0)), "wait", "2026-12-16")
      .map(_.pesanan.map(_.id)).getOrElse(None).getOrElse(fail("harus ada"))
    repo.batalkan(toko, idTunggu)
    val rekap = ReportLogic.rekapLaporan(snapshot)
    assertEquals(rekap.laba, 0.0)
    assertEquals(rekap.menungguPengadaan, 0)

  test("perbaruiKomoditas mengubah harga jual dan minimum; nilai tak positif ditolak"):
    repo.perbaruiKomoditas("PAW-01", 16000.0, 150.0) match
      case Right(komoditas) =>
        assertEquals(komoditas.hargaJualPerKg, 16000.0)
        assertEquals(komoditas.stokMinimumKg, 150.0)
      case Left(g) => fail(s"Harusnya berhasil: $g")
    assert(snapshot.komoditas.find(_.id == "PAW-01").map(_.hargaJualPerKg).contains(16000.0))
    assert(repo.perbaruiKomoditas("PAW-01", 0.0, 100.0).isLeft)
    assert(repo.perbaruiKomoditas("PAW-XX", 100.0, 100.0).isLeft)

  test("buatPengguna menolak email duplikat"):
    assert(repo.buatPengguna("toko@palawijohub.id", "Duplikat", Auth.hashSandi("sandi123")).isLeft)

  test("Reset mengembalikan data bisnis tetapi menyimpan akun dan sesi"):
    val token = repo.buatSesi(toko.id)
    repo.checkout(toko.id, toko.nama, List(Api.ItemPermintaan("PAW-01", 60.0)), "ask", "2026-12-16")
    repo.catatPengadaan("PAW-01", 100.0, 12500.0, "Kebun Mitra", "2026-12-16")
    repo.reset()
    assertEquals(snapshot.komoditas.size, 7)
    assertEquals(snapshot.pesanan, Nil)
    assertEquals(InventoryLogic.stokDariLot(snapshot.lots, "PAW-01"), 250.0)
    assert(repo.penggunaDariEmail("toko@palawijohub.id").isDefined)
    assertEquals(repo.penggunaDariToken(token), Some(toko))

  test("Konkurensi: dua checkout bersamaan pada stok sama tidak menghasilkan stok negatif"):
    val pengguna = toko
    val hasil = Future.sequence(
      List.fill(2)(
        Future(
          repo.checkout(pengguna.id, pengguna.nama, List(Api.ItemPermintaan("PAW-03", 30.0)), "ask", "2026-12-16")
        )
      )
    )
    val daftar = Await.result(hasil, duration.Duration(30, "s"))
    val dibuat = daftar.collect { case Right(r) if r.status == "dibuat" => r }
    val gagal = daftar.filterNot(r => r.isRight && r.toOption.exists(_.status == "dibuat"))
    assertEquals(dibuat.size, 1)
    assertEquals(gagal.size, 1)
    assertEquals(InventoryLogic.stokDariLot(snapshot.lots, "PAW-03"), 10.0)
    assert(snapshot.lots.forall(_.sisaKg >= 0.0))
