import palawijohub.domain.*
import palawijohub.ui.*
import munit.FunSuite

/** Uji perender murni: pastikan markup, aksesibilitas, dan pemisahan data
  * per peran (pengguna tidak pernah melihat HPP, lot, atau laba).
  */
class RendererSpec extends FunSuite:

  private val barisBeras = Api.ItemKatalog(Komoditas("PAW-01", "Beras Premium", "Beras", 15000.0, 100.0), 250.0, StatusStok.Aman)
  private val barisKedelai = Api.ItemKatalog(Komoditas("PAW-03", "Kedelai", "Kacang", 12000.0, 100.0), 40.0, StatusStok.Menipis)
  private val penggunaToko = Pengguna(2L, "toko@x.id", "Toko Maju Jaya", Peran.Pengguna)
  private val penggunaAdmin = Pengguna(1L, "admin@x.id", "Admin PalawijoHub", Peran.Admin)

  private def modelPengguna(halaman: Halaman, ubah: Model => Model = m => m): Model =
    ubah(
      Model(
        pengguna = Some(penggunaToko),
        katalog = List(barisBeras, barisKedelai),
        halaman = halaman,
        memuat = false
      )
    )

  private def modelAdmin(halaman: Halaman, ubah: Model => Model = m => m): Model =
    ubah(
      Model(
        pengguna = Some(penggunaAdmin),
        admin = Some(AdminData(DataAwal.state, List(penggunaAdmin, penggunaToko))),
        halaman = halaman,
        memuat = false,
        tanggalServer = "2026-12-16"
      )
    )

  // --- Autentik --------------------------------------------------------------

  test("Halaman masuk memuat form, akun demo, dan link daftar"):
    val html = Renderer.render(Model(halaman = Halaman.Masuk))
    assert(html.contains("data-aksi=\"masuk\""))
    assert(html.contains("data-draft=\"email\""))
    assert(html.contains("data-draft=\"sandi\""))
    assert(html.contains("admin@palawijohub.id"))
    assert(html.contains("admin123"))
    assert(html.contains("#/daftar"))

  test("Halaman daftar memuat field nama toko dan tombol daftar"):
    val html = Renderer.render(Model(halaman = Halaman.Daftar))
    assert(html.contains("data-aksi=\"daftar\""))
    assert(html.contains("data-draft=\"namatoko\""))

  // --- Etalase dan produk pengguna -------------------------------------------

  test("Etalase pengguna menampilkan harga dan stok, tanpa HPP/laba/lot"):
    val html = Renderer.render(modelPengguna(Halaman.Etalase))
    assert(html.contains("Beras Premium"))
    assert(html.contains("Rp15.000"))
    assert(html.contains("250,0 kg"))
    assert(html.contains("data-aksi=\"tambah-keranjang\""))
    assert(!html.contains("HPP"))
    assert(!html.contains("Laba"))
    assert(!html.contains("LOT-01"))

  test("Produk pengguna tidak menampilkan lot maupun batch"):
    val html = Renderer.render(modelPengguna(Halaman.Produk, m => m.copy(komoditasDipilih = Some("PAW-01"))))
    assert(html.contains("Beras Premium"))
    assert(html.contains("Stok tersedia"))
    assert(!html.contains("LOT-01"))
    assert(!html.contains("HPP"))

  // --- Keranjang dan checkout -------------------------------------------------

  test("Keranjang menampilkan subtotal, diskon, dan total"):
    val html = Renderer.render(
      modelPengguna(Halaman.Keranjang, m => m.copy(keranjang = List(ItemPesanan("PAW-01", 60.0, 15000.0, 0.0))))
    )
    assert(html.contains("Rp900.000"))
    assert(html.contains("Diskon volume"))
    assert(html.contains("Rp18.000"))
    assert(html.contains("data-aksi=\"ubah-qty-keranjang\""))
    assert(html.contains("data-aksi=\"hapus-item\""))
    assert(html.contains("#/checkout"))

  test("Checkout dengan kekurangan menampilkan tabel dan pilihan tunggu/batal"):
    val html = Renderer.render(
      modelPengguna(
        Halaman.Checkout,
        m =>
          m.copy(
            keranjang = List(ItemPesanan("PAW-03", 50.0, 12000.0, 0.0)),
            kekurangan = List(KekuranganItem("PAW-03", "Kedelai", 50.0, 40.0, 10.0))
          )
      )
    )
    assert(html.contains("Stok tidak mencukupi"))
    assert(html.contains("Kedelai"))
    assert(html.contains("10,0 kg"))
    assert(html.contains("data-aksi=\"checkout-wait\""))
    assert(html.contains("Tunggu pengadaan"))
    assert(html.contains("data-aksi=\"batal-checkout\""))
    assert(html.contains("Batalkan pesanan"))

  test("Checkout tanpa kekurangan tidak menampilkan panel pilihan"):
    val html = Renderer.render(
      modelPengguna(Halaman.Checkout, m => m.copy(keranjang = List(ItemPesanan("PAW-01", 60.0, 15000.0, 0.0))))
    )
    assert(!html.contains("data-aksi=\"checkout-wait\""))
    assert(html.contains("data-aksi=\"kirim-checkout\""))

  // --- Pesanan Saya ------------------------------------------------------------

  test("Pesanan Saya: tombol Batalkan hanya pada Menunggu Pengadaan"):
    val menunggu = Api.PesananUser(
      "PSN-001", "2026-12-16", StatusPesanan.MenungguPengadaan,
      List(Api.ItemPesananUser("PAW-03", "Kedelai", 50.0, 12000.0)), 600000.0, 12000.0
    )
    val html = Renderer.render(
      modelPengguna(Halaman.PesananSaya, m => m.copy(pesananSaya = List(menunggu)))
    )
    assert(html.contains("Menunggu Pengadaan"))
    assert(html.contains("data-aksi=\"batalkan-pesanan\""))
    assert(html.contains("Rp588.000"))

  test("Pesanan Saya: status Selesai dan Dibatalkan tanpa tombol batalkan"):
    val selesai = Api.PesananUser("PSN-001", "2026-12-16", StatusPesanan.Selesai, Nil, 900000.0, 18000.0)
    val dibatalkan = Api.PesananUser("PSN-002", "2026-12-16", StatusPesanan.Dibatalkan, Nil, 600000.0, 0.0)
    val html = Renderer.render(
      modelPengguna(Halaman.PesananSaya, m => m.copy(pesananSaya = List(selesai, dibatalkan)))
    )
    assert(!html.contains("data-aksi=\"batalkan-pesanan\""))
    assert(html.contains("Dibatalkan"))

  // --- Admin ---------------------------------------------------------------------

  test("Inventaris admin menampilkan lot, HPP, dan form harga jual/minimum"):
    val html = Renderer.render(modelAdmin(Halaman.Inventaris))
    assert(html.contains("LOT-01"))
    assert(html.contains("HPP"))
    assert(html.contains("data-draft=\"hargajual\""))
    assert(html.contains("data-draft=\"stokminimum\""))
    assert(html.contains("data-aksi=\"simpan-komoditas\""))

  test("Halaman Pesanan admin memuat kekurangan, tombol Proses, dan Batalkan"):
    val menunggu = SalesLogic.buatPesananMenunggu(DataAwal.state, 2L, "Toko Maju Jaya", List(ItemPesanan("PAW-03", 50.0, 12000.0, 0.0)), "2026-12-16")
    val state = DataAwal.state.copy(pesanan = List(menunggu.getOrElse(fail("gagal"))))
    val html = Renderer.render(
      modelAdmin(Halaman.Pesanan, m => m.copy(admin = Some(AdminData(state, List(penggunaAdmin, penggunaToko)))))
    )
    assert(html.contains("data-aksi=\"proses-pesanan\""))
    assert(html.contains("Proses"))
    assert(html.contains("data-aksi=\"batalkan-pesanan\""))
    assert(html.contains("Menunggu Pengadaan"))
    assert(html.contains("10,0 kg")) // kekurangan kedelai

  test("Pengemasan admin memuat tombol status dan pengaturan karung"):
    val sah = SalesLogic.buatPesanan(DataAwal.state, 2L, "Toko Maju Jaya", List(ItemPesanan("PAW-01", 60.0, 15000.0, 0.0)), "2026-12-16").getOrElse(fail("gagal"))._2
    val html = Renderer.render(
      modelAdmin(Halaman.Pengemasan, m => m.copy(admin = Some(AdminData(DataAwal.state.copy(pesanan = List(sah)), List(penggunaAdmin, penggunaToko)))))
    )
    assert(html.contains("data-aksi=\"majukan-status\""))
    assert(html.contains("50 kg / karung"))
    assert(html.contains("Rp2.500"))

  test("Riwayat admin memuat tombol reset data demo"):
    val html = Renderer.render(modelAdmin(Halaman.Riwayat))
    assert(html.contains("data-aksi=\"minta-reset\""))
    assert(html.contains("Reset"))

  test("renderDashboard menghasilkan empat kartu KPI"):
    val html = Renderer.renderDashboard(ReportLogic.susunDashboard(DataAwal.state))
    assert(html.contains("Nilai persediaan"))
    assert(html.contains("Omzet"))
    assert(html.contains("Laba bersih"))
    assert(html.contains("Perlu perhatian"))
    assert(html.contains("Rp")) // aset dalam rupiah

  test("renderDashboard menampilkan kekurangan dari pesanan menunggu"):
    val pesanan = SalesLogic.buatPesananMenunggu(DataAwal.state, 2L, "Toko A", List(ItemPesanan("PAW-03", 50.0, 12000.0, 0.0)), "2026-12-16")
    val html = Renderer.renderDashboard(ReportLogic.susunDashboard(DataAwal.state.copy(pesanan = List(pesanan.getOrElse(fail("gagal"))))))
    assert(html.contains("Kekurangan stok"))
    assert(html.contains("Kedelai"))
    assert(html.contains("data-aksi=\"siapkan-pengadaan\""))

  // --- Keamanan tampilan ---------------------------------------------------------

  test("Teks pengguna di-escape pada etalase"):
    val jahat = Komoditas("PAW-99", "<script>alert(1)</script>", "Beras", 15000.0, 100.0)
    val model = Model(
      pengguna = Some(penggunaToko),
      katalog = List(Api.ItemKatalog(jahat, 10.0, StatusStok.Aman)),
      halaman = Halaman.Etalase,
      memuat = false
    )
    val html = Renderer.render(model)
    assert(html.contains("&lt;script&gt;"))
    assert(!html.contains("<script>alert"))

  test("Kerangka memuat dan galat tampil sesuai kondisi"):
    val htmlMemuat = Renderer.render(Model(pengguna = Some(penggunaToko), memuat = true, katalog = Nil))
    assert(htmlMemuat.contains("Memuat"))
    val htmlGalat = Renderer.render(
      Model(pengguna = Some(penggunaToko), memuat = false, galatMuat = Some("Server tidak dapat dihubungi."))
    )
    assert(htmlGalat.contains("Server tidak dapat dihubungi."))
    assert(htmlGalat.contains("data-aksi=\"muat\""))
