import palawijohub.domain.*
import palawijohub.ui.*
import munit.FunSuite

/** Uji transisi murni MVU: tidak ada DOM, fetch, atau waktu. */
class UiStateSpec extends FunSuite:

  private val barisBeras = Api.ItemKatalog(Komoditas("PAW-01", "Beras Premium", "Beras", 15000.0, 100.0), 250.0, StatusStok.Aman)
  private val barisKedelai = Api.ItemKatalog(Komoditas("PAW-03", "Kedelai", "Kacang", 12000.0, 100.0), 40.0, StatusStok.Menipis)
  private val penggunaToko = Pengguna(2L, "toko@x.id", "Toko Maju Jaya", Peran.Pengguna)
  private val penggunaAdmin = Pengguna(1L, "admin@x.id", "Admin PalawijoHub", Peran.Admin)

  test("Muat memeriksa sesi lebih dulu (Efek.MuatSesi)"):
    val (model, efek) = State.perbarui(Aksi.Muat, Model())
    assert(model.memuat)
    assertEquals(efek, Efek.MuatSesi)

  test("SesiKosong kembali ke halaman Masuk tanpa pesan galat"):
    val (model, efek) = State.perbarui(Aksi.SesiKosong, Model(memuat = true, halaman = Halaman.Etalase))
    assertEquals(model.pengguna, None)
    assertEquals(model.halaman, Halaman.Masuk)
    assertEquals(model.memuat, false)
    assertEquals(model.pesan, None)
    assertEquals(efek, Efek.TidakAda)

  test("SesiHabis mengembalikan ke Masuk dengan pesan info"):
    val (model, _) = State.perbarui(
      Aksi.SesiHabis,
      Model(pengguna = Some(penggunaToko), halaman = Halaman.Keranjang, memuat = true)
    )
    assertEquals(model.pengguna, None)
    assertEquals(model.halaman, Halaman.Masuk)
    assertEquals(model.pesan.map(_.jenis), Some(JenisPesan.Info))

  test("SesiDimuat mempertahankan halaman sah (deep-link) bila peran cocok"):
    val dalamProduk = Model(halaman = Halaman.Produk, komoditasDipilih = Some("PAW-01"))
    val (m, _) = State.perbarui(Aksi.SesiDimuat(Right(Api.SesiInfo(penggunaToko, "2026-12-16"))), dalamProduk)
    assertEquals(m.halaman, Halaman.Produk)
    assertEquals(m.komoditasDipilih, Some("PAW-01"))
    val halamanAdmin = Model(halaman = Halaman.Dashboard)
    val (m2, _) = State.perbarui(Aksi.SesiDimuat(Right(Api.SesiInfo(penggunaToko, "2026-12-16"))), halamanAdmin)
    assertEquals(m2.halaman, Halaman.Etalase) // halaman admin dipaksa keluar

  test("SesiDimuat pengguna: halaman Etalase; admin: Dashboard"):
    val (m1, e1) = State.perbarui(Aksi.SesiDimuat(Right(Api.SesiInfo(penggunaToko, "2026-12-16"))), Model())
    assertEquals(m1.pengguna, Some(penggunaToko))
    assertEquals(m1.halaman, Halaman.Etalase)
    assertEquals(e1, Efek.MuatData)
    // Penjaga regresi: tombol tidak boleh terkunci setelah login.
    assertEquals(m1.mengirim, false)
    val (m2, _) = State.perbarui(Aksi.SesiDimuat(Right(Api.SesiInfo(penggunaAdmin, "2026-12-16"))), Model())
    assertEquals(m2.halaman, Halaman.Dashboard)

  test("SesiDimuat galat menampilkan pesan tanpa mengubah sesi"):
    val (model, _) = State.perbarui(
      Aksi.SesiDimuat(Left(Api.ApiError("validasi", "Email atau kata sandi salah."))),
      Model(mengirim = true)
    )
    assertEquals(model.pengguna, None)
    assertEquals(model.mengirim, false)
    assertEquals(model.pesan.map(_.jenis), Some(JenisPesan.Galat))

  test("KeluarSelesai mengembalikan model ke halaman Masuk"):
    val (model, _) = State.perbarui(Aksi.KeluarSelesai, Model(pengguna = Some(penggunaToko), halaman = Halaman.Etalase))
    assertEquals(model.pengguna, None)
    assertEquals(model.halaman, Halaman.Masuk)

  test("BukaRute mengatur halaman; halaman admin ditolak untuk pengguna"):
    val dasar = Model(pengguna = Some(penggunaToko))
    val (m1, _) = State.perbarui(Aksi.BukaRute(Rute(Halaman.Produk, Some("PAW-01"))), dasar)
    assertEquals(m1.halaman, Halaman.Produk)
    assertEquals(m1.komoditasDipilih, Some("PAW-01"))
    val (m2, _) = State.perbarui(Aksi.BukaRute(Rute(Halaman.Dashboard)), dasar)
    assertEquals(m2.halaman, Halaman.Etalase) // dipaksa kembali
    val dasarAdmin = Model(pengguna = Some(penggunaAdmin))
    val (m3, _) = State.perbarui(Aksi.BukaRute(Rute(Halaman.Checkout)), dasarAdmin)
    assertEquals(m3.halaman, Halaman.Dashboard)

  test("UbahDraft mengisi field sesuai slug"):
    val (model, _) = State.perbarui(Aksi.UbahDraft(FieldDraft.Email, "a@b.id"), Model())
    assertEquals(model.draft.email, "a@b.id")
    val (model2, _) = State.perbarui(Aksi.UbahDraft(FieldDraft.Sandi, "rahasia"), model)
    assertEquals(model2.draft.sandi, "rahasia")

  test("TambahKeranjang menambah dan menggabung; qty tidak valid ditolak"):
    val dasar = Model(katalog = List(barisBeras, barisKedelai), pengguna = Some(penggunaToko), halaman = Halaman.Etalase)
    val (m1, _) = State.perbarui(Aksi.TambahKeranjang("PAW-01", 60.0), dasar)
    assertEquals(m1.keranjang.map(_.qtyKg), List(60.0))
    assertEquals(m1.keranjang.map(_.hargaPerKg), List(15000.0))
    val (m2, _) = State.perbarui(Aksi.TambahKeranjang("PAW-01", 60.0), m1)
    assertEquals(m2.keranjang.map(_.qtyKg), List(120.0))
    val (m3, _) = State.perbarui(Aksi.TambahKeranjang("PAW-01", 0.0), m2)
    assertEquals(m3.pesan.map(_.jenis), Some(JenisPesan.Galat))
    assertEquals(m3.keranjang.map(_.qtyKg), List(120.0))
    val (m4, _) = State.perbarui(Aksi.TambahKeranjang("PAW-03", 5.0), Model(katalog = List(barisKedelai.copy(stokKg = 0.0))))
    assertEquals(m4.pesan.map(_.jenis), Some(JenisPesan.Galat))

  test("UbahQtyKeranjang tidak boleh negatif; HapusItem dan KosongkanKeranjang membersihkan"):
    val dasar = Model(keranjang = List(ItemPesanan("PAW-01", 0.1, 15000.0, 0.0)), kekurangan = List(KekuranganItem("PAW-01", "Beras", 1, 0, 1)))
    val (m1, _) = State.perbarui(Aksi.UbahQtyKeranjang("PAW-01", -1.0), dasar)
    assertEquals(m1.keranjang.map(_.qtyKg), List(0.1))
    val (m2, _) = State.perbarui(Aksi.HapusItem("PAW-01"), m1)
    assertEquals(m2.keranjang, Nil)
    assertEquals(m2.kekurangan, Nil)
    val (m3, _) = State.perbarui(Aksi.KosongkanKeranjang, Model(keranjang = List(ItemPesanan("PAW-01", 5.0, 15000.0, 0.0))))
    assertEquals(m3.keranjang, Nil)

  test("KirimCheckout menolak keranjang kosong dan kebijakan tak dikenal"):
    val (m1, e1) = State.perbarui(Aksi.KirimCheckout("ask"), Model(pengguna = Some(penggunaToko)))
    assertEquals(m1.pesan.map(_.jenis), Some(JenisPesan.Galat))
    assertEquals(e1, Efek.TidakAda)
    val (m2, e2) = State.perbarui(
      Aksi.KirimCheckout("mungkin"),
      Model(pengguna = Some(penggunaToko), keranjang = List(ItemPesanan("PAW-01", 60.0, 15000.0, 0.0)))
    )
    assertEquals(e2, Efek.TidakAda)

  test("KirimCheckout mengirim item dari keranjang terkini dengan kebijakan"):
    val dasar = Model(
      pengguna = Some(penggunaToko),
      katalog = List(barisBeras),
      keranjang = List(ItemPesanan("PAW-01", 60.0, 14000.0, 0.0)) // harga lama
    )
    val (m, efek) = State.perbarui(Aksi.KirimCheckout("wait"), dasar)
    efek match
      case Efek.KirimCheckout(request) =>
        assertEquals(request.kebijakan, "wait")
        assertEquals(request.items, List(Api.ItemPermintaan("PAW-01", 60.0)))
      case lain => fail(s"Harusnya KirimCheckout, dapat $lain")
    assert(m.mengirim)

  test("CheckoutSelesai kurang: kekurangan tampil, keranjang tetap, tidak berpindah halaman"):
    val dasar = Model(
      pengguna = Some(penggunaToko),
      katalog = List(barisKedelai),
      keranjang = List(ItemPesanan("PAW-03", 50.0, 12000.0, 0.0)),
      halaman = Halaman.Checkout,
      mengirim = true
    )
    val hasil = Api.CheckoutResponse(
      status = "kurang",
      pesanan = None,
      kekurangan = List(KekuranganItem("PAW-03", "Kedelai", 50.0, 40.0, 10.0)),
      message = "Stok tidak mencukupi: Kedelai kurang 10,0 kg."
    )
    val (model, efek) = State.perbarui(Aksi.CheckoutSelesai(Right(hasil)), dasar)
    assertEquals(model.kekurangan.map(_.kekuranganKg), List(10.0))
    assertEquals(model.keranjang.size, 1)
    assertEquals(model.halaman, Halaman.Checkout)
    assertEquals(model.mengirim, false)
    assertEquals(efek, Efek.TidakAda)

  test("CheckoutSelesai dibuat: keranjang bersih, pindah ke Pesanan Saya"):
    val dasar = Model(
      pengguna = Some(penggunaToko),
      katalog = List(barisBeras),
      keranjang = List(ItemPesanan("PAW-01", 60.0, 15000.0, 0.0)),
      halaman = Halaman.Checkout,
      mengirim = true
    )
    val hasil = Api.CheckoutResponse(
      status = "dibuat",
      pesanan = Some(Api.PesananUser("PSN-001", "2026-12-16", StatusPesanan.Menunggu, Nil, 900000.0, 18000.0)),
      kekurangan = Nil,
      message = "PSN-001 tersimpan."
    )
    val (model, efek) = State.perbarui(Aksi.CheckoutSelesai(Right(hasil)), dasar)
    assertEquals(model.keranjang, Nil)
    assertEquals(model.halaman, Halaman.PesananSaya)
    // Pesanan baru harus langsung tampil: data disegarkan setelah checkout.
    assertEquals(efek, Efek.MuatData)

  test("BatalCheckout: tidak ada permintaan, keranjang tetap, kekurangan hilang"):
    val dasar = Model(
      keranjang = List(ItemPesanan("PAW-03", 50.0, 12000.0, 0.0)),
      kekurangan = List(KekuranganItem("PAW-03", "Kedelai", 50.0, 40.0, 10.0)),
      halaman = Halaman.Checkout
    )
    val (model, efek) = State.perbarui(Aksi.BatalCheckout, dasar)
    assertEquals(efek, Efek.TidakAda)
    assertEquals(model.kekurangan, Nil)
    assertEquals(model.keranjang.size, 1)
    assertEquals(model.pesan.map(_.jenis), Some(JenisPesan.Info))

  test("BatalkanPesanan memicu Efek.KirimBatalkan"):
    val (model, efek) = State.perbarui(Aksi.BatalkanPesanan("PSN-002"), Model(pengguna = Some(penggunaToko)))
    assertEquals(efek, Efek.KirimBatalkan("PSN-002"))
    assert(model.mengirim)

  test("MutasiSelesai: galat -> pesan galat + segarkan; sukses -> pesan sukses + segarkan"):
    val (m1, e1) = State.perbarui(
      Aksi.MutasiSelesai(OperasiMutasi.Batal, Left(Api.ApiError("konflik", "Hanya pesanan Menunggu Pengadaan."))),
      Model(mengirim = true)
    )
    assertEquals(m1.pesan.map(_.jenis), Some(JenisPesan.Galat))
    assertEquals(m1.mengirim, false)
    assertEquals(e1, Efek.MuatData)
    val (m2, e2) = State.perbarui(
      Aksi.MutasiSelesai(OperasiMutasi.Proses, Right(Api.PesanResponse("Pesanan PSN-001 diproses."))),
      Model(mengirim = true)
    )
    assertEquals(m2.pesan.map(_.teks), Some("Pesanan PSN-001 diproses."))
    assertEquals(e2, Efek.MuatData)

  test("CatatPengadaan: valid memicu Efek.KirimPengadaan; tak valid ditolak"):
    val dasar = Model(pengguna = Some(penggunaAdmin), admin = Some(AdminData(DataAwal.state, Nil)))
    val (m1, e1) = State.perbarui(
      Aksi.CatatPengadaan,
      dasar.copy(draft = Draft(komoditasPengadaan = "PAW-01", qtyPengadaan = "100", hargaPengadaan = "12500", sumber = "Kebun Mitra"))
    )
    e1 match
      case Efek.KirimPengadaan(request) =>
        assertEquals(request, Api.PengadaanRequest("PAW-01", 100.0, 12500.0, "Kebun Mitra"))
      case lain => fail(s"Harusnya KirimPengadaan, dapat $lain")
    val (m2, e2) = State.perbarui(Aksi.CatatPengadaan, dasar)
    assertEquals(e2, Efek.TidakAda)
    assertEquals(m2.pesan.map(_.jenis), Some(JenisPesan.Galat))

  test("SimpanKomoditas: harga dan minimum valid memicu Efek.KirimKomoditas"):
    val dasar = Model(pengguna = Some(penggunaAdmin), admin = Some(AdminData(DataAwal.state, Nil)))
    val (m, efek) = State.perbarui(
      Aksi.SimpanKomoditas("PAW-01"),
      dasar.copy(draft = Draft(hargaJual = "16000", stokMinimum = "150"))
    )
    efek match
      case Efek.KirimKomoditas(id, request) =>
        assertEquals(id, "PAW-01")
        assertEquals(request, Api.KomoditasRequest(16000.0, 150.0))
      case lain => fail(s"Harusnya KirimKomoditas, dapat $lain")

  test("SiapkanPengadaan menyiapkan form dan pindah ke halaman Pengadaan"):
    val (model, efek) = State.perbarui(Aksi.SiapkanPengadaan("PAW-01", 250.0), Model(pengguna = Some(penggunaAdmin)))
    assertEquals(model.halaman, Halaman.Pengadaan)
    assertEquals(model.draft.komoditasPengadaan, "PAW-01")
    assertEquals(model.draft.qtyPengadaan, "250")
    assertEquals(efek, Efek.AturHash(Rute(Halaman.Pengadaan)))

  test("totalKeranjang dan keranjangTerkini memakai harga katalog terbaru"):
    val katalogLama = List(Api.ItemKatalog(Komoditas("PAW-01", "Beras Premium", "Beras", 14000.0, 100.0), 250.0, StatusStok.Aman))
    val katalogBaru = List(barisBeras)
    val model = Model(katalog = katalogBaru, keranjang = List(ItemPesanan("PAW-01", 60.0, 14000.0, 0.0)))
    assertEquals(State.keranjangTerkini(model).map(_.hargaPerKg), List(15000.0))
    assertEquals(State.totalKeranjang(model), (900000.0, 18000.0, 882000.0))
    val _ = katalogLama

  test("ResetData memicu Efek.KirimReset; MintaReset memicu KonfirmasiReset"):
    val (_, e1) = State.perbarui(Aksi.MintaReset, Model(pengguna = Some(penggunaAdmin)))
    assertEquals(e1, Efek.KonfirmasiReset)
    val (_, e2) = State.perbarui(Aksi.ResetData, Model(pengguna = Some(penggunaAdmin)))
    assertEquals(e2, Efek.KirimReset)
