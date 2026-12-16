import palawijohub.domain.*
import palawijohub.ui.State
import munit.FunSuite

/** Uji unit fungsi murni domain, termasuk contoh perhitungan Tabel 5 artikel. */
class LogicSpec extends FunSuite:

  private val tanggal = "2026-12-16"

  // --- Format ---------------------------------------------------------------

  test("Format.rupiah memakai titik ribuan"):
    assertEquals(Format.rupiah(900000.0), "Rp900.000")
    assertEquals(Format.rupiah(169000.0), "Rp169.000")
    assertEquals(Format.rupiah(-18000.0), "-Rp18.000")

  test("Format.angka dan Format.stok gaya Indonesia"):
    assertEquals(Format.stok(60.0), "60,0")
    assert(Format.angka(4722.22).startsWith("4.722,2"))

  test("Validasi.bacaAngka membaca gaya Indonesia"):
    assertEquals(Validasi.bacaAngka("12.000"), Some(12000.0))
    assertEquals(Validasi.bacaAngka("0,5"), Some(0.5))
    assertEquals(Validasi.bacaAngka("abc"), None)

  // --- Status stok ----------------------------------------------------------

  test("tentukanStatus: Habis 0 kg, Menipis di bawah minimum, Aman sisanya"):
    assertEquals(InventoryLogic.tentukanStatus(0.0, 100.0), StatusStok.Habis)
    assertEquals(InventoryLogic.tentukanStatus(99.9, 100.0), StatusStok.Menipis)
    assertEquals(InventoryLogic.tentukanStatus(100.0, 100.0), StatusStok.Aman)

  // --- Diskon volume --------------------------------------------------------

  test("Diskon volume: nol di bawah 50 kg, ambang 50/100/250"):
    assertEquals(SalesLogic.hitungDiskonVolume(900000.0, 49.99), 0.0)
    assertEquals(SalesLogic.hitungDiskonVolume(900000.0, 50.0), 18000.0)
    assert(math.abs(SalesLogic.hitungDiskonVolume(899910.0, 99.99) - 899910.0 * 0.02) < 0.01)
    assertEquals(SalesLogic.hitungDiskonVolume(2700000.0, 100.0), 135000.0)
    assert(math.abs(SalesLogic.hitungDiskonVolume(2699890.0, 249.99) - 2699890.0 * 0.05) < 0.01)
    assertEquals(SalesLogic.hitungDiskonVolume(4500000.0, 250.0), 450000.0)

  test("Diskon volume hanya ambang tertinggi yang berlaku"):
    // 300 kg berada di >=250 kg sehingga diskon 10%, bukan 5% + 2% + 10%.
    assertEquals(SalesLogic.hitungDiskonVolume(4500000.0, 300.0), 450000.0)

  test("buatDiskonVolume menghasilkan fungsi (fungsi sebagai nilai)"):
    val f = SalesLogic.buatDiskonVolume(50.0, 2.0)
    assertEquals(f(900000.0, 60.0), 18000.0)
    assertEquals(f(900000.0, 49.0), 0.0)

  // --- Kemasan --------------------------------------------------------------

  test("alokasiKarung: karung penuh dan sisa; kapasitas nol terjaga"):
    assertEquals(PackingLogic.alokasiKarung(120.0, 50.0), (2, 20.0))
    assertEquals(PackingLogic.alokasiKarung(120.0, 0.0), (0, 120.0))
    assertEquals(PackingLogic.jumlahKarung(2, 20.0), 3)

  test("kemasanPesanan 60 kg menghasilkan 2 karung (sisa 10 kg) dan biaya Rp5.000"):
    val kemasan = PackingLogic.kemasanPesanan(List(ItemPesanan("PAW-01", 60.0, 15000.0, 0.0)), 50.0)
    assertEquals(kemasan.map(_.jumlahKarung).sum, 2)
    assertEquals(PackingLogic.biayaKemasan(kemasan, 2500.0), 5000.0)

  // --- HPP tertimbang -------------------------------------------------------

  test("hppRataRataLot tertimbang: 80 kg @4625 + 100 kg @4800 sekitar Rp4.722"):
    val lotBaru = Lot("LOT-008", "PAW-02", 100.0, 100.0, 4800.0, "2026-12-16", Some("PGD-001"))
    val lots = ProcurementLogic.tambahLot(DataAwal.lots, Pengadaan("PGD-001", "PAW-02", 100.0, 4800.0, "2026-12-16", "Kebun Mitra"))
    val hpp = ProcurementLogic.hppRataRataLot(lots, "PAW-02")
    assert(math.abs(hpp - 850000.0 / 180.0) < 0.01, s"HPP jagung $hpp")
    val _ = lotBaru

  test("tambahLot tidak mengubah daftar lama (immutable)"):
    val lama = DataAwal.lots
    val baru = ProcurementLogic.tambahLot(lama, Pengadaan("PGD-001", "PAW-01", 100.0, 12500.0, tanggal, "Kebun Mitra"))
    assertEquals(lama.size, 7)
    assertEquals(baru.size, 8)
    assertEquals(baru.last.id, "LOT-008")
    assertEquals(baru.last.hppPerKg, 12500.0)

  // --- Validasi atomik dan kekurangan ---------------------------------------

  test("gabungItemSejenis menggabungkan dua baris kedelai 30 kg menjadi 60 kg"):
    val items = List(
      ItemPesanan("PAW-03", 30.0, 12000.0, 0.0),
      ItemPesanan("PAW-01", 60.0, 15000.0, 0.0),
      ItemPesanan("PAW-03", 30.0, 12000.0, 0.0)
    )
    val digabung = SalesLogic.gabungItemSejenis(items)
    assertEquals(digabung.size, 2)
    assertEquals(digabung.head.komoditasId, "PAW-03")
    assertEquals(digabung.head.qtyKg, 60.0)

  test("validasiSemuaItem atomik: dua baris 30 kg kedelai vs stok 40 kg ditolak"):
    val items = List(
      ItemPesanan("PAW-01", 60.0, 15000.0, 0.0),
      ItemPesanan("PAW-03", 30.0, 12000.0, 0.0),
      ItemPesanan("PAW-03", 30.0, 12000.0, 0.0)
    )
    SalesLogic.validasiSemuaItem(items, InventoryLogic.ringkasStok(DataAwal.komoditas, DataAwal.lots)) match
      case Left(GalatDomain.Validasi(_)) => assert(true)
      case lain                          => fail(s"Harusnya ditolak atomik, dapat: $lain")

  test("validasiSemuaItem menolak qty nol atau negatif dan komoditas tak dikenal"):
    val ringkasan = InventoryLogic.ringkasStok(DataAwal.komoditas, DataAwal.lots)
    assert(SalesLogic.validasiSemuaItem(List(ItemPesanan("PAW-01", 0.0, 15000.0, 0.0)), ringkasan).isLeft)
    assert(SalesLogic.validasiSemuaItem(List(ItemPesanan("PAW-01", -5.0, 15000.0, 0.0)), ringkasan).isLeft)
    assert(SalesLogic.validasiSemuaItem(List(ItemPesanan("PAW-99", 5.0, 15000.0, 0.0)), ringkasan).isLeft)

  test("periksaKetersediaan: 60 kg beras + 50 kg kedelai kekurangan 10 kg kedelai"):
    val items = List(
      ItemPesanan("PAW-01", 60.0, 15000.0, 0.0),
      ItemPesanan("PAW-03", 50.0, 12000.0, 0.0)
    )
    val kekurangan = SalesLogic.periksaKetersediaan(items, InventoryLogic.ringkasStok(DataAwal.komoditas, DataAwal.lots))
    assertEquals(kekurangan.size, 1)
    assertEquals(kekurangan.head.komoditasId, "PAW-03")
    assertEquals(kekurangan.head.dimintaKg, 50.0)
    assertEquals(kekurangan.head.tersediaKg, 40.0)
    assertEquals(kekurangan.head.kekuranganKg, 10.0)

  test("periksaKetersediaan: permintaan cukup menghasilkan daftar kosong"):
    val items = List(ItemPesanan("PAW-01", 250.0, 15000.0, 0.0))
    assertEquals(SalesLogic.periksaKetersediaan(items, InventoryLogic.ringkasStok(DataAwal.komoditas, DataAwal.lots)), Nil)

  // --- FIFO -----------------------------------------------------------------

  test("alokasiFifo 60 kg hanya dari LOT-01"):
    val hasil = SalesLogic.alokasiFifo(DataAwal.lots, "PAW-01", 60.0)
    hasil match
      case Right(alokasi) =>
        assertEquals(alokasi.map(_.lotId), List("LOT-01"))
        assertEquals(alokasi.map(_.qtyKg), List(60.0))
      case Left(g) => fail(s"Harusnya berhasil: $g")

  test("alokasiFifo 180 kg menyerap dua lot (150 LOT-01 + 30 LOT-02)"):
    val hasil = SalesLogic.alokasiFifo(DataAwal.lots, "PAW-01", 180.0)
    hasil match
      case Right(alokasi) =>
        assertEquals(alokasi.map(_.lotId), List("LOT-01", "LOT-02"))
        assertEquals(alokasi.map(_.qtyKg), List(150.0, 30.0))
      case Left(g) => fail(s"Harusnya berhasil: $g")

  test("alokasiFifo gagal bila lot kosong atau stok tidak cukup"):
    assert(SalesLogic.alokasiFifo(DataAwal.lots, "PAW-01", 300.0).isLeft)
    assert(SalesLogic.alokasiFifo(DataAwal.lots, "PAW-04", 10.0).isLeft)
    assertEquals(SalesLogic.alokasiFifo(DataAwal.lots, "PAW-01", 0.0), Right(Nil))

  test("alokasiFifo melewati lot bersisa 0 lalu mengambil lot berikutnya"):
    val lots = List(
      Lot("LOT-01", "PAW-01", 150.0, 0.0, 11800.0, "2026-10-05", None),
      Lot("LOT-02", "PAW-01", 100.0, 100.0, 12300.0, "2026-10-18", None)
    )
    SalesLogic.alokasiFifo(lots, "PAW-01", 40.0) match
      case Right(alokasi) =>
        assertEquals(alokasi.map(_.lotId), List("LOT-02"))
        assertEquals(alokasi.map(_.qtyKg), List(40.0))
      case Left(g) => fail(s"Harusnya memakai lot berikutnya: $g")
    // Kebutuhan melebihi sisa lot aktif tetap ditolak.
    assert(SalesLogic.alokasiFifo(lots, "PAW-01", 120.0).isLeft)

  test("kurangiStok menerapkan alokasi ke lot"):
    val alokasi = List(Alokasi("LOT-01", 60.0, 11800.0))
    val lots = SalesLogic.kurangiStok(DataAwal.lots, alokasi)
    assertEquals(lots.find(_.id == "LOT-01").map(_.sisaKg), Some(90.0))

  // --- Tabel 5: contoh perhitungan tiga pesanan beras ------------------------

  private def itemBeras(qty: Double) = ItemPesanan("PAW-01", qty, 15000.0, 0.0)

  test("Tabel 5: pesanan 60 kg -> subtotal 900.000, diskon 18.000, HPP 708.000, laba 169.000"):
    SalesLogic.buatPesanan(DataAwal.state, 1L, "Toko Uji", List(itemBeras(60.0)), tanggal) match
      case Right((stateBaru, pesanan)) =>
        assertEquals(pesanan.subtotal, 900000.0)
        assertEquals(pesanan.diskon, 18000.0)
        assertEquals(pesanan.status, StatusPesanan.Menunggu)
        assertEquals(pesanan.items.head.hppPerKg, 11800.0) // dari LOT-01
        assertEquals(pesanan.items.head.qtyKg * pesanan.items.head.hppPerKg, 708000.0)
        assertEquals(pesanan.kemasan.map(_.jumlahKarung).sum, 2)
        assertEquals(pesanan.biayaKemasan, 5000.0)
        assertEquals(pesanan.laba, 169000.0)
        assertEquals(stateBaru.lots.find(_.id == "LOT-01").map(_.sisaKg), Some(90.0))
      case Left(g) => fail(s"Harusnya berhasil: $g")

  test("Tabel 5: pesanan 180 kg -> HPP 2.139.000, diskon 135.000, laba 416.000"):
    SalesLogic.buatPesanan(DataAwal.state, 1L, "Toko Uji", List(itemBeras(180.0)), tanggal) match
      case Right((_, pesanan)) =>
        val hpp = pesanan.items.foldLeft(0.0)((t, i) => t + i.qtyKg * i.hppPerKg)
        assertEquals(hpp, 2139000.0)
        assertEquals(pesanan.diskon, 135000.0)
        assertEquals(pesanan.kemasan.map(_.jumlahKarung).sum, 4)
        assertEquals(pesanan.biayaKemasan, 10000.0)
        assertEquals(pesanan.laba, 416000.0)
      case Left(g) => fail(s"Harusnya berhasil: $g")

  test("Tabel 5: pesanan 300 kg menunggu pengadaan lalu diproses setelah pengadaan 100 kg @12.500"):
    // 1) Stok awal 250 kg: checkout wait 300 kg -> Menunggu Pengadaan, stok utuh.
    val state0 = DataAwal.state
    val kekurangan = SalesLogic.periksaKetersediaan(List(itemBeras(300.0)), InventoryLogic.ringkasStok(state0.komoditas, state0.lots))
    assertEquals(kekurangan.map(_.kekuranganKg), List(50.0))
    val pesananMenunggu = SalesLogic.buatPesananMenunggu(state0, 1L, "Toko Uji", List(itemBeras(300.0)), tanggal)
    pesananMenunggu match
      case Left(g) => fail(s"Harusnya berhasil: $g")
      case Right(p) =>
        assertEquals(p.status, StatusPesanan.MenungguPengadaan)
        assertEquals(p.subtotal, 4500000.0)
        assertEquals(p.diskon, 450000.0) // dibekukan saat checkout
        assertEquals(p.laba, 0.0)
        assertEquals(p.items.head.hppPerKg, 0.0) // HPP belum dihitung
        assertEquals(p.kemasan.map(_.jumlahKarung).sum, 6)

    // 2) Admin mencatat pengadaan 100 kg @12.500 -> lot ketiga (pesanan sudah tersimpan di state).
    val stateDenganPesanan = state0.copy(pesanan = List(pesananMenunggu.getOrElse(fail("gagal"))))
    val (state1, hasilPengadaan) = ProcurementLogic.catatPengadaan(stateDenganPesanan, "PAW-01", 100.0, 12500.0, "Kebun Mitra", tanggal) match
      case Right(hasil) => hasil
      case Left(g)      => fail(s"Pengadaan gagal: $g")
    assertEquals(hasilPengadaan.lotId, "LOT-008")

    // 3) Admin menekan Proses: alokasi FIFO 150 + 100 + 50; lot ketiga sisa 50.
    val idPesanan = pesananMenunggu.map(_.id).getOrElse("")
    SalesLogic.prosesPesanan(state1, idPesanan, tanggal) match
      case Left(g) => fail(s"Proses gagal: $g")
      case Right((state2, pesanan)) =>
        assertEquals(pesanan.status, StatusPesanan.Menunggu)
        val hpp = pesanan.items.foldLeft(0.0)((t, i) => t + i.qtyKg * i.hppPerKg)
        assertEquals(hpp, 3625000.0)
        assertEquals(pesanan.laba, 410000.0)
        assertEquals(state2.lots.find(_.id == "LOT-008").map(_.sisaKg), Some(50.0))
        assertEquals(state2.lots.filter(_.komoditasId == "PAW-01").foldLeft(0.0)((t, l) => t + l.sisaKg), 50.0)
        assertEquals(state2.mutasi.count(m => m.jenis == JenisMutasi.Keluar && m.referensi == idPesanan), 3)

  // --- Kekurangan admin ------------------------------------------------------

  test("hitungKekurangan menjumlahkan kebutuhan seluruh pesanan Menunggu Pengadaan"):
    val p1 = SalesLogic.buatPesananMenunggu(DataAwal.state, 1L, "Toko A", List(ItemPesanan("PAW-03", 30.0, 12000.0, 0.0)), tanggal).getOrElse(fail("gagal"))
    val p2 = SalesLogic.buatPesananMenunggu(DataAwal.state, 2L, "Toko B", List(ItemPesanan("PAW-03", 25.0, 12000.0, 0.0)), tanggal).getOrElse(fail("gagal"))
    val state = DataAwal.state.copy(pesanan = List(p1, p2))
    val kekurangan = SalesLogic.hitungKekurangan(state)
    assertEquals(kekurangan.size, 1)
    assertEquals(kekurangan.head.dimintaKg, 55.0)
    assertEquals(kekurangan.head.tersediaKg, 40.0)
    assertEquals(kekurangan.head.kekuranganKg, 15.0)

  test("hitungKekurangan mengabaikan pesanan yang sudah terpenuhi dan Dibatalkan"):
    val p1 = SalesLogic.buatPesananMenunggu(DataAwal.state, 1L, "Toko A", List(ItemPesanan("PAW-03", 10.0, 12000.0, 0.0)), tanggal).getOrElse(fail("gagal"))
    val p2 = SalesLogic
      .buatPesananMenunggu(DataAwal.state, 2L, "Toko B", List(ItemPesanan("PAW-03", 50.0, 12000.0, 0.0)), tanggal)
      .map(_.copy(status = StatusPesanan.Dibatalkan))
      .getOrElse(fail("gagal"))
    val state = DataAwal.state.copy(pesanan = List(p1, p2))
    assertEquals(SalesLogic.hitungKekurangan(state), Nil)

  // --- Pembatalan ------------------------------------------------------------

  test("batalkanPesanan: pemilik dan admin boleh, hanya pada Menunggu Pengadaan"):
    val pesanan = SalesLogic.buatPesananMenunggu(DataAwal.state, 7L, "Toko Uji", List(itemBeras(300.0)), tanggal).getOrElse(fail("gagal"))
    val pemilik = Pengguna(7L, "u@x.id", "Toko Uji", Peran.Pengguna)
    val admin = Pengguna(1L, "a@x.id", "Admin", Peran.Admin)
    val lain = Pengguna(9L, "l@x.id", "Toko Lain", Peran.Pengguna)
    assertEquals(SalesLogic.batalkanPesanan(pesanan, pemilik).map(_.status), Right(StatusPesanan.Dibatalkan))
    assertEquals(SalesLogic.batalkanPesanan(pesanan, admin).map(_.status), Right(StatusPesanan.Dibatalkan))
    assert(SalesLogic.batalkanPesanan(pesanan, lain).isLeft)

  test("batalkanPesanan menolak pesanan yang stoknya sudah dipotong"):
    val (_, terisi) = SalesLogic.buatPesanan(DataAwal.state, 7L, "Toko Uji", List(itemBeras(60.0)), tanggal).getOrElse(fail("gagal"))
    val pemilik = Pengguna(7L, "u@x.id", "Toko Uji", Peran.Pengguna)
    assert(SalesLogic.batalkanPesanan(terisi, pemilik).isLeft)

  // --- Status kemasan --------------------------------------------------------

  test("majukanStatus hanya maju satu langkah"):
    val (_, pesanan) = SalesLogic.buatPesanan(DataAwal.state, 1L, "Toko Uji", List(itemBeras(60.0)), tanggal).getOrElse(fail("gagal"))
    assertEquals(PackingLogic.majukanStatus(pesanan, StatusPesanan.Dikemas).map(_.status), Right(StatusPesanan.Dikemas))
    val dikemas = pesanan.copy(status = StatusPesanan.Dikemas)
    assertEquals(PackingLogic.majukanStatus(dikemas, StatusPesanan.Selesai).map(_.status), Right(StatusPesanan.Selesai))
    assert(PackingLogic.majukanStatus(pesanan, StatusPesanan.Selesai).isLeft)
    val menungguPengadaan = pesanan.copy(status = StatusPesanan.MenungguPengadaan)
    assert(PackingLogic.majukanStatus(menungguPengadaan, StatusPesanan.Dikemas).isLeft)
    val selesai = pesanan.copy(status = StatusPesanan.Selesai)
    assert(PackingLogic.majukanStatus(selesai, StatusPesanan.Dikemas).isLeft)

  // --- Laporan ---------------------------------------------------------------

  test("rekapLaporan mengabaikan pesanan Dibatalkan dan menghitung kedua antrean"):
    val (_, sah) = SalesLogic.buatPesanan(DataAwal.state, 1L, "Toko A", List(itemBeras(60.0)), tanggal).getOrElse(fail("gagal"))
    val dibatalkan = sah.copy(id = "PSN-XXX", laba = 999.0, subtotal = 5000.0, diskon = 0.0, status = StatusPesanan.Dibatalkan)
    val menunggu = SalesLogic.buatPesananMenunggu(DataAwal.state, 2L, "Toko B", List(itemBeras(300.0)), tanggal).getOrElse(fail("gagal"))
    val state = DataAwal.state.copy(pesanan = List(sah, dibatalkan, menunggu))
    val rekap = ReportLogic.rekapLaporan(state)
    assertEquals(rekap.omzet, sah.subtotal - sah.diskon + menunggu.subtotal - menunggu.diskon)
    assertEquals(rekap.laba, sah.laba)
    assertEquals(rekap.pesananMenunggu, 1)
    assertEquals(rekap.menungguPengadaan, 1)

  test("omzetPerKomoditas mengabaikan Dibatalkan"):
    val (_, sah) = SalesLogic.buatPesanan(DataAwal.state, 1L, "Toko A", List(itemBeras(60.0)), tanggal).getOrElse(fail("gagal"))
    val dibatalkan = sah.copy(id = "PSN-XXX", status = StatusPesanan.Dibatalkan)
    val omzet = ReportLogic.omzetPerKomoditas(List(sah, dibatalkan))
    assertEquals(omzet, List(("PAW-01", 900000.0)))

  test("susunDashboard mengisi kekurangan dan kedua antrean"):
    val menunggu = SalesLogic.buatPesananMenunggu(DataAwal.state, 1L, "Toko A", List(ItemPesanan("PAW-03", 50.0, 12000.0, 0.0)), tanggal).getOrElse(fail("gagal"))
    val data = ReportLogic.susunDashboard(DataAwal.state.copy(pesanan = List(menunggu)))
    assertEquals(data.kekurangan.map(_.kekuranganKg), List(10.0))
    assertEquals(data.menungguPengadaan.map(_.id), List(menunggu.id))
    assertEquals(data.lotAktif, 7)

  // --- Riwayat ---------------------------------------------------------------

  test("gabungRiwayat menggabungkan pengadaan + penjualan, mengabaikan Dibatalkan, terbaru dulu"):
    val (_, sah) = SalesLogic.buatPesanan(DataAwal.state, 1L, "Toko A", List(itemBeras(60.0)), "2026-12-10").getOrElse(fail("gagal"))
    val dibatalkan = sah.copy(id = "PSN-XXX", tanggal = "2026-12-11", status = StatusPesanan.Dibatalkan)
    val pengadaan = List(Pengadaan("PGD-001", "PAW-01", 100.0, 12500.0, "2026-12-12", "Kebun Mitra"))
    val riwayat = HistoryLogic.gabungRiwayat(pengadaan, List(sah, dibatalkan), DataAwal.komoditas, Format.angka)
    assertEquals(riwayat.size, 2)
    assertEquals(riwayat.head.jenis, "Pengadaan")
    assertEquals(riwayat.map(_.jenis), List("Pengadaan", "Penjualan"))

  test("Identitas.berikutnya menghasilkan nomor berurutan"):
    assertEquals(Identitas.berikutnya("PSN", List("PSN-001", "PSN-002")), "PSN-003")
    assertEquals(Identitas.berikutnya("PGD", Nil), "PGD-001")

  // --- Keranjang UI (State murni) ---------------------------------------------

  test("State.totalKeranjang: 60 kg @15.000 -> subtotal 900.000, diskon 18.000, total 882.000"):
    import palawijohub.ui.*
    val baris = Api.ItemKatalog(Komoditas("PAW-01", "Beras Premium", "Beras", 15000.0, 100.0), 250.0, StatusStok.Aman)
    val model = Model(katalog = List(baris), keranjang = List(ItemPesanan("PAW-01", 60.0, 15000.0, 0.0)))
    assertEquals(State.totalKeranjang(model), (900000.0, 18000.0, 882000.0))

  test("State.totalKeranjang: 40 kg belum kena diskon"):
    import palawijohub.ui.*
    val baris = Api.ItemKatalog(Komoditas("PAW-01", "Beras Premium", "Beras", 15000.0, 100.0), 250.0, StatusStok.Aman)
    val model = Model(katalog = List(baris), keranjang = List(ItemPesanan("PAW-01", 40.0, 15000.0, 0.0)))
    assertEquals(State.totalKeranjang(model), (600000.0, 0.0, 600000.0))
