package palawijohub.domain

/** Data simulasi bawaan: 7 komoditas dan 7 lot awal.
  *
  * Angka lot mengikuti contoh perhitungan artikel: Beras Premium 250 kg dari
  * dua lot (150 kg @11.800 dan 100 kg @12.300), Jagung Pipilan 80 kg @4.625
  * (sehingga penambahan 100 kg @4.800 menghasilkan HPP tertimbang sekitar
  * Rp4.722), Kedelai 40 kg, Kacang Panjang 0 kg, Ubi Jalar 350 kg, Sorgum
  * 60 kg, dan Gandum 220 kg.
  */
object DataAwal:

  val komoditas: List[Komoditas] = List(
    Komoditas("PAW-01", "Beras Premium", "Beras", 15000.0, 100.0),
    Komoditas("PAW-02", "Jagung Pipilan", "Jagung", 6500.0, 100.0),
    Komoditas("PAW-03", "Kedelai", "Kacang", 12000.0, 100.0),
    Komoditas("PAW-04", "Kacang Panjang", "Kacang", 14000.0, 100.0),
    Komoditas("PAW-05", "Ubi Jalar", "Umbi", 10500.0, 100.0),
    Komoditas("PAW-06", "Sorgum", "Serealia", 8500.0, 100.0),
    Komoditas("PAW-07", "Gandum", "Serealia", 16000.0, 100.0)
  )

  val lots: List[Lot] = List(
    Lot("LOT-01", "PAW-01", 150.0, 150.0, 11800.0, "2026-10-05", None),
    Lot("LOT-02", "PAW-01", 100.0, 100.0, 12300.0, "2026-10-18", None),
    Lot("LOT-03", "PAW-02", 80.0, 80.0, 4625.0, "2026-10-07", None),
    Lot("LOT-04", "PAW-03", 40.0, 40.0, 9500.0, "2026-10-09", None),
    Lot("LOT-05", "PAW-05", 350.0, 350.0, 8000.0, "2026-10-11", None),
    Lot("LOT-06", "PAW-06", 60.0, 60.0, 6500.0, "2026-10-15", None),
    Lot("LOT-07", "PAW-07", 220.0, 220.0, 12400.0, "2026-10-20", None)
  )

  /** Stok awal juga masuk buku besar agar kartu stok dapat direkonsiliasi
    * dengan saldo lot sejak hari pertama.
    */
  val mutasi: List[MutasiStok] =
    lots.zipWithIndex.map { case (lot, index) =>
      MutasiStok(
        id = index.toLong + 1,
        tanggal = lot.tanggalMasuk,
        jenis = JenisMutasi.Masuk,
        komoditasId = lot.komoditasId,
        lotId = lot.id,
        qtyKg = lot.qtyMasukKg,
        referensi = "Stok awal"
      )
    }

  val state: AppState = AppState(komoditas, lots, Nil, Nil, mutasi, Pengaturan())
