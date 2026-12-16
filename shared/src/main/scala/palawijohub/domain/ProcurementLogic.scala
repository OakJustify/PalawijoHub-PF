package palawijohub.domain

/** Modul Pengadaan (F2): mencatat stok masuk sebagai lot baru, menghitung HPP
  * tertimbang, dan menulis mutasi stok masuk.
  */
object ProcurementLogic:

  final case class HasilPengadaan(
      pengadaanId: String,
      lotId: String,
      hppSebelum: Double,
      hppSesudah: Double,
      stokSebelum: Double,
      stokSesudah: Double,
      hargaBeliPerKg: Double,
      totalBiaya: Double
  )

  /** Rata-rata tertimbang (sisaKg x hppPerKg) atas lot yang masih bersisa;
    * nol bila tidak ada sisa stok.
    */
  def hppRataRataLot(lots: List[Lot], komoditasId: String): Double =
    val tersisa = InventoryLogic.lotAktif(lots, komoditasId)
    val totalKg = tersisa.foldLeft(0.0)((total, lot) => total + lot.sisaKg)
    if totalKg <= 0.0 then 0.0
    else tersisa.foldLeft(0.0)((total, lot) => total + lot.sisaKg * lot.hppPerKg) / totalKg

  /** Menghasilkan daftar lot baru tanpa mengubah daftar lama. */
  def tambahLot(lots: List[Lot], pengadaan: Pengadaan): List[Lot] =
    lots :+ Lot(
      id = Identitas.idLot(lots),
      komoditasId = pengadaan.komoditasId,
      qtyMasukKg = pengadaan.qtyKg,
      sisaKg = pengadaan.qtyKg,
      hppPerKg = pengadaan.hargaBeliPerKg,
      tanggalMasuk = pengadaan.tanggal,
      pengadaanId = Some(pengadaan.id)
    )

  /** Validasi form lalu catat pengadaan. Tidak ada mutasi terhadap `state`;
    * seluruh hasil dibentuk sebagai nilai baru.
    */
  def catatPengadaan(
      state: AppState,
      komoditasId: String,
      qtyKg: Double,
      hargaBeliPerKg: Double,
      sumber: String,
      tanggal: String
  ): Either[GalatDomain, (AppState, HasilPengadaan)] =
    val namaSumber = sumber.trim
    state.komoditas.find(_.id == komoditasId) match
      case None => Left(GalatDomain.TidakDitemukan("Komoditas tidak ditemukan pada katalog."))
      case Some(komoditas) if !Validasi.angkaPositif(qtyKg) =>
        Left(GalatDomain.Validasi("Jumlah pengadaan harus berupa angka lebih dari 0 kg."))
      case Some(_) if !Validasi.angkaPositif(hargaBeliPerKg) =>
        Left(GalatDomain.Validasi("Harga beli per kg harus berupa angka lebih dari 0."))
      case Some(_) if namaSumber.length > 120 =>
        Left(GalatDomain.Validasi("Sumber maksimal 120 karakter."))
      case Some(komoditas) =>
        val pengadaan = Pengadaan(
          id = Identitas.idPengadaan(state.pengadaan),
          komoditasId = komoditas.id,
          qtyKg = qtyKg,
          hargaBeliPerKg = hargaBeliPerKg,
          tanggal = tanggal,
          sumber = if namaSumber.isEmpty then "Tanpa sumber" else namaSumber
        )
        val hppSebelum = hppRataRataLot(state.lots, komoditas.id)
        val stokSebelum = InventoryLogic.stokDariLot(state.lots, komoditas.id)
        val lotsBaru = tambahLot(state.lots, pengadaan)
        val lotBaru = lotsBaru.last
        val mutasi = MutasiStok(
          id = Identitas.idMutasiBerikutnya(state.mutasi),
          tanggal = tanggal,
          jenis = JenisMutasi.Masuk,
          komoditasId = komoditas.id,
          lotId = lotBaru.id,
          qtyKg = qtyKg,
          referensi = pengadaan.id
        )
        val stateBaru = state.copy(
          lots = lotsBaru,
          pengadaan = state.pengadaan :+ pengadaan,
          mutasi = state.mutasi :+ mutasi
        )
        val hasil = HasilPengadaan(
          pengadaanId = pengadaan.id,
          lotId = lotBaru.id,
          hppSebelum = hppSebelum,
          hppSesudah = hppRataRataLot(lotsBaru, komoditas.id),
          stokSebelum = stokSebelum,
          stokSesudah = stokSebelum + qtyKg,
          hargaBeliPerKg = hargaBeliPerKg,
          totalBiaya = qtyKg * hargaBeliPerKg
        )
        Right((stateBaru, hasil))
