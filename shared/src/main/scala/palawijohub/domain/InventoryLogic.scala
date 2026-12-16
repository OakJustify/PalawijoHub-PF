package palawijohub.domain

/** Modul Inventaris (F1): menurunkan stok, HPP katalog, status, dan saran
  * restock dari daftar lot. Semua fungsi murni.
  */
object InventoryLogic:

  def lotKomoditas(lots: List[Lot], komoditasId: String): List[Lot] =
    lots.filter(_.komoditasId == komoditasId)

  def lotAktif(lots: List[Lot], komoditasId: String): List[Lot] =
    lots.filter(lot => lot.komoditasId == komoditasId && lot.sisaKg > 0.0)

  def stokDariLot(lots: List[Lot], komoditasId: String): Double =
    lotKomoditas(lots, komoditasId).foldLeft(0.0)((total, lot) => total + lot.sisaKg)

  /** Habis = 0 kg; Menipis = di bawah stok minimum komoditas; Aman = sisanya. */
  def tentukanStatus(stokKg: Double, minimumKg: Double): StatusStok =
    if stokKg <= 0.0 then StatusStok.Habis
    else if stokKg < minimumKg then StatusStok.Menipis
    else StatusStok.Aman

  def nilaiPersediaan(lots: List[Lot]): Double =
    lots.filter(_.sisaKg > 0.0).foldLeft(0.0)((total, lot) => total + lot.sisaKg * lot.hppPerKg)

  def ringkasStok(komoditas: List[Komoditas], lots: List[Lot]): List[RingkasanStok] =
    komoditas.map { item =>
      val stok = stokDariLot(lots, item.id)
      RingkasanStok(
        komoditas = item,
        stokKg = stok,
        hppKg = ProcurementLogic.hppRataRataLot(lots, item.id),
        status = tentukanStatus(stok, item.stokMinimumKg)
      )
    }

  /** Higher-order function: predikat ditentukan pemanggil. */
  def cariKomoditas(
      ringkasan: List[RingkasanStok],
      predikat: RingkasanStok => Boolean
  ): List[RingkasanStok] =
    ringkasan.filter(predikat)

  def predikatCari(kataKunci: String, status: Option[StatusStok]): RingkasanStok => Boolean =
    val kunci = kataKunci.trim.toLowerCase
    baris =>
      val cocokTeks =
        kunci.isEmpty ||
          baris.komoditas.nama.toLowerCase.contains(kunci) ||
          baris.komoditas.id.toLowerCase.contains(kunci) ||
          baris.komoditas.kategori.toLowerCase.contains(kunci)
      val cocokStatus = status.forall(_ == baris.status)
      cocokTeks && cocokStatus

  def lotFifo(lots: List[Lot], komoditasId: String): List[Lot] =
    lotKomoditas(lots, komoditasId).sortBy(lot => (lot.tanggalMasuk, lot.id))

  def lotAktifFifo(lots: List[Lot], komoditasId: String): List[Lot] =
    lotFifo(lots, komoditasId).filter(_.sisaKg > 0.0)

  /** Saran jumlah pembelian untuk kembali ke dua kali stok minimum.
    *
    * Dibulatkan ke atas per 10 kg agar mudah dipesan ke pemasok. Hanya
    * komoditas yang berstatus Menipis/Habis yang masuk daftar.
    */
  def rekomendasiRestock(ringkasan: List[RingkasanStok]): List[RekomendasiRestock] =
    val peringkat = Map(StatusStok.Habis -> 0, StatusStok.Menipis -> 1, StatusStok.Aman -> 2)
    ringkasan
      .filterNot(_.status == StatusStok.Aman)
      .map { baris =>
        val minimum = math.max(baris.komoditas.stokMinimumKg, 1.0)
        val target = minimum * 2.0
        val selisih = math.max(0.0, target - baris.stokKg)
        RekomendasiRestock(
          komoditasId = baris.komoditas.id,
          nama = baris.komoditas.nama,
          stokKg = baris.stokKg,
          minimumKg = minimum,
          targetKg = target,
          saranKg = math.ceil(selisih / 10.0) * 10.0,
          status = baris.status
        )
      }
      .sortBy(rekomendasi => (peringkat(rekomendasi.status), rekomendasi.stokKg))

final case class RekomendasiRestock(
    komoditasId: String,
    nama: String,
    stokKg: Double,
    minimumKg: Double,
    targetKg: Double,
    saranKg: Double,
    status: StatusStok
)
