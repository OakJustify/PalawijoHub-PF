package palawijohub.domain

/** Riwayat lintas modul (F6) dan Kartu Stok per komoditas.
  *
  * Kartu stok menurunkan saldo berjalan dari mutasi; tidak menyimpan saldo
  * terpisah, sehingga tidak mungkin berbeda dengan buku besar.
  */
object HistoryLogic:

  final case class BarisKartu(mutasi: MutasiStok, saldoSetelah: Double)

  def kartuStok(mutasi: List[MutasiStok], komoditasId: String): List[BarisKartu] =
    mutasi
      .filter(_.komoditasId == komoditasId)
      .sortBy(item => (item.tanggal, item.id))
      .foldLeft((0.0, List.empty[BarisKartu])) { case ((saldo, hasil), item) =>
        val saldoBaru = saldo + item.jenis.delta(item.qtyKg)
        (saldoBaru, hasil :+ BarisKartu(item, saldoBaru))
      }
      ._2

  def totalMasuk(mutasi: List[MutasiStok], komoditasId: String): Double =
    mutasi
      .filter(item => item.komoditasId == komoditasId && item.jenis == JenisMutasi.Masuk)
      .foldLeft(0.0)((total, item) => total + item.qtyKg)

  def totalKeluar(mutasi: List[MutasiStok], komoditasId: String): Double =
    mutasi
      .filter(item => item.komoditasId == komoditasId && item.jenis == JenisMutasi.Keluar)
      .foldLeft(0.0)((total, item) => total + item.qtyKg)

  /** Riwayat transaksi diturunkan dari pengadaan + pesanan, bukan tabel
    * terpisah. `formatAngka` adalah fungsi yang dioper pemanggil.
    */
  def gabungRiwayat(
      pengadaan: List[Pengadaan],
      pesanan: List[Pesanan],
      katalog: List[Komoditas],
      formatAngka: Double => String,
      jenis: Option[String] = None
  ): List[Transaksi] =
    val nama = katalog.map(item => item.id -> item.nama).toMap
    val dariPengadaan = pengadaan.map { p =>
      Transaksi(
        tanggal = p.tanggal,
        jenis = "Pengadaan",
        ringkasan =
          s"${p.id} - ${nama.getOrElse(p.komoditasId, p.komoditasId)} ${formatAngka(p.qtyKg)} kg " +
            s"@${formatAngka(p.hargaBeliPerKg)}, ${p.sumber}",
        nilai = p.qtyKg * p.hargaBeliPerKg
      )
    }
    val dariPenjualan = pesanan.filterNot(_.status == StatusPesanan.Dibatalkan).map { order =>
      val rincian = order.items
        .map(item => s"${formatAngka(item.qtyKg)} kg ${nama.getOrElse(item.komoditasId, item.komoditasId)}")
        .mkString(" + ")
      val totalKg = order.items.foldLeft(0.0)((total, item) => total + item.qtyKg)
      val labelDiskon = SalesLogic.aturanBerlaku(totalKg) match
        case Some(aturan) if order.diskon > 0.0 => s", diskon ${formatAngka(aturan.persen)}%"
        case _                                  => ""
      Transaksi(
        tanggal = order.tanggal,
        jenis = "Penjualan",
        ringkasan = s"${order.id} - ${order.pelanggan} - $rincian$labelDiskon",
        nilai = order.subtotal - order.diskon
      )
    }
    (dariPengadaan ++ dariPenjualan)
      .filter(transaksi => jenis.forall(_ == transaksi.jenis))
      .sortBy(_.tanggal)(using Ordering[String].reverse)
