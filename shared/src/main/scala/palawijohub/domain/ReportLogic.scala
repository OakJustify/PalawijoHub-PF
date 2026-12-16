package palawijohub.domain

/** Laporan lintas modul (F5): aset, omzet, laba, margin per komoditas,
  * rekomendasi restock, dan ringkasan aktivitas. Pesanan Dibatalkan tetap
  * tersimpan sebagai catatan tetapi dikecualikan dari seluruh laporan.
  */
object ReportLogic:

  final case class OmzetKomoditas(nama: String, bruto: Double, diskon: Double)

  /** Kinerja satu komoditas. Diskon dan biaya karung dialokasikan
    * proporsional agar totalnya tetap sama dengan laba pesanan.
    */
  final case class KinerjaKomoditas(
      komoditasId: String,
      nama: String,
      qtyKg: Double,
      omzetBruto: Double,
      diskon: Double,
      hpp: Double,
      biayaKemasan: Double,
      laba: Double,
      marginPersen: Double
  )

  final case class DataDashboard(
      rekap: Rekap,
      lotAktif: Int,
      jumlahPesanan: Int,
      omzet: List[OmzetKomoditas],
      stokMenipis: List[RingkasanStok],
      kekurangan: List[KekuranganItem],
      menungguPengadaan: List[Pesanan],
      menungguKemas: List[Pesanan],
      restock: List[RekomendasiRestock],
      kinerja: List[KinerjaKomoditas],
      aktivitas: List[Transaksi]
  )

  private val sah: Pesanan => Boolean = _.status != StatusPesanan.Dibatalkan

  def totalAset(lots: List[Lot]): Double = InventoryLogic.nilaiPersediaan(lots)

  def rekapLaporan(state: AppState): Rekap =
    val ringkasan = InventoryLogic.ringkasStok(state.komoditas, state.lots)
    val pesananSah = state.pesanan.filter(sah)
    Rekap(
      totalAset = totalAset(state.lots),
      omzet = pesananSah.foldLeft(0.0)((total, pesanan) => total + pesanan.subtotal - pesanan.diskon),
      laba = pesananSah.foldLeft(0.0)((total, pesanan) => total + pesanan.laba),
      stokMenipis = ringkasan.count(_.status != StatusStok.Aman),
      pesananMenunggu = pesananSah.count(_.status == StatusPesanan.Menunggu),
      menungguPengadaan = state.pesanan.count(_.status == StatusPesanan.MenungguPengadaan)
    )

  def omzetPerKomoditas(pesanan: List[Pesanan]): List[(String, Double)] =
    pesanan
      .filter(sah)
      .flatMap(_.items)
      .groupBy(_.komoditasId)
      .map { case (komoditasId, items) =>
        (komoditasId, items.foldLeft(0.0)((total, item) => total + item.qtyKg * item.hargaPerKg))
      }
      .toList
      .sortBy { case (_, nilai) => -nilai }

  def diskonPerKomoditas(pesanan: List[Pesanan]): List[(String, Double)] =
    pesanan
      .filter(p => sah(p) && p.diskon > 0.0)
      .flatMap { order =>
        val subtotal = order.items.foldLeft(0.0)((total, item) => total + item.qtyKg * item.hargaPerKg)
        order.items.map { item =>
          val porsi = if subtotal <= 0.0 then 0.0 else item.qtyKg * item.hargaPerKg / subtotal
          (item.komoditasId, order.diskon * porsi)
        }
      }
      .groupBy(_._1)
      .map { case (komoditasId, daftar) => (komoditasId, daftar.foldLeft(0.0)(_ + _._2)) }
      .toList

  def kinerjaPerKomoditas(pesanan: List[Pesanan], katalog: List[Komoditas]): List[KinerjaKomoditas] =
    val nama = katalog.map(item => item.id -> item.nama).toMap

    pesanan
      .filter(sah)
      .flatMap { order =>
        val subtotal = order.items.foldLeft(0.0)((total, item) => total + item.qtyKg * item.hargaPerKg)
        val totalKarung = order.kemasan.map(_.jumlahKarung).sum
        order.items.map { item =>
          val bruto = item.qtyKg * item.hargaPerKg
          val porsiDiskon = if subtotal <= 0.0 then 0.0 else order.diskon * bruto / subtotal
          val karung = order.kemasan.find(_.komoditasId == item.komoditasId).map(_.jumlahKarung).getOrElse(0)
          val porsiKemasan =
            if totalKarung <= 0 then 0.0 else order.biayaKemasan * karung / totalKarung
          (item.komoditasId, item.qtyKg, bruto, porsiDiskon, item.qtyKg * item.hppPerKg, porsiKemasan)
        }
      }
      .groupBy(_._1)
      .map { case (komoditasId, baris) =>
        val qty = baris.foldLeft(0.0)(_ + _._2)
        val bruto = baris.foldLeft(0.0)(_ + _._3)
        val diskon = baris.foldLeft(0.0)(_ + _._4)
        val hpp = baris.foldLeft(0.0)(_ + _._5)
        val kemasan = baris.foldLeft(0.0)(_ + _._6)
        val laba = bruto - diskon - hpp - kemasan
        val neto = bruto - diskon
        val margin = if neto <= 0.0 then 0.0 else laba / neto * 100.0
        KinerjaKomoditas(
          komoditasId = komoditasId,
          nama = nama.getOrElse(komoditasId, komoditasId),
          qtyKg = qty,
          omzetBruto = bruto,
          diskon = diskon,
          hpp = hpp,
          biayaKemasan = kemasan,
          laba = laba,
          marginPersen = margin
        )
      }
      .toList
      .sortBy(kinerja => -kinerja.laba)

  def susunDashboard(state: AppState): DataDashboard =
    val ringkasan = InventoryLogic.ringkasStok(state.komoditas, state.lots)
    val pesananSah = state.pesanan.filter(sah)
    val bruto = omzetPerKomoditas(state.pesanan).toMap
    val diskon = diskonPerKomoditas(state.pesanan).toMap
    val omzet = bruto.keys.toList
      .map { id =>
        val nama = state.komoditas.find(_.id == id).map(_.nama).getOrElse(id)
        OmzetKomoditas(nama, bruto.getOrElse(id, 0.0), diskon.getOrElse(id, 0.0))
      }
      .sortBy(item => -item.bruto)
    DataDashboard(
      rekap = rekapLaporan(state),
      lotAktif = state.lots.count(_.sisaKg > 0.0),
      jumlahPesanan = pesananSah.size,
      omzet = omzet,
      stokMenipis = ringkasan.filter(_.status != StatusStok.Aman),
      kekurangan = SalesLogic.hitungKekurangan(state),
      menungguPengadaan = state.pesanan.filter(_.status == StatusPesanan.MenungguPengadaan).sortBy(p => (p.tanggal, p.id)),
      menungguKemas = pesananSah.filter(_.status == StatusPesanan.Menunggu).sortBy(p => (p.tanggal, p.id)),
      restock = InventoryLogic.rekomendasiRestock(ringkasan),
      kinerja = kinerjaPerKomoditas(state.pesanan, state.komoditas),
      aktivitas = HistoryLogic
        .gabungRiwayat(state.pengadaan, state.pesanan, state.komoditas, Format.angka)
        .take(6)
    )
