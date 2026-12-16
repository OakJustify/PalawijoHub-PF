package palawijohub.domain

import upickle.default.{ReadWriter, readwriter}

/** Peran aktor sistem: pengguna (pemilik toko offline) dan admin (pemilik
  * stok sekaligus perantara pemasok).
  */
enum Peran:
  case Pengguna, Admin

object Peran:
  given ReadWriter[Peran] =
    readwriter[String].bimap[Peran](_.toString, teks => Peran.values.find(_.toString == teks).getOrElse(Peran.Pengguna))

/** Akun yang tampil di antarmuka. Hash kata sandi tidak pernah keluar dari
  * backend, sehingga tidak menjadi bagian dari model ini.
  */
final case class Pengguna(id: Long, email: String, nama: String, peran: Peran) derives ReadWriter

/** Katalog komoditas palawija.
  *
  * HPP tidak disimpan di sini: nilainya selalu diturunkan dari lot yang masih
  * bersisa, sehingga katalog, nilai aset, dan laba tidak dapat saling
  * menyimpang.
  */
final case class Komoditas(
    id: String,
    nama: String,
    kategori: String,
    hargaJualPerKg: Double,
    stokMinimumKg: Double
) derives ReadWriter

/** Satu batch stok masuk. `sisaKg` adalah stok lot saat ini. */
final case class Lot(
    id: String,
    komoditasId: String,
    qtyMasukKg: Double,
    sisaKg: Double,
    hppPerKg: Double,
    tanggalMasuk: String,
    pengadaanId: Option[String]
) derives ReadWriter

final case class RingkasanStok(
    komoditas: Komoditas,
    stokKg: Double,
    hppKg: Double,
    status: StatusStok
) derives ReadWriter

final case class Pengadaan(
    id: String,
    komoditasId: String,
    qtyKg: Double,
    hargaBeliPerKg: Double,
    tanggal: String,
    sumber: String
) derives ReadWriter

/** Harga dibekukan saat checkout supaya laporan historis tidak berubah.
  * Untuk pesanan yang masih Menunggu Pengadaan, `hppPerKg` bernilai nol
  * karena lot yang benar-benar terpakai belum diketahui.
  */
final case class ItemPesanan(
    komoditasId: String,
    qtyKg: Double,
    hargaPerKg: Double,
    hppPerKg: Double
) derives ReadWriter

final case class Alokasi(lotId: String, qtyKg: Double, hppPerKg: Double) derives ReadWriter

/** `jumlahKarung` = karung penuh + satu karung sisa (bila ada sisa). */
final case class Kemasan(komoditasId: String, jumlahKarung: Int, sisaKg: Double)
    derives ReadWriter

/** Alur status: Menunggu Pengadaan -> Menunggu -> Dikemas -> Selesai.
  * `Dibatalkan` hanya dapat dicapai dari Menunggu Pengadaan dan tetap
  * disimpan sebagai catatan (dikecualikan dari laporan).
  */
final case class Pesanan(
    id: String,
    tanggal: String,
    userId: Long,
    pelanggan: String,
    items: List[ItemPesanan],
    kemasan: List[Kemasan],
    status: StatusPesanan,
    subtotal: Double,
    diskon: Double,
    biayaKemasan: Double,
    laba: Double
) derives ReadWriter

/** Kekurangan satu komoditas: dipakai pada checkout (permintaan keranjang
  * dibandingkan stok) dan pada daftar kekurangan admin (seluruh pesanan yang
  * menunggu pengadaan dibandingkan stok).
  */
final case class KekuranganItem(
    komoditasId: String,
    nama: String,
    dimintaKg: Double,
    tersediaKg: Double,
    kekuranganKg: Double
) derives ReadWriter

/** Satu baris buku besar stok. `qtyKg` selalu positif; arahnya ditentukan
  * oleh `jenis`.
  */
final case class MutasiStok(
    id: Long,
    tanggal: String,
    jenis: JenisMutasi,
    komoditasId: String,
    lotId: String,
    qtyKg: Double,
    referensi: String
) derives ReadWriter

final case class Transaksi(
    tanggal: String,
    jenis: String,
    ringkasan: String,
    nilai: Double
) derives ReadWriter

final case class Rekap(
    totalAset: Double,
    omzet: Double,
    laba: Double,
    stokMenipis: Int,
    pesananMenunggu: Int,
    menungguPengadaan: Int
) derives ReadWriter

final case class Pengaturan(
    kapasitasKarung: Double = 50.0,
    biayaKarung: Double = 2500.0
) derives ReadWriter

/** Seluruh data bisnis. Satu-satunya nilai yang berubah saat aplikasi
  * berjalan; setiap perubahan menghasilkan salinan baru.
  */
final case class AppState(
    komoditas: List[Komoditas],
    lots: List[Lot],
    pengadaan: List[Pengadaan],
    pesanan: List[Pesanan],
    mutasi: List[MutasiStok],
    pengaturan: Pengaturan = Pengaturan()
) derives ReadWriter

enum StatusStok:
  case Habis, Menipis, Aman

object StatusStok:
  given ReadWriter[StatusStok] =
    readwriter[String].bimap[StatusStok](
      _.toString,
      teks => StatusStok.values.find(_.toString == teks).getOrElse(StatusStok.Habis)
    )

enum StatusPesanan:
  case MenungguPengadaan, Menunggu, Dikemas, Selesai, Dibatalkan

object StatusPesanan:
  given ReadWriter[StatusPesanan] =
    readwriter[String].bimap[StatusPesanan](
      _.toString,
      teks => StatusPesanan.values.find(_.toString == teks).getOrElse(StatusPesanan.MenungguPengadaan)
    )

enum JenisMutasi:
  case Masuk, Keluar

  def delta(qtyKg: Double): Double = this match
    case Masuk  => qtyKg
    case Keluar => -qtyKg

object JenisMutasi:
  given ReadWriter[JenisMutasi] =
    readwriter[String].bimap[JenisMutasi](
      _.toString,
      teks => JenisMutasi.values.find(_.toString == teks).getOrElse(JenisMutasi.Masuk)
    )
