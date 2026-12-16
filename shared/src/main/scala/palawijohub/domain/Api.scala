package palawijohub.domain

import upickle.default.ReadWriter

/** Kontrak JSON antara Scala.js dan Cask (Tabel 3 artikel). Semua tipe di
  * sini adalah data, bukan perilaku; perubahannya harus disepakati kedua
  * sisi. Tampilan pengguna sengaja tidak memuat HPP, lot, maupun laba.
  */
object Api:

  // ---------------------------------------------------------------------------
  // Autentikasi
  // ---------------------------------------------------------------------------

  final case class DaftarRequest(nama: String, email: String, sandi: String) derives ReadWriter
  final case class MasukRequest(email: String, sandi: String) derives ReadWriter

  /** Hasil pendaftaran/login: identitas akun tanpa hash kata sandi. */
  final case class SesiInfo(pengguna: Pengguna, tanggalServer: String) derives ReadWriter

  // ---------------------------------------------------------------------------
  // Tampilan pengguna (tanpa HPP, lot, dan laba)
  // ---------------------------------------------------------------------------

  final case class ItemKatalog(komoditas: Komoditas, stokKg: Double, status: StatusStok)
      derives ReadWriter

  final case class Katalog(items: List[ItemKatalog], tanggalServer: String) derives ReadWriter

  final case class ItemPesananUser(komoditasId: String, nama: String, qtyKg: Double, hargaPerKg: Double)
      derives ReadWriter

  final case class PesananUser(
      id: String,
      tanggal: String,
      status: StatusPesanan,
      items: List[ItemPesananUser],
      subtotal: Double,
      diskon: Double
  ) derives ReadWriter

  // ---------------------------------------------------------------------------
  // Checkout
  // ---------------------------------------------------------------------------

  final case class ItemPermintaan(komoditasId: String, qtyKg: Double) derives ReadWriter

  /** `kebijakan` = "ask" (periksa, tolak bila kurang) atau "wait" (terima
    * sebagai Menunggu Pengadaan bila kurang).
    */
  final case class CheckoutRequest(items: List[ItemPermintaan], kebijakan: String) derives ReadWriter

  final case class CheckoutResponse(
      status: String, // "dibuat" | "kurang"
      pesanan: Option[PesananUser],
      kekurangan: List[KekuranganItem],
      message: String
  ) derives ReadWriter

  // ---------------------------------------------------------------------------
  // Tampilan admin (data pengelolaan lengkap)
  // ---------------------------------------------------------------------------

  final case class AdminSnapshot(
      state: AppState,
      pengguna: List[Pengguna],
      tanggalServer: String
  ) derives ReadWriter

  final case class PengadaanRequest(
      komoditasId: String,
      qtyKg: Double,
      hargaBeliPerKg: Double,
      sumber: String
  ) derives ReadWriter

  final case class KomoditasRequest(hargaJualPerKg: Double, stokMinimumKg: Double) derives ReadWriter

  final case class StatusRequest(status: StatusPesanan) derives ReadWriter

  final case class PesanResponse(message: String) derives ReadWriter

  final case class ApiError(kode: String, pesan: String) derives ReadWriter

  final case class HealthResponse(status: String, tanggal: String) derives ReadWriter
