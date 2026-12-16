package palawijohub.backend

import palawijohub.domain.*

/** Pemetaan murni dari AppState ke tampilan per peran. Tampilan pengguna
  * sengaja tidak memuat HPP, lot, maupun laba (artikel 3.1).
  */
object Tampilan:

  def itemKatalog(state: AppState): List[Api.ItemKatalog] =
    InventoryLogic.ringkasStok(state.komoditas, state.lots).map(baris =>
      Api.ItemKatalog(baris.komoditas, baris.stokKg, baris.status)
    )

  def katalog(state: AppState, tanggalServer: String): Api.Katalog =
    Api.Katalog(itemKatalog(state), tanggalServer)

  def pesananUser(state: AppState, pesanan: Pesanan): Api.PesananUser =
    val nama = state.komoditas.map(item => item.id -> item.nama).toMap
    Api.PesananUser(
      id = pesanan.id,
      tanggal = pesanan.tanggal,
      status = pesanan.status,
      items = pesanan.items.map(item =>
        Api.ItemPesananUser(
          komoditasId = item.komoditasId,
          nama = nama.getOrElse(item.komoditasId, item.komoditasId),
          qtyKg = item.qtyKg,
          hargaPerKg = item.hargaPerKg
        )
      ),
      subtotal = pesanan.subtotal,
      diskon = pesanan.diskon
    )
