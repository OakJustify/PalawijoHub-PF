# Implementasi PalawijoHub v4

Implementasi ini melanjutkan artikel rancangan (tahap "implementasi dan pengujian" pada bagian 4.9) dengan Scala 3, Cask, SQLite, dan Scala.js. Logika bisnis ditulis sebagai fungsi murni di `shared`, sehingga dipakai bersama server dan peramban.

## 1. Struktur program

| Lapisan | Folder | Isi |
|---------|--------|-----|
| Model + logika murni | `shared/src/main/scala/palawijohub/domain` | case class, enum, dan fungsi murni (24 fungsi Lampiran A ditambah fungsi bantu implementasi) |
| Antarmuka MVU | `shared/src/main/scala/palawijohub/ui` | `State.scala` (Model/Aksi/Efek) dan `Renderer.scala` (HTML murni) |
| Server | `backend/src/main/scala/palawijohub/backend` | `Main` (Cask), `Service` (otorisasi), `Repository` (transaksi), `Database` (SQL), `Auth` (PBKDF2/sesi), `Tampilan` (pemetaan per peran), `Assets` |
| Peramban | `frontend/src/main/scala/palawijohub/frontend` | adaptor DOM/fetch/hash (satu-satunya tempat efek samping UI) |
| Uji | `tests` | `LogicSpec`, `UiStateSpec`, `RendererSpec`, `RepositorySpec`, `AccessSpec`, `browser-smoke.mjs` |

## 2. Endpoint (Tabel 3) → implementasi

| Endpoint | Akses | Handler | Layanan |
|----------|-------|---------|---------|
| `POST /api/register`, `/api/login`, `/api/logout` | tanpa sesi / pengguna | `Main.daftar/masuk/keluar` | `Service.daftar/masuk/keluar`, `Auth.hashSandi/verifikasiSandi` |
| `GET /api/catalog` | pengguna & admin | `Main.katalog` | `Service.katalog` → `Tampilan.katalog` (tanpa HPP/lot) |
| `POST /api/checkout` | pengguna | `Main.checkout` | `Service.checkout` → `Repository.checkout` (`SalesLogic.periksaKetersediaan`, `buatPesanan`, `buatPesananMenunggu`) |
| `GET /api/my-orders` | pengguna | `Main.pesananSaya` | `Service.pesananSaya` (hanya pesanan sendiri) |
| `POST /api/orders/:id/cancel` | pemilik / admin | `Main.batalkan` | `SalesLogic.batalkanPesanan` |
| `GET /api/admin/state` | admin | `Main.adminState` | `Service.adminState` (snapshot penuh + daftar pengguna) |
| `GET /api/admin/shortages` | admin | `Main.adminKekurangan` | `SalesLogic.hitungKekurangan` |
| `POST /api/admin/procurements` | admin | `Main.adminPengadaan` | `ProcurementLogic.catatPengadaan` |
| `PUT /api/admin/commodities/:id` | admin | `Main.adminKomoditas` | `Service.perbaruiKomoditas` → `Repository.perbaruiKomoditas` (validasi) → `Database.simpanKomoditas` |
| `POST /api/admin/orders/:id/process` | admin | `Main.adminProses` | `SalesLogic.prosesPesanan` (validasi atomik + FIFO) |
| `POST /api/admin/orders/:id/status` | admin | `Main.adminStatus` | `PackingLogic.majukanStatus` |
| `POST /api/admin/reset` | admin | `Main.adminReset` | `Database.seedDataAwal` (akun & sesi tetap) |

Tambahan non-artikel: `GET /api/health` (kesiapan server) dan `GET /api/session` (pemulihan sesi dari cookie; 401 bila tidak ada).

## 3. Fungsi murni (24 dari Lampiran A + 6 fungsi bantu) → lokasi

| Fungsi | Lokasi |
|--------|--------|
| `ringkasStok`, `tentukanStatus`, `cariKomoditas`, `predikatCari` | `domain/InventoryLogic.scala` |
| `hppRataRataLot`, `tambahLot`, `catatPengadaan` | `domain/ProcurementLogic.scala` |
| `validasiSemuaItem`, `periksaKetersediaan`, `alokasiFifo`, `hitungSubtotal`, `hitungDiskonVolume`, `buatDiskonVolume`, `hitungLaba`, `kurangiStok`, `hitungKekurangan`, `buatPesanan`, `buatPesananMenunggu`, `prosesPesanan`, `batalkanPesanan` | `domain/SalesLogic.scala` |
| `alokasiKarung`, `kemasanPesanan`, `majukanStatus` | `domain/PackingLogic.scala` |
| `rekapLaporan`, `omzetPerKomoditas`, `susunDashboard` | `domain/ReportLogic.scala` |
| `gabungRiwayat` | `domain/HistoryLogic.scala` |
| `rupiah` | `domain/Format.scala` (fungsi sebagai nilai) |
| `render`, `renderDashboard` | `ui/Renderer.scala` |

Konsep fungsional (Tabel 6): *pure function* (`hitungSubtotal`, `hitungKekurangan`), *immutability* (`AppState.copy`), *first-class function* (`Format.rupiah`, tabel diskon), *lambda* (`filter` lot aktif), *higher-order function* (`cariKomoditas`, `buatDiskonVolume`), *composition* (`ReportLogic.susunDashboard _ andThen renderDashboard`), *chaining* (`flatMap/groupBy/map`), *collection ops* (`map`, `filter`, `foldLeft`, `groupBy`, `flatMap`, `sortBy`, `zipWithIndex`), *rekursi* (`alokasiFifo`, `validasiSemuaItem`, `alokasiKarung`), *galat sebagai nilai* (`Either[GalatDomain, A]`).

## 4. Skema basis data (bagian 4.3)

`users(id, email, nama, peran, sandi_hash, dibuat)`, `sessions(token_hash, user_id, dibuat)`, `commodities`, `procurements`, `lots`, `orders(id, tanggal, user_id, pelanggan, status, subtotal, diskon, biaya_kemasan, laba)`, `order_items` (harga satuan dibekukan), `order_packaging`, `lot_allocations(order_id, komoditas_id, lot_id, qty_kg, hpp_per_kg)` untuk menelusuri HPP per lot, `stock_movements` (buku besar stok), `settings`. Stok dan HPP katalog tidak disimpan sebagai kolom: selalu diturunkan dari `lots`. Nilai dari pengguna selalu lewat prepared statement dan tidak pernah dirangkai menjadi SQL; kueri pembacaan tanpa argumen memakai `Statement`.

## 5. Alur checkout dan penanganan stok kurang

1. Pengguna mengirim keranjang dengan kebijakan `ask`.
2. Server menggabungkan item sejenis, memvalidasi seluruhnya sekaligus, lalu memeriksa ketersediaan (`periksaKetersediaan`).
3. Cukup → dalam satu transaksi: alokasi FIFO, potong stok, hitung diskon/karung/HPP/laba, simpan pesanan `Menunggu`, catat mutasi keluar dan `lot_allocations`.
4. Kurang + `ask` → tidak ada data berubah; server mengembalikan daftar kekurangan per item.
5. Kurang + `wait` → pesanan disimpan `Menunggu Pengadaan` dengan harga satuan, diskon, dan rencana karung yang dibekukan; stok belum dipotong, HPP dan laba masih nol.
6. Batal → tidak ada pesanan dikirim/dibuat.

Admin memproses: daftar kekurangan = kebutuhan seluruh pesanan `Menunggu Pengadaan` per komoditas − stok tersedia. Setelah mencatat pengadaan, tombol **Proses** mengulang validasi atomik; bila cukup, alokasi FIFO dan perhitungan dijalankan dan status menjadi `Menunggu`; bila masih kurang, status tetap `Menunggu Pengadaan` tanpa perubahan stok.

Status: `Menunggu Pengadaan → Menunggu → Dikemas → Selesai`, dan `Dibatalkan` (hanya dari `Menunggu Pengadaan`, tetap tersimpan, dikecualikan dari laporan).

## 6. Keamanan

- Kata sandi di-hash PBKDF2WithHmacSHA256 (salt 16 byte, 120.000 iterasi) memakai pustaka standar JDK.
- Identitas ditentukan server dari cookie sesi (`palawijohub_sesi`, HttpOnly, SameSite=Lax); basis data hanya menyimpan SHA-256 token.
- Peran diperiksa pada setiap permintaan di `Service` (401 tanpa sesi, 403 salah peran).
- Tampilan pengguna tidak pernah memuat HPP, lot, maupun laba (diuji di `AccessSpec`).
- Semua teks dinamis di-escape (`Html.esc`); CSP diset di header HTML.

## 7. Menjalankan dan menguji

```bash
scripts/build.sh          # Scala.js -> backend/src/main/resources/public/app.js
scripts/run.sh            # server http://127.0.0.1:8080
scripts/test.sh           # munit: logika, MVU, perender, integrasi SQLite, hak akses
scripts/smoke.sh          # uji alur API (perlu Deno; jsdom hanya cek lingkungan)
```

Uji integrasi memverifikasi contoh perhitungan Tabel 5: pesanan 60 kg (laba Rp169.000), 180 kg (Rp416.000), dan 300 kg setelah pengadaan 100 kg @Rp12.500 (Rp410.000, sisa lot ketiga 50 kg). Uji konkurensi menjalankan dua checkout bersamaan pada stok yang sama dan memastikan stok tidak pernah negatif.
