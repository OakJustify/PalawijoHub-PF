# PalawijoHub v4

Implementasi pasar daring palawija untuk **pemilik toko offline** (pengguna) dengan **admin** sebagai pemilik stok sekaligus perantara pemasok, sesuai artikel rancangan PalawijoHub (Scala 3). Fitur utama:

- **Login wajib** untuk seluruh fitur bisnis (katalog, checkout, pesanan, admin); `/api/health` dan aset statis tetap terbuka. pendaftaran selalu membuat akun peran pengguna.
- **Etalase pengguna**: katalog harga + stok tersedia (tanpa HPP/lot/laba), pencarian & filter kategori, keranjang, checkout, dan **Pesanan Saya**.
- **Checkout atomik** dengan kebijakan `ask`/`wait`: stok kurang → daftar kekurangan per item + pilihan **Tunggu pengadaan** (pesanan berstatus *Menunggu Pengadaan*, harga & diskon dibekukan, stok belum dipotong) atau **Batalkan**.
- **Admin**: Dashboard (aset, omzet, laba, stok menipis, kekurangan, kinerja), Inventaris (stok & lot, harga jual, stok minimum, kartu stok), Pengadaan (lot masuk + HPP tertimbang + sumber pemasok), Pesanan (daftar kekurangan F3 + tombol **Proses** dengan alokasi FIFO), Pengemasan (karung 50 kg, Rp2.500/karung), Riwayat, dan **Reset data demo**.
- **Ketekalan**: stok & HPP katalog diturunkan dari lot, mutasi per lot, alokasi FIFO tercatat di `lot_allocations`, pesanan dibatalkan tetap tersimpan tapi dikecualikan dari laporan.

## Prasyarat

- JDK 21 (Temurin) di `~/.local/lib/jvm/current`
- [scala-cli](https://scala-cli.virtuslab.org) di `~/.local/bin`

## Menjalankan

```bash
scripts/run.sh            # build Scala.js lalu jalankan server
# buka http://127.0.0.1:8080
```

Variabel: `PORT` (bawaan 8080), `HOST` (bawaan 0.0.0.0), `PALAWijoHUB_DB` (bawaan `data/palawijohub.db`).

## Akun demo

| Peran | Email | Kata sandi |
|-------|-------|------------|
| Admin | `admin@palawijohub.id` | `admin123` |
| Pengguna | `toko@palawijohub.id` | `toko123` |

Registrasi akun baru selalu berperan pengguna. Reset data demo (khusus admin) mengembalikan data bisnis ke simulasi awal dan **tidak** menghapus akun/sesi.

## Pengujian

```bash
scripts/test.sh           # unit + integrasi + hak akses (munit)
scripts/smoke.sh          # uji alur API lewat Deno; dilewati bila Deno tidak ada
```

## Struktur

```
shared/   model, logika murni (domain), kontrak API, State MVU, Renderer HTML
backend/  Cask: endpoint, PBKDF2 + sesi, SQLite (JDBC)
frontend/ Scala.js: adaptor DOM/fetch/hash
tests/    munit (JVM) + smoke jsdom
scripts/  build.sh, run.sh, test.sh, smoke.sh
docs/     artikel rancangan + dokumen implementasi
```
