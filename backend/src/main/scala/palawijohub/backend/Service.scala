package palawijohub.backend

import palawijohub.domain.*

/** Orkestrasi dengan kontrol akses berbasis peran: identitas ditentukan dari
  * sesi server (bukan isi permintaan), dan setiap layanan memeriksa peran
  * pemanggil sebelum menyentuh repository.
  */
final class Service(repo: Repository):

  private def wajibMasuk(pemanggil: Option[Pengguna]): Either[GalatDomain, Pengguna] =
    pemanggil.toRight(GalatDomain.TakOtorisasi("Anda harus masuk terlebih dahulu."))

  private def wajibPeran(pemanggil: Option[Pengguna], peran: Peran): Either[GalatDomain, Pengguna] =
    wajibMasuk(pemanggil).flatMap { pengguna =>
      if pengguna.peran == peran then Right(pengguna)
      else if peran == Peran.Admin then
        Left(GalatDomain.Dilarang("Fitur ini hanya untuk admin."))
      else Left(GalatDomain.Dilarang("Fitur ini hanya untuk pengguna toko."))
    }

  // ---------------------------------------------------------------------------
  // Autentikasi
  // ---------------------------------------------------------------------------

  def daftar(req: Api.DaftarRequest): Either[GalatDomain, Api.SesiInfo] =
    val nama = req.nama.trim
    val email = req.email.trim.toLowerCase
    if nama.length < 2 || nama.length > 80 then
      Left(GalatDomain.Validasi("Nama toko wajib diisi (2-80 karakter)."))
    else if !Auth.emailValid(email) then
      Left(GalatDomain.Validasi("Format email tidak valid."))
    else if req.sandi.length < 6 then
      Left(GalatDomain.Validasi("Kata sandi minimal 6 karakter."))
    else
      repo
        .buatPengguna(email, nama, Auth.hashSandi(req.sandi))
        .map(pengguna => Api.SesiInfo(pengguna, Database.hariIni))

  def masuk(req: Api.MasukRequest): Either[GalatDomain, Api.SesiInfo] =
    repo.penggunaDariEmail(req.email) match
      case None => Left(GalatDomain.Validasi("Email atau kata sandi salah."))
      case Some((pengguna, hash)) =>
        if Auth.verifikasiSandi(req.sandi, hash) then
          Right(Api.SesiInfo(pengguna, Database.hariIni))
        else Left(GalatDomain.Validasi("Email atau kata sandi salah."))

  def keluar(token: String): Either[GalatDomain, Unit] =
    repo.hapusSesi(token)
    Right(())

  // ---------------------------------------------------------------------------
  // Permukaan pengguna
  // ---------------------------------------------------------------------------

  /** Katalog boleh dilihat kedua peran (Tabel 1), tetapi tetap wajib masuk. */
  def katalog(pemanggil: Option[Pengguna]): Either[GalatDomain, Api.Katalog] =
    wajibMasuk(pemanggil).flatMap { _ =>
      repo.snapshot().map(state => Tampilan.katalog(state, Database.hariIni))
    }

  def pesananSaya(pemanggil: Option[Pengguna]): Either[GalatDomain, List[Api.PesananUser]] =
    wajibPeran(pemanggil, Peran.Pengguna).flatMap { pengguna =>
      repo.snapshot().map { state =>
        state.pesanan
          .filter(_.userId == pengguna.id)
          .sortBy(pesanan => (pesanan.tanggal, pesanan.id))
          .reverse
          .map(pesanan => Tampilan.pesananUser(state, pesanan))
      }
    }

  def checkout(pemanggil: Option[Pengguna], req: Api.CheckoutRequest): Either[GalatDomain, Api.CheckoutResponse] =
    wajibPeran(pemanggil, Peran.Pengguna).flatMap { pengguna =>
      repo.checkout(pengguna.id, pengguna.nama, req.items, req.kebijakan, Database.hariIni)
    }

  def batalkan(pemanggil: Option[Pengguna], pesananId: String): Either[GalatDomain, Api.PesanResponse] =
    wajibMasuk(pemanggil).flatMap { pengguna =>
      repo.batalkan(pengguna, pesananId).map { pesanan =>
        Api.PesanResponse(s"Pesanan ${pesanan.id} dibatalkan.")
      }
    }

  // ---------------------------------------------------------------------------
  // Permukaan admin
  // ---------------------------------------------------------------------------

  def adminState(pemanggil: Option[Pengguna]): Either[GalatDomain, Api.AdminSnapshot] =
    wajibPeran(pemanggil, Peran.Admin).flatMap { _ =>
      repo.snapshot().map(state => Api.AdminSnapshot(state, repo.penggunaSemua(), Database.hariIni))
    }

  def kekurangan(pemanggil: Option[Pengguna]): Either[GalatDomain, List[KekuranganItem]] =
    wajibPeran(pemanggil, Peran.Admin).flatMap { _ =>
      repo.snapshot().map(state => SalesLogic.hitungKekurangan(state))
    }

  def catatPengadaan(pemanggil: Option[Pengguna], req: Api.PengadaanRequest): Either[GalatDomain, Api.PesanResponse] =
    wajibPeran(pemanggil, Peran.Admin).flatMap { _ =>
      repo
        .catatPengadaan(req.komoditasId, req.qtyKg, req.hargaBeliPerKg, req.sumber, Database.hariIni)
        .map { hasil =>
          Api.PesanResponse(
            s"${hasil.pengadaanId} dicatat: lot ${hasil.lotId}, stok " +
              s"${Format.angka(hasil.stokSebelum)} -> ${Format.angka(hasil.stokSesudah)} kg, " +
              s"HPP ${Format.angka(hasil.hppSebelum)} -> ${Format.angka(hasil.hppSesudah)}."
          )
        }
    }

  def perbaruiKomoditas(
      pemanggil: Option[Pengguna],
      komoditasId: String,
      req: Api.KomoditasRequest
  ): Either[GalatDomain, Api.PesanResponse] =
    wajibPeran(pemanggil, Peran.Admin).flatMap { _ =>
      repo.perbaruiKomoditas(komoditasId, req.hargaJualPerKg, req.stokMinimumKg).map { komoditas =>
        Api.PesanResponse(
          s"Katalog ${komoditas.nama} disimpan: harga ${Format.rupiah(komoditas.hargaJualPerKg)}/kg, " +
            s"stok minimum ${Format.angka(komoditas.stokMinimumKg)} kg."
        )
      }
    }

  def prosesPesanan(pemanggil: Option[Pengguna], pesananId: String): Either[GalatDomain, Api.PesanResponse] =
    wajibPeran(pemanggil, Peran.Admin).flatMap { _ =>
      repo.prosesPesanan(pesananId, Database.hariIni).map { pesanan =>
        Api.PesanResponse(
          s"Pesanan ${pesanan.id} diproses: stok dipotong FIFO, status kini ${pesanan.status}."
        )
      }
    }

  def ubahStatus(
      pemanggil: Option[Pengguna],
      pesananId: String,
      status: StatusPesanan
  ): Either[GalatDomain, Api.PesanResponse] =
    wajibPeran(pemanggil, Peran.Admin).flatMap { _ =>
      repo.ubahStatus(pesananId, status).map { pesanan =>
        Api.PesanResponse(s"Pesanan ${pesanan.id} kini berstatus ${pesanan.status}.")
      }
    }

  def reset(pemanggil: Option[Pengguna]): Either[GalatDomain, Api.PesanResponse] =
    wajibPeran(pemanggil, Peran.Admin).flatMap { _ =>
      repo.reset().map { _ =>
        Api.PesanResponse("Data bisnis dikembalikan ke simulasi awal. Akun dan sesi tidak berubah.")
      }
    }
