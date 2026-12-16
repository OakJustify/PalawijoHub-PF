package palawijohub.domain

/** Kegagalan domain yang disengaja. Pemanggil wajib menanganinya lewat
  * pattern matching; tidak ada exception untuk kesalahan bisnis.
  *
  * Kode dipakai lapisan HTTP untuk memilih status response:
  *   - TakOtorisasi   -> 401
  *   - Dilarang       -> 403
  *   - TidakDitemukan -> 404
  *   - Validasi       -> 400
  *   - Konflik        -> 409
  *   - Penyimpanan    -> 500
  */
enum GalatDomain:
  case TakOtorisasi(alasan: String)
  case Dilarang(alasan: String)
  case TidakDitemukan(alasan: String)
  case Validasi(alasan: String)
  case Konflik(alasan: String)
  case Penyimpanan(alasan: String)

  def pesan: String = this match
    case TakOtorisasi(alasan)   => alasan
    case Dilarang(alasan)       => alasan
    case TidakDitemukan(alasan) => alasan
    case Validasi(alasan)       => alasan
    case Konflik(alasan)        => alasan
    case Penyimpanan(alasan)    => alasan

  def kode: String = this match
    case TakOtorisasi(_)   => "tak_terotorisasi"
    case Dilarang(_)       => "dilarang"
    case TidakDitemukan(_) => "tidak_ditemukan"
    case Validasi(_)       => "validasi"
    case Konflik(_)        => "konflik"
    case Penyimpanan(_)    => "penyimpanan"
