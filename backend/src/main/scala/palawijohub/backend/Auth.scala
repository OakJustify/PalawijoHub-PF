package palawijohub.backend

import java.security.{MessageDigest, SecureRandom}
import java.util.Base64
import javax.crypto.SecretKeyFactory
import javax.crypto.spec.PBEKeySpec

/** Hash kata sandi berpengacak (PBKDF2 dari pustaka standar JDK) dan token
  * sesi. Tidak ada pustaka pihak ketiga di sini.
  */
object Auth:

  private val random = new SecureRandom()
  private val iterasiBawaan = 120_000
  private val panjangKunci = 256

  private def turunkan(sandi: String, salt: Array[Byte], iterasi: Int): Array[Byte] =
    val spec = new PBEKeySpec(sandi.toCharArray, salt, iterasi, panjangKunci)
    try SecretKeyFactory.getInstance("PBKDF2WithHmacSHA256").generateSecret(spec).getEncoded
    finally spec.clearPassword()

  /** Hasil: "pbkdf2:<iterasi>:<saltBase64>:<hashBase64>". */
  def hashSandi(sandi: String): String =
    val salt = Array.ofDim[Byte](16)
    random.nextBytes(salt)
    val kunci = turunkan(sandi, salt, iterasiBawaan)
    s"pbkdf2:$iterasiBawaan:${Base64.getEncoder.encodeToString(salt)}:${Base64.getEncoder.encodeToString(kunci)}"

  def verifikasiSandi(sandi: String, hash: String): Boolean =
    hash.split(":") match
      case Array("pbkdf2", iterasi, salt, kunci) =>
        iterasi.toIntOption.filter(_ > 0).exists { iter =>
          try
            val saltB = Base64.getDecoder.decode(salt)
            val kunciLama = Base64.getDecoder.decode(kunci)
            MessageDigest.isEqual(kunciLama, turunkan(sandi, saltB, iter))
          catch case _: Throwable => false
        }
      case _ => false

  /** Token sesi acak; basis data hanya menyimpan SHA-256-nya. */
  def tokenBaru(): String =
    val bytes = Array.ofDim[Byte](32)
    random.nextBytes(bytes)
    bytes.map(b => f"$b%02x").mkString

  def sha256Hex(teks: String): String =
    val digest = MessageDigest.getInstance("SHA-256").digest(teks.getBytes("UTF-8"))
    digest.map(b => f"$b%02x").mkString

  def emailValid(teks: String): Boolean =
    teks.matches("""^[^@\s]+@[^@\s]+\.[^@\s]+$""")
