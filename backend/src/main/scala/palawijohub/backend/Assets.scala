package palawijohub.backend

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}

/** Membaca aset dari folder sumber saat pengembangan, lalu dari classpath
  * saat dijalankan sebagai jar. Dengan begitu `app.js` hasil build dapat
  * disegarkan tanpa membangun ulang backend.
  */
final class Assets(folderEnv: Option[String]):

  private val folder: Option[Path] =
    folderEnv
      .map(Paths.get(_))
      .filter(Files.isDirectory(_))
      .orElse(Option(Paths.get("backend/src/main/resources/public")).filter(Files.isDirectory(_)))

  def baca(nama: String): Option[String] =
    val dariDisk = folder
      .map(_.resolve(nama))
      .filter(Files.isRegularFile(_))
      .map(path => new String(Files.readAllBytes(path), StandardCharsets.UTF_8))
    dariDisk.orElse {
      Option(getClass.getResourceAsStream("/public/" + nama)).map { stream =>
        try new String(stream.readAllBytes(), StandardCharsets.UTF_8)
        finally stream.close()
      }
    }
