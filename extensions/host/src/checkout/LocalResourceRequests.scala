package grit.host.checkout

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

import grit.core.host.{HostError, RelPath, ResourceRequests}
import grit.host.checkout.Checkout.attempt

/** The [[ResourceRequests]] a checkout on this machine checks in. */
object LocalResourceRequests {

  /** `Empty` with no file; why not, naming the file and line. */
  def at(root: Path): Either[HostError, ResourceRequests] = {
    val file = root.resolve(RelPath.value(ResourceRequests.File))
    if (!Files.exists(file)) Right(ResourceRequests.Empty)
    else
      attempt(Files.readString(file, StandardCharsets.UTF_8)).flatMap(text =>
        ResourceRequests
          .read(text)
          .left
          .map(why => HostError.Failed(s"${RelPath.value(ResourceRequests.File)}: $why"))
      )
  }
}
