package io.github.edadma.texish

/** A backend could not load an image: the file does not exist, or it is not an image the backend can decode. The
  * message names the file and the reason; the primitive that asked for the image adds the source position. */
class ImageLoadException(message: String) extends RuntimeException(message)
