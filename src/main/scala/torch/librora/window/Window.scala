package torch.librora.window

object Window {
  /**
   * Generates a Bartlett (triangular) window.
   *
   * @param size    Size of the window.
   * @param fftbins If true, create a periodic window for use with FFT.
   *                If false, create a symmetric window for filter design applications.
   * @return An array representing the Bartlett window.
   */
  def bartlett(size: Int, fftbins: Boolean): Array[Double] = {
    val window = new Array[Double](size)
    val N = if (fftbins) size
    else size - 1
    for (i <- 0 until size) {
      if (i <= N / 2) window(i) = 2.0 * i / N
      else window(i) = 2.0 - 2.0 * i / N
    }
    window
  }

  /**
   * Generates a Blackman window.
   *
   * @param size    Size of the window.
   * @param fftbins If true, create a periodic window for use with FFT.
   *                If false, create a symmetric window for filter design applications.
   * @return An array representing the Blackman window.
   */
  def blackman(size: Int, fftbins: Boolean): Array[Double] = {
    val window = new Array[Double](size)
    val N = if (fftbins) size
    else size - 1
    val alpha = 0.16 // Standard value for the Blackman window
    val a0 = (1 - alpha) / 2
    val a1 = 0.5
    val a2 = alpha / 2
    for (i <- 0 until size) {
      window(i) = a0 - a1 * Math.cos(2 * Math.PI * i / N) + a2 * Math.cos(4 * Math.PI * i / N)
    }
    window
  }

  /**
   * Generates a Hamming window.
   *
   * @param size    Size of the window.
   * @param fftbins If true, create a periodic window for use with FFT.
   *                If false, create a symmetric window for filter design applications.
   * @return An array representing the Hamming window.
   */
  def hamming(size: Int, fftbins: Boolean): Array[Double] = {
    val window = new Array[Double](size)
    val N = if (fftbins) size
    else size - 1
    val alpha = 0.54
    val beta = 1 - alpha
    for (i <- 0 until size) {
      window(i) = alpha - beta * Math.cos(2 * Math.PI * i / N)
    }
    window
  }

  /**
   * Generates a Hanning (Hann) window.
   *
   * @param size    Size of the window.
   * @param fftbins If true, create a periodic window for use with FFT.
   *                If false, create a symmetric window for filter design applications.
   * @return An array representing the Hanning window.
   */
  def hann(size: Int, fftbins: Boolean): Array[Double] = {
    val window = new Array[Double](size)
    val N = if (fftbins) size
    else size - 1
    for (i <- 0 until size) {
      window(i) = 0.5 * (1 - Math.cos(2 * Math.PI * i / N))
    }
    window
  }

  /**
   * Generates a Welch window.
   *
   * @param size    Size of the window.
   * @param fftbins If true, create a periodic window for use with FFT.
   *                If false, create a symmetric window for filter design applications.
   * @return An array representing the Welch window.
   */
  def welch(size: Int, fftbins: Boolean): Array[Double] = {
    val window = new Array[Double](size)
    val N = if (fftbins) size
    else size - 1
    for (i <- 0 until size) {
      val term = (i - N / 2.0) / (N / 2.0)
      window(i) = 1 - term * term
    }
    window
  }

  /**
   * Compute a window function.
   *
   * @param windowName Name of the window.
   * @param size       Size of the window.
   * @param fftbins    If true, create a periodic window for use with FFT.
   *                   If false, create a symmetric window for filter design applications.
   * @return An array representing the Welch window.
   */
  def getWindow(windowName: String, size: Int, fftbins: Boolean): Array[Double] = {
    var window = new Array[Double](size)
    windowName.toLowerCase match {
      case "bartlett" =>
        window = bartlett(size, fftbins)
      case "blackman" =>
        window = blackman(size, fftbins)
      case "hamming" =>
        window = hamming(size, fftbins)
      case "hann" =>
        window = hann(size, fftbins)
      case "welch" =>
        window = welch(size, fftbins)
      case _ =>
        throw new IllegalArgumentException("Unsupported window type: " + window)
    }
    window
  }
}