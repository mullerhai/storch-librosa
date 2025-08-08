package torch.librora.spectrum

import org.apache.commons.math3.complex.Complex
import org.apache.commons.math3.transform.{DftNormalization, FastFourierTransformer, TransformType}
import torch.librora.window.Window.getWindow

import java.util

object Spectrum {
  /**
   * Performs the Short-Time Fourier Transform (STFT) of the input signal.
   *
   * @param y          The input signal.
   * @param nFft       The FFT window size.
   * @param hopLength  The hop length between frames.
   * @param windowName The window function (e.g., "hann").
   * @param winLength  The window length.
   * @param center     If true, the signal is padded so that frames are centered.
   * @return A 2D array representing the complex STFT matrix.
   */
  def stft(y: Array[Double], nFft: Int, hopLength: Int, windowName: String, winLength: Int, center: Boolean): Array[Array[Complex]] = {
    var data = y.clone
    // 1
    var window = getWindow(windowName, winLength, true)
    window = pad(window, (nFft - winLength) / 2, (nFft - winLength) / 2, "constant")
    // 2
    if (center) {
      val padding = nFft / 2
      data = pad(data, padding, padding, "constant")
    }
    // 3
    var nFrames = 0
    if (center) nFrames = (data.length - nFft) / hopLength + 1
    else nFrames = (data.length - nFft + hopLength) / hopLength
    val fftBins = nFft / 2 + 1
    // 4
    val stftMatrix =  Array.ofDim[Complex](fftBins, nFrames) // new Array[Array[Complex]](fftBins, nFrames)
    val fft = new FastFourierTransformer(DftNormalization.STANDARD)
    for (t <- 0 until nFrames) {
      val frame = new Array[Double](nFft)
      val start = t * hopLength
      System.arraycopy(data, start, frame, 0, Math.min(nFft, data.length - start))
      for (i <- 0 until frame.length) {
        frame(i) *= window(i)
      }
      val fftResult = fft.transform(frame, TransformType.FORWARD)
      for (f <- 0 until fftBins) {
        stftMatrix(f)(t) = fftResult(f)
      }
    }
    stftMatrix
  }

  /**
   * Performs the Inverse Short-Time Fourier Transform (ISTFT) to reconstruct a time-domain signal.
   *
   * @param stftMatrix Input spectrogram matrix with shape [frequencyBins][frames].
   * @param nFft       FFT window size (number of samples per frame).
   * @param hopLength  Number of samples between successive frames.
   * @param windowName Name of the window function to use ("hann", "hamming", etc.)
   * @param winLength  Length of the window function.
   * @param center     If true, the signal is padded so that frames are centered.
   * @return Array representing the reconstructed time-domain signal
   */
  def istft(stftMatrix: Array[Array[Complex]], nFft: Int, hopLength: Int, windowName: String, winLength: Int, center: Boolean): Array[Double] = {
    // 1
    var window = getWindow(windowName, winLength, true)
    window = pad(window, (nFft - winLength) / 2, (nFft - winLength) / 2, "constant")
    // 2
    val nFrames = stftMatrix(0).length
    // 3
    var expectedLength = nFft + hopLength * (nFrames - 1)
    if (center) expectedLength -= nFft
    val y = new Array[Double](expectedLength)
    // 4
    val startFrame = 0
    val offset = 0
    val fft = new FastFourierTransformer(DftNormalization.STANDARD)
    for (frame <- startFrame until nFrames) {
      val column = new Array[Complex](stftMatrix.length)
      for (i <- 0 until column.length) {
        column(i) = stftMatrix(i)(frame)
      }
      val padded = new Array[Complex](nFft)
      System.arraycopy(column, 0, padded, 0, column.length)
      for (i <- 1 until column.length) {
        padded(nFft - i) = column(i).conjugate
      }
      val ifftResult = fft.transform(padded, TransformType.INVERSE)
      val windowed = new Array[Double](nFft)
      for (i <- 0 until nFft) {
        windowed(i) = ifftResult(i).getReal * window(i)
      }
      // Overlap-add
      val pos = frame * hopLength + offset - (if (center) nFft / 2
      else 0)
      for (i <- 0 until nFft) {
        if (pos + i >= 0 && pos + i < y.length) y(pos + i) += windowed(i)
      }
    }
    // 6
    var windowSum = windowSumSquare(window, nFft, hopLength, nFrames)
    if (center) windowSum = util.Arrays.copyOfRange(windowSum, nFft / 2, windowSum.length)
    // 7
    for (i <- 0 until y.length) {
      if (windowSum(i) > 1e-15) y(i) /= windowSum(i)
    }
    y
  }

  /**
   * Compute the Discrete Cosine Transform (DCT) of the input.
   *
   * @param y The input.
   * @return A 2D array representing the DCT coefficients.
   */
  def dct(y: Array[Array[Double]]): Array[Array[Double]] = {
    val rows = y.length
    val cols = y(0).length
    val result =  Array.ofDim[Double](rows, cols) // new Array[Array[Double]](rows, cols)
    for (c <- 0 until cols) {
      val column = new Array[Double](rows)
      for (r <- 0 until rows) {
        column(r) = y(r)(c)
      }
      val dctColumn = dct(column)
      for (r <- 0 until rows) {
        result(r)(c) = dctColumn(r)
      }
    }
    result
  }

  /**
   * Compute the Discrete Cosine Transform (DCT) of the input.
   *
   * @param y The input spectrogram.
   * @return A 2D array representing the DCT coefficients.
   */
  def dct(y: Array[Double]): Array[Double] = {
    val N = y.length
    val extendedInput = new Array[Double](2 * N)
    for (i <- 0 until N) {
      extendedInput(i) = y(i)
      extendedInput(2 * N - 1 - i) = y(i)
    }
    val fft = new FastFourierTransformer(DftNormalization.STANDARD)
    val fftResult = fft.transform(extendedInput, TransformType.FORWARD)
    val dctResult = new Array[Double](N)
    for (i <- 0 until N) {
      val theta = Math.PI * i / (2 * N)
      val mul = new Complex(Math.cos(theta), -Math.sin(theta))
      dctResult(i) = fftResult(i).multiply(mul).getReal
    }
    dctResult(0) *= Math.sqrt(1.0 / N) / 2
    for (i <- 1 until N) {
      dctResult(i) *= Math.sqrt(2.0 / N) / 2
    }
    dctResult
  }

  /**
   * Compute the sum-square envelope of a window function at a given hop length.
   *
   * @param window    Window array.
   * @param nFft      Length of each analysis frame.
   * @param hopLength Number of samples between successive frames.
   * @param nFrames   Number of analysis frames.
   * @return Array representing the sum-squared envelope of the window function
   */
  private def windowSumSquare(window: Array[Double], nFft: Int, hopLength: Int, nFrames: Int) = {
    val expectedLength = nFft + hopLength * (nFrames - 1)
    val sum = new Array[Double](expectedLength)
    for (frame <- 0 until nFrames) {
      val pos = frame * hopLength
      for (i <- 0 until window.length) {
        val idx = pos + i
        if (idx >= 0 && idx < sum.length) sum(idx) += window(i) * window(i) // Сумма квадратов окон
      }
    }
    sum
  }

  /**
   * Adds padding to the signal.
   *
   * @param y        The input signal.
   * @param leftPad  The length of the left part window.
   * @param rightPad The length of the right part window.
   * @param padMode  Padding mode [constant, reflect, wrap, edge].
   * @return The padded signal.
   */
  def pad(y: Array[Double], leftPad: Int, rightPad: Int, padMode: String): Array[Double] = {
    val padded = new Array[Double](y.length + leftPad + rightPad)
    padMode.toLowerCase match {
      case "constant" =>
        // Добавляем нули по умолчанию
        util.Arrays.fill(padded, 0, leftPad, 0.0)
        util.Arrays.fill(padded, y.length + leftPad, padded.length, 0.0)
        System.arraycopy(y, 0, padded, leftPad, y.length)
      case "reflect" =>
        // Зеркальное отражение
        for (i <- 0 until leftPad) {
          padded(leftPad - 1 - i) = y(i % y.length)
        }
        for (i <- 0 until rightPad) {
          padded(y.length + leftPad + i) = y(y.length - 1 - (i % y.length))
        }
        System.arraycopy(y, 0, padded, leftPad, y.length)
      case "wrap" =>
        // Циклическое повторение
        for (i <- 0 until leftPad) {
          padded(i) = y((y.length - (leftPad - i)) % y.length)
        }
        for (i <- 0 until rightPad) {
          padded(y.length + leftPad + i) = y(i % y.length)
        }
        System.arraycopy(y, 0, padded, leftPad, y.length)
      case "edge" =>
        // Повторение крайних элементов
        util.Arrays.fill(padded, 0, leftPad, y(0))
        util.Arrays.fill(padded, y.length + leftPad, padded.length, y(y.length - 1))
        System.arraycopy(y, 0, padded, leftPad, y.length)
      case _ =>
        throw new IllegalArgumentException("Unsupported pad mode: " + padMode)
    }
    padded
  }
}