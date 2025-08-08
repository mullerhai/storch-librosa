package torch.librora.feature

abstract class AudioFeatureConfiguration {
  protected var sampleRate = 0
  protected var fMin = .0
  protected var fMax = .0
  protected var nFft = 0
  protected var hopLength = 0
  protected var featureSize = 0

  def getSampleRate: Int = sampleRate

  def setSampleRate(sampleRate: Int): Unit = {
    this.sampleRate = sampleRate
    this.fMax = sampleRate / 2.0
  }

  /**
   * Returns the minimum frequency (fMin) used in the filter bank.
   *
   * @return the minimum frequency (fMin)
   */
  def getFMin: Double = fMin

  /**
   * Sets the minimum frequency (fMin) used in the filter bank.
   *
   * @param fMin the new minimum frequency (fMin)
   */
  def setFMin(fMin: Double): Unit = {
    this.fMin = fMin
  }

  /**
   * Returns the maximum frequency (fMax) used in the filter bank.
   *
   * @return the maximum frequency (fMax)
   */
  def getFMax: Double = fMax

  /**
   * Sets the maximum frequency (fMax) used in the filter bank.
   *
   * @param fMax the new maximum frequency (fMax)
   */
  def setFMax(fMax: Double): Unit = {
    this.fMax = fMax
  }

  /**
   * Returns the number of FFT components (nFft) used in the filter bank.
   *
   * @return the number of FFT components (nFft)
   */
  def getNFft: Int = nFft

  /**
   * Sets the number of FFT components (nFft) used in the filter bank.
   *
   * @param nFft the new number of FFT components (nFft)
   */
  def setNFft(nFft: Int): Unit = {
    this.nFft = nFft
  }

  /**
   * Returns the hop length (hopLength) used in the filter bank.
   *
   * @return the hop length (hopLength)
   */
  def getHopLength: Int = hopLength

  /**
   * Sets the hop length (hopLength) used in the filter bank.
   *
   * @param hopLength the new hop length (hopLength)
   */
  def setHopLength(hopLength: Int): Unit = {
    this.hopLength = hopLength
  }

  /**
   * Returns the size of the feature (featureSize) used in the filter bank.
   *
   * @return the size of the feature (featureSize)
   */
  def getFeatureSize: Int = featureSize

  /**
   * Sets the size of the feature (featureSize) used in the filter bank.
   *
   * @param featureSize the new size of the feature (featureSize)
   */
  def setFeatureSize(featureSize: Int): Unit = {
    this.featureSize = featureSize
  }
}