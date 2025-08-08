import com.fasterxml.jackson.annotation.JsonIgnoreProperties
import com.fasterxml.jackson.databind.ObjectMapper
import org.junit.jupiter.api.Assertions.assertArrayEquals
import org.junit.jupiter.api.{BeforeEach, Test}
import torch.librora.feature.{MelFeature, MfccFeature}

import java.io.{File, IOException}

object FeatureTest {
  private val EPS = 1e-4

  @JsonIgnoreProperties(ignoreUnknown = true)
  private class FeatureConfig {
    var sampleRate = 0
    var nFft = 0
    var hopLength = 0
    var nMels = 0
    var nMfcc = 0
  }
}

class FeatureTest {
  private var featureConfig: FeatureTest.FeatureConfig = null
  private var inputData: Array[Double] = null
  private var etalonMelData: Array[Array[Double]] = null
  private var etalonMfccData: Array[Array[Double]] = null

  @BeforeEach
  @throws[IOException]
  def setUp(): Unit = {
    val objectMapper = new ObjectMapper
    val configFile = new File("src/test/resources/feature_configuration.json")
    featureConfig = objectMapper.readValue(configFile, classOf[FeatureTest.FeatureConfig])
    val inputFile = new File("src/test/resources/input_data.json")
    inputData = objectMapper.readValue(inputFile, classOf[Array[Double]])
    val etalonMelFile = new File("src/test/resources/mel_etalon.json")
    etalonMelData = objectMapper.readValue(etalonMelFile, classOf[Array[Array[Double]]])
    val etalonMfccFile = new File("src/test/resources/mfcc_etalon.json")
    etalonMfccData = objectMapper.readValue(etalonMfccFile, classOf[Array[Array[Double]]])
  }

  @Test def testMel(): Unit = {
    val mel_extractor = new MelFeature
    mel_extractor.setSampleRate(16000 )//featureConfig.sampleRate)
    mel_extractor.setNFft(1024)//featureConfig.nFft)
    mel_extractor.setHopLength(512)//featureConfig.hopLength)
    mel_extractor.setFeatureSize(64)//featureConfig.nMels)
//    mel_extractor.setNFft(featureConfig.nFft)
//    mel_extractor.setHopLength(featureConfig.hopLength)
//    mel_extractor.setFeatureSize(featureConfig.nMels)
    val result = mel_extractor.extract(inputData)
    for (i <- 0 until result.length) {
      println(s"result(i),  ${result(i)} ,  etalonMelData(i) ${etalonMelData(i)}")
      assertArrayEquals(result(i), etalonMelData(i), FeatureTest.EPS, "Row " + i + " does not match")
    }
  }

  @Test def testMfcc(): Unit = {
    val mfcc_extractor = new MfccFeature
    mfcc_extractor.setSampleRate(16000) //featureConfig.sampleRate)
    mfcc_extractor.setNFft(1024) //featureConfig.nFft)
    mfcc_extractor.setHopLength(512) //featureConfig.hopLength)
    mfcc_extractor.setFeatureSize(9) //featureConfig.nMels)
//    mfcc_extractor.setSampleRate(featureConfig.sampleRate)
//    mfcc_extractor.setNFft(featureConfig.nFft)
//    mfcc_extractor.setHopLength(featureConfig.hopLength)
//    mfcc_extractor.setFeatureSize(featureConfig.nMfcc)
    val result = mfcc_extractor.extract(inputData)
    for (i <- 0 until result.length) {
      println(s"result(i),  ${result(i)}   etalonMfccData(i) ${ etalonMfccData(i)}")
      assertArrayEquals(result(i), etalonMfccData(i), FeatureTest.EPS, "Row " + i + " does not match")
    }
  }
}