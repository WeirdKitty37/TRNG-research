#include <Wire.h>
#include <Adafruit_ADS1X15.h>

Adafruit_ADS1115 ads;

static constexpr uint8_t  ADC_CHANNEL = 3;      // Soldered A3 pin
static constexpr uint8_t  I2C_ADDR    = 0x48;   // ADDR tied to GND
static constexpr uint32_t SERIAL_BAUD = 230400; // Matches original Python capture script

uint8_t  lsbByteBuf  = 0;
uint8_t  bitCount    = 0;
uint32_t sampleIndex = 0;
uint32_t totalBits   = 0;

void setup() {
  Serial.begin(SERIAL_BAUD);
  while (!Serial) {
    ;
  }

  Wire.begin();
  Wire.setClock(400000); // Fast-mode I2C (400 kHz)

  if (!ads.begin(I2C_ADDR)) {
    Serial.println(F("ERR:ADS1115"));
    while (1) {
      delay(100);
    }
  }

  ads.setGain(GAIN_ONE);
  ads.setDataRate(RATE_ADS1115_860SPS);

  // Compatible with the original Python parser:
  // col1: index, col2: total LSBs emitted, col3: latest LSB, col4: packed 8-LSB byte, col5: raw_adc
  Serial.println(F("pair_idx,accepted_bits,vn_bit,vn_byte_dec,raw_adc"));
}

void loop() {
  int16_t rawAdc = ads.readADC_SingleEnded(ADC_CHANNEL);
  uint8_t lsb = (uint8_t)(rawAdc & 0x01);

  sampleIndex++;
  totalBits++;

  lsbByteBuf = (uint8_t)((lsbByteBuf << 1) | lsb);
  bitCount++;

  if (bitCount == 8) {
    Serial.print(sampleIndex);
    Serial.print(',');
    Serial.print(totalBits);
    Serial.print(',');
    Serial.print(lsb);
    Serial.print(',');
    Serial.print(lsbByteBuf);
    Serial.print(',');
    Serial.println(rawAdc);

    lsbByteBuf = 0;
    bitCount = 0;
  }
}
