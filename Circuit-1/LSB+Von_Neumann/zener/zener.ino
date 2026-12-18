#include <Wire.h>
#include <Adafruit_ADS1X15.h>

Adafruit_ADS1115 ads;

static constexpr uint8_t  ADC_CHANNEL  = 3;      // Soldered A3 pin
static constexpr uint8_t  I2C_ADDR     = 0x48;   // ADDR tied to GND
static constexpr uint32_t SERIAL_BAUD  = 230400; // Fast & reliable on Uno USB

bool     hasPrevBit   = false;
uint8_t  prevBit      = 0;
uint8_t  byteBuf      = 0;
uint8_t  bitPos       = 0;
uint32_t acceptedBits = 0;
uint32_t pairIndex    = 0;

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

  // Keep GAIN_ONE (+/-4.096V) while verifying mid-rail (~2.5V) stays safely inside limits
  ads.setGain(GAIN_ONE);
  ads.setDataRate(RATE_ADS1115_860SPS);

  // CSV columns: pair_idx,accepted_bits,vn_bit,vn_byte_dec,raw_adc
  Serial.println(F("pair_idx,accepted_bits,vn_bit,vn_byte_dec,raw_adc"));
}

inline void emitWhitenedBit(uint8_t bit, int16_t rawAdc) {
  acceptedBits++;
  byteBuf = (uint8_t)((byteBuf << 1) | (bit & 0x01));
  bitPos++;

  if (bitPos == 8) {
    // Emit one CSV row per completed whitened byte for fast, structured Python logging
    Serial.print(pairIndex);
    Serial.print(',');
    Serial.print(acceptedBits);
    Serial.print(',');
    Serial.print(bit);
    Serial.print(',');
    Serial.print(byteBuf);
    Serial.print(',');
    Serial.println(rawAdc);

    byteBuf = 0;
    bitPos = 0;
  }
}

void loop() {
  int16_t rawAdc = ads.readADC_SingleEnded(ADC_CHANNEL);
  uint8_t lsb = (uint8_t)(rawAdc & 0x01);

  if (!hasPrevBit) {
    prevBit = lsb;
    hasPrevBit = true;
    return;
  }

  uint8_t b0 = prevBit;
  uint8_t b1 = lsb;
  hasPrevBit = false;
  pairIndex++;

  // Von Neumann extractor: 01 -> 0, 10 -> 1, discard 00 and 11
  if (b0 == 0 && b1 == 1) {
    emitWhitenedBit(0, rawAdc);
  } else if (b0 == 1 && b1 == 0) {
    emitWhitenedBit(1, rawAdc);
  }
}