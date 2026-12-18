#include <Wire.h>
#include <Adafruit_ADS1X15.h>

Adafruit_ADS1115 ads;

static constexpr uint8_t ADC_CHANNEL = 3;
static constexpr uint8_t I2C_ADDR = 0x48;
static constexpr uint32_t SERIAL_BAUD = 230400;

uint32_t sampleIndex = 0;

void setup() {
    Serial.begin(SERIAL_BAUD);

    Wire.begin();
    Wire.setClock(400000);

    if (!ads.begin(I2C_ADDR)) {
        Serial.println("ERROR:ADS1115");
        while (true) {}
    }

    ads.setGain(GAIN_ONE);
    ads.setDataRate(RATE_ADS1115_860SPS);

    Serial.println("sample_index,timestamp_us,raw_adc");
}

void loop() {
    uint32_t timestamp = micros();

    int16_t raw = ads.readADC_SingleEnded(ADC_CHANNEL);

    Serial.print(sampleIndex++);
    Serial.print(",");
    Serial.print(timestamp);
    Serial.print(",");
    Serial.println(raw);
}
