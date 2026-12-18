import serial
import csv
import time
import hashlib

SERIAL_PORT = "COM8"
BAUD_RATE = 230400

OUTPUT_FILE = "zener_raw_run_001.csv"
TARGET_SAMPLES = 100_000

samples = 0
start_time = time.time()

with serial.Serial(
    SERIAL_PORT,
    BAUD_RATE,
    timeout=3
) as ser:

    time.sleep(2)
    ser.reset_input_buffer()

    with open(OUTPUT_FILE, "w", newline="") as file:

        writer = csv.writer(file)

        writer.writerow([
            "sample_index",
            "timestamp_us",
            "raw_adc"
        ])

        while samples < TARGET_SAMPLES:

            line = ser.readline().decode(
                "utf-8",
                errors="ignore"
            ).strip()

            if not line or line.startswith("sample_index"):
                continue

            parts = line.split(",")

            if len(parts) != 3:
                continue

            try:
                index = int(parts[0])
                timestamp = int(parts[1])
                adc = int(parts[2])

                if not -32768 <= adc <= 32767:
                    continue

                writer.writerow([
                    index,
                    timestamp,
                    adc
                ])

                samples += 1

            except ValueError:
                continue

            if samples % 1000 == 0:
                elapsed = time.time() - start_time

                print(
                    f"\rSamples: {samples}/{TARGET_SAMPLES} "
                    f"| Elapsed: {elapsed:.1f}s",
                    end=""
                )

elapsed = time.time() - start_time

print("\nAcquisition complete.")
print("Samples:", samples)
print("Elapsed:", elapsed)
print("Measured rate:", samples / elapsed, "samples/s")

# Calculate a checksum of the saved dataset
with open(OUTPUT_FILE, "rb") as f:
    digest = hashlib.sha256(f.read()).hexdigest()

print("SHA-256:", digest)
