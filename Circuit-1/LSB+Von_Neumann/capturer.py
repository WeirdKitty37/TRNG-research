import serial
import time
import sys

# --- CONFIGURATION ---
SERIAL_PORT = "COM8"          # Match the port shown in your Arduino IDE
BAUD_RATE = 230400            # Must match SERIAL_BAUD in your Arduino sketch
TARGET_BYTES = 125 * 1024     # 125 KB = 128,000 bytes (1,024,000 bits)
OUTPUT_FILE = "dataset_125kb.txt"

# Output format options:
#   "bits"    -> continuous string of '0' and '1' characters (125 KB = 128,000 characters)
#   "decimal" -> one whitened byte (0-255) per line
#   "hex"     -> continuous hexadecimal string
OUTPUT_MODE = "bits"


def capture_dataset():
    print(f"Connecting to {SERIAL_PORT} at {BAUD_RATE} baud...")
    try:
        ser = serial.Serial(SERIAL_PORT, BAUD_RATE, timeout=2)
    except serial.SerialException as e:
        print(f"Error opening serial port: {e}")
        sys.exit(1)

    # Give Arduino Uno time to reset after opening the serial port
    time.sleep(2)
    ser.reset_input_buffer()

    bytes_collected = []
    print(f"Starting capture of {TARGET_BYTES:,} bytes to '{OUTPUT_FILE}'...")
    start_time = time.time()

    try:
        while len(bytes_collected) < TARGET_BYTES:
            raw_line = ser.readline().decode("utf-8", errors="ignore").strip()

            # Skip empty lines, errors, or the CSV header
            if not raw_line or raw_line.startswith("ERR") or raw_line.startswith("pair_idx"):
                continue

            parts = raw_line.split(",")
            # Expected CSV format: pair_idx,accepted_bits,vn_bit,vn_byte_dec,raw_adc
            if len(parts) != 5:
                continue

            try:
                vn_byte = int(parts[3])
                if 0 <= vn_byte <= 255:
                    bytes_collected.append(vn_byte)
            except ValueError:
                continue

            # Progress update every 500 bytes
            count = len(bytes_collected)
            if count % 500 == 0 or count == TARGET_BYTES:
                elapsed = time.time() - start_time
                rate = count / elapsed if elapsed > 0 else 0
                pct = (count / TARGET_BYTES) * 100
                print(
                    f"\rProgress: {count:,}/{TARGET_BYTES:,} bytes ({pct:.1f}%) | "
                    f"Rate: {rate:.1f} B/s | Elapsed: {elapsed:.1f}s",
                    end="",
                    flush=True,
                )

    except KeyboardInterrupt:
        print("\nCapture interrupted by user. Saving collected data...")

    finally:
        ser.close()

    # Write dataset to .txt file
    print(f"\nWriting {len(bytes_collected):,} bytes to '{OUTPUT_FILE}'...")
    with open(OUTPUT_FILE, "w", encoding="utf-8") as f:
        if OUTPUT_MODE == "bits":
            # Note: In ASCII, each '0' or '1' character is 1 byte on disk.
            # 128,000 characters = 125 KB file size.
            for b in bytes_collected:
                f.write(f"{b:08b}")
        elif OUTPUT_MODE == "decimal":
            for b in bytes_collected:
                f.write(f"{b}\n")
        elif OUTPUT_MODE == "hex":
            for b in bytes_collected:
                f.write(f"{b:02x}")

    print(f"Done! Saved to {OUTPUT_FILE}")


if __name__ == "__main__":
    capture_dataset()