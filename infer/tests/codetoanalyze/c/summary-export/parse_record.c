#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

struct record {
  uint16_t length;
  const uint8_t* payload;
};

bool parse_record(const uint8_t* data, size_t size, struct record* out) {
  if (size < 6) return false;
  uint16_t length = data[4] | data[5] << 8;
  uint16_t total = 6 + length; /* 16-bit add, can wrap */
  if (total > size) return false;
  out->length = length;
  out->payload = data + 6;
  return true;
}
