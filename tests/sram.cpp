// Word-only DPI fixture for tests/axi.sv. Every address must be touched once
// per transfer, even when the consumer holds a response for several cycles.
#include <cassert>

extern "C" void device_io(unsigned char valid, int addr, int len, int data,
                          char write, char strb, int *result) {
  static int words[4], calls;
  int index = calls % 4;
  assert(valid && addr == 0x1000 + 4 * index && len == 3);
  assert(write == (calls % 8 < 4));
  if (write) {
    assert(strb == 15);
    words[index] = data;
  }
  *result = words[index];
  ++calls;
}
