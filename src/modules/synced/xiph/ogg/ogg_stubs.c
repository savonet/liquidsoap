#include "xiph_stubs.h"

#include <ogg/ogg.h>

/* Writes the checksum of the page at that offset in its header. */
CAMLprim value xiph_ogg_set_checksum(value _bytes, value _offset,
                                     value _header_length, value _body_length) {
  ogg_page page;
  page.header = Bytes_val(_bytes) + Long_val(_offset);
  page.header_len = Long_val(_header_length);
  page.body = page.header + page.header_len;
  page.body_len = Long_val(_body_length);
  ogg_page_checksum_set(&page);
  return Val_unit;
}
