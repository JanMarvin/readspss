#ifndef READ_SAV_UNCOMPRESS_H
#define READ_SAV_UNCOMPRESS_H

#include "bytesource.h"

std::vector<ZBlock> read_sav_zblocks (std::fstream& sav,
                                      const bool swapit, bool debug);

#endif
