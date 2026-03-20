#ifndef HESIMP_FFI_H
#define HESIMP_FFI_H

#include <HsFFI.h>

#ifdef __cplusplus
extern "C" {
#endif

HsStablePtr hesimp_new_game(void);
void hesimp_free_game(HsStablePtr h);
void hesimp_reset_game(HsStablePtr h);
HsInt32 hesimp_try_move(HsStablePtr h, const char* move);
char* hesimp_get_moves_log(HsStablePtr h);
char* hesimp_get_last_error(HsStablePtr h);

#ifdef __cplusplus
}
#endif

#endif
