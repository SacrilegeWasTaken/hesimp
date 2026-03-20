#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "hesimp_ffi.h"

static int tests_failed = 0;

static void assert_true(int cond, const char* name) {
  if (cond) {
    printf("[PASS] %s\n", name);
  } else {
    printf("[FAIL] %s\n", name);
    tests_failed++;
  }
}

static int str_contains(const char* haystack, const char* needle) {
  return haystack != NULL && needle != NULL && strstr(haystack, needle) != NULL;
}

int main(int argc, char** argv) {
  hs_init(&argc, &argv);

  HsStablePtr game = hesimp_new_game();
  assert_true(game != NULL, "new game handle created");

  char* log0 = hesimp_get_moves_log(game);
  assert_true(log0 != NULL && strlen(log0) == 0, "initial moves log is empty");
  free(log0);

  HsInt32 badFormat = hesimp_try_move(game, "e2-e4");
  assert_true(badFormat == -1, "invalid move format returns -1");
  char* err0 = hesimp_get_last_error(game);
  assert_true(str_contains(err0, "Invalid move format"), "invalid format sets error");
  free(err0);

  HsInt32 ok1 = hesimp_try_move(game, "e2e4");
  assert_true(ok1 == 1, "legal move e2e4 returns 1");
  char* err1 = hesimp_get_last_error(game);
  assert_true(err1 != NULL && strlen(err1) == 0, "successful move clears error");
  free(err1);

  char* log1 = hesimp_get_moves_log(game);
  assert_true(str_contains(log1, "e2e4"), "moves log contains successful move");
  free(log1);

  HsInt32 illegal = hesimp_try_move(game, "e2e5");
  assert_true(illegal == 0, "illegal move returns 0");
  char* err2 = hesimp_get_last_error(game);
  assert_true(err2 != NULL && strlen(err2) > 0, "illegal move sets engine error");
  free(err2);

  hesimp_reset_game(game);
  char* log2 = hesimp_get_moves_log(game);
  assert_true(log2 != NULL && strlen(log2) == 0, "reset clears moves history");
  free(log2);

  hesimp_free_game(game);
  hs_exit();

  if (tests_failed == 0) {
    printf("\nAll FFI tests passed.\n");
    return 0;
  }

  printf("\nFFI tests failed: %d\n", tests_failed);
  return 1;
}
