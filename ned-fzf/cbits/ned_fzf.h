/* Bulk matching over a contiguous NUL-separated UTF-8 candidate arena. */
#ifndef NED_FZF_H_
#define NED_FZF_H_

#include "fzf.h"

#include <stddef.h>
#include <stdint.h>

/* Score all `count` candidates (each at `arena + offsets[i]`, with `offsets[count]`
 * pointing past the last NUL) and write up to `limit` top hits to `out_index` and
 * `out_score`, ordered by descending score, then shorter length, then lower index.
 * Returns total matches (which may exceed `limit`). */
size_t ned_fzf_match_many(fzf_pattern_t *pattern, fzf_slab_t *slab,
                          const char *arena, const uint32_t *offsets,
                          size_t count, size_t limit, uint32_t *out_index,
                          int32_t *out_score);

const uint32_t *ned_fzf_positions_data(fzf_position_t *pos);
size_t ned_fzf_positions_size(fzf_position_t *pos);

#endif // NED_FZF_H_
