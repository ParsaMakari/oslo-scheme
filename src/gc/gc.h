#define BH -1

#define TAG_MASK 0x7

#define PAIR_TAG 3

#define get_tag(w) ((w) & TAG_MASK)

#define clear_tag(w) ((w) & ~(word)TAG_MASK)

typedef long long word;

void gc(void);
