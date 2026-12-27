#include "gc.h"

static void copy_root(word **copy_ptr);
static void copy_stack(word **copy_ptr);
static void copy_globals(word **copy_ptr);
static void copy(word *from, word **copy_ptr);
static int is_ptr(word w);
static void reverse_spaces(void);
static word obj_size(word *obj, word tag);

extern word *_stack_ptr; 
extern word *_stack_base;
extern word _globals_base;
extern word _globals_end;
extern word *_alloc_ptr;
extern word *_fromspace_base;
extern word *_fromspace_end;
extern word *_tospace_base;
extern word *_tospace_end; 


void gc(void) {
    word *scan_ptr =_tospace_base;
    word *copy_ptr =_tospace_base;
    copy_root(&copy_ptr);
    while (scan_ptr < copy_ptr){
        if (is_ptr(*scan_ptr)) {
            copy(scan_ptr, &copy_ptr);
        }
        scan_ptr += 1;
    }
    reverse_spaces();
    _alloc_ptr = copy_ptr;
}


static void copy_root(word **copy){
    copy_stack(copy);
    copy_globals(copy);
}

static void copy_stack(word **copy_ptr){
    word *stack_runner = _stack_base;
    while (stack_runner >= _stack_ptr){
        if (is_ptr(*stack_runner)) {
            copy(stack_runner, copy_ptr);
        }
        stack_runner -= 1;
    }
}

static void copy_globals(word **copy_ptr){
    word *start = &_globals_base + 1; //first global
    word *finish = &_globals_end;
    while (start < finish){
        if (is_ptr(*start)){
            copy(start, copy_ptr);
        }
        start += 1;
    }
}

static inline int is_ptr(word w) {
    if (get_tag(w) <= 2)
        return 0;
    word *p = (word *) clear_tag(w);
    return p >= _fromspace_base && p < _fromspace_end;
}

static inline void reverse_spaces(void) {
    word *temp = _fromspace_base;
    _fromspace_base = _tospace_base;
    _tospace_base = temp;
    temp = _fromspace_end;
    _fromspace_end = _tospace_end;
    _tospace_end = temp;
}


static void copy(word *from, word **copy_ptr) {
    word tag = get_tag(*from);
    word *old = (word *) clear_tag(*from);

    if (old[0] == BH) {                    
        *from = old[1] | tag;             
        return;
    }

    word size = obj_size(old, tag);
    word *new_obj = *copy_ptr;
    for (word i = 0; i < size; i++)
        new_obj[i] = old[i];
    *copy_ptr += size;

    old[0] = BH;
    old[1] = (word) new_obj;               
    *from  = (word) new_obj | tag;
}

static inline word obj_size(word *obj, word tag) {
    if (tag == PAIR_TAG)
        return 2;                //pairs 
    word n = (obj[0] >> 3) + 1;  //+1 for the header
    return n < 2 ? 2 : n;        //to manage empty strings/vectors/symbols
}


