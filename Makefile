GSC          = gsc
SRC_DIR      = src
BIN_DIR      = bin
TARGET       = $(BIN_DIR)/core-comp
OSLO         = $(BIN_DIR)/oslo
REPL		 = $(BIN_DIR)/repl
DEPENDENCIES = $(addprefix $(SRC_DIR)/, main.scm read.scm genconst.scm expand.scm \
                                        vm.scm code_gen.scm encodings.scm \
                                        io_routines.scm runtime.scm lib.scm)

GC_ASM       = $(SRC_DIR)/assets/gc.s
GC_CFLAGS    = -S -fno-stack-protector

.PHONY: all clean ut gc-ut

all: $(TARGET) $(OSLO)

$(OSLO): $(SRC_DIR)/scripts/oslo.sh $(GC_ASM)
	mkdir -p $(BIN_DIR)
	cp $(SRC_DIR)/scripts/oslo.sh $(OSLO)
	chmod +x $(OSLO)

$(GC_ASM): $(SRC_DIR)/gc/gc.c $(SRC_DIR)/gc/gc.h
	gcc $(GC_CFLAGS) $(SRC_DIR)/gc/gc.c -o $(GC_ASM)

$(TARGET): $(DEPENDENCIES)
	mkdir -p $(BIN_DIR)
	$(GSC) -exe -o $(TARGET) -nopreload $(SRC_DIR)/main.scm

$(REPL): $(TARGET) $(OSLO) $(SRC_DIR)/repl.scm
	./$(OSLO) $(SRC_DIR)/repl.scm
	mv $(SRC_DIR)/repl $(REPL)

repl: $(REPL)
	

clean:
	rm -rf $(BIN_DIR)

ut: $(TARGET) $(OSLO)
	gsi test/test_vm.scm
	gsi test/test_read.scm
	gsi test/test_code_gen.scm
	sh test/scripts/run_tp2_tests.sh
	sh test/scripts/run_tp3_utests.sh
	sh test/scripts/run_tp3_tests.sh
	sh test/scripts/run_tp4_utests.sh
	sh test/scripts/run_gc_tests.sh
	sh test/scripts/run_tp4_tests.sh


repl-ut: $(REPL)
	sh test/scripts/run_repl_utests.sh

gc-ut: $(TARGET) $(OSLO)
	sh test/scripts/run_gc_tests.sh
