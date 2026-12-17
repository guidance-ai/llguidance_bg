TARGET_DIR = $(or $(CARGO_TARGET_DIR),../target)

all:
	cargo build --release --locked
	$(CXX) -g -std=c++20 test.cpp -I. -L"$(TARGET_DIR)/release" -lllguidance_bg -o test
	./test
