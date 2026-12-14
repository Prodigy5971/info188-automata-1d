GHC = ghc
GHCFLAGS = -O2 -Wall

TARGET = prog
SRCS = Automata.hs main.hs

.PHONY: all clean run

all: $(TARGET)

$(TARGET): $(SRCS)
	$(GHC) $(GHCFLAGS) -o $(TARGET) main.hs

run: $(TARGET)
	./$(TARGET) 90 31 8

clean:
	powershell -NoProfile -Command "Remove-Item -Force -ErrorAction SilentlyContinue prog, prog.exe, *.hi, *.o" || exit 0