# PyAnts

AI genetic algorithm ants. The simulation is a Fortran rewrite of the original Python program: 100 triangles on an 800 by 800 field, each steering toward a random point and picking a new one when it gets there.

## Build

Requires `gfortran` and SDL2 (`libsdl2-dev`).

```
make
make check
```

## Run

```
./pyants
./pyants --fast
./pyants --headless --steps 200 --seed 1
./pyants --self-check
```

Close the window to quit. `--fast` skips the 16 ms pause between frames. The pause only affects wall-clock speed; each frame is still one steering step.

`--self-check` compares the vector math, the five-step seek, and the triangle corners with the Python implementation. `--draw-check` opens a window, draws a frame, and reads the pixels back. `SDL_VIDEODRIVER=offscreen` runs that without a display.

The original Python sources are still in the repository.
