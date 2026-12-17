#include <SDL.h>

int pyants_set_draw_color(SDL_Renderer *renderer, int r, int g, int b, int a) {
    return SDL_SetRenderDrawColor(renderer, (Uint8) r, (Uint8) g, (Uint8) b, (Uint8) a);
}

int pyants_read_rgb(SDL_Renderer *renderer, int x, int y, int *r, int *g, int *b) {
    SDL_Rect rect;
    Uint8 px[3];

    rect.x = x;
    rect.y = y;
    rect.w = 1;
    rect.h = 1;
    if (SDL_RenderReadPixels(renderer, &rect, SDL_PIXELFORMAT_RGB24, px, 3) != 0) {
        return -1;
    }
    *r = (int) px[0];
    *g = (int) px[1];
    *b = (int) px[2];
    return 0;
}
