#include <SDL2/SDL.h>
#include <SDL2/SDL_ttf.h>

int main(){
    if(SDL_Init(SDL_INIT_VIDEO)!=0)return 1;
    if(TTF_Init()!=0)return 2;
    SDL_Window*w=SDL_CreateWindow("SDL2 test",SDL_WINDOWPOS_CENTERED,SDL_WINDOWPOS_CENTERED,600,300,SDL_WINDOW_SHOWN);
    if(!w)return 3;
    SDL_Renderer*r=SDL_CreateRenderer(w,-1,SDL_RENDERER_ACCELERATED);
    if(!r)return 4;
    TTF_Font*f=TTF_OpenFont("/system/fonts/Roboto-Regular.ttf",28);
    if(!f)f=TTF_OpenFont("/sdcard/Roboto-Regular.ttf",28);
    if(!f)return 5;
    SDL_SetRenderDrawColor(r,35,39,50,255);
    SDL_RenderClear(r);
    SDL_SetRenderDrawColor(r,255,190,20,255);
    SDL_Rect box{80,100,440,80};
    SDL_RenderFillRect(r,&box);
    SDL_RenderPresent(r);
    SDL_Delay(1500);
    TTF_CloseFont(f);
    SDL_DestroyRenderer(r);
    SDL_DestroyWindow(w);
    TTF_Quit();
    SDL_Quit();
    return 0;
}
