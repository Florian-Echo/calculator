#include <SDL2/SDL.h>
#include <SDL2/SDL_ttf.h>
#include <cmath>
#include <cctype>
#include <iomanip>
#include <iostream>
#include <sstream>
#include <stdexcept>
#include <string>
#include <vector>

struct Parser {
    std::string s; size_t p=0; double memory=0; int mode=0;
    void skip(){while(p<s.size()&&std::isspace((unsigned char)s[p]))++p;}
    bool eat(char c){skip();if(p<s.size()&&s[p]==c){++p;return true;}return false;}
    double number(){skip();size_t q=p;while(p<s.size()&&(std::isdigit((unsigned char)s[p])||s[p]=='.'||s[p]=='e'||s[p]=='E'||s[p]=='+'||s[p]=='-')){if((s[p]=='+'||s[p]=='-')&&p>q&&(s[p-1]!='e'&&s[p-1]!='E'))break;++p;}if(q==p)throw std::runtime_error("number expected");return std::stod(s.substr(q,p-q));}
    std::string name(){skip();size_t q=p;while(p<s.size()&&(std::isalpha((unsigned char)s[p])||s[p]=='_'))++p;return s.substr(q,p-q);}
    double primary(){skip();if(eat('(')){double v=expr();if(!eat(')'))throw std::runtime_error("missing )");return v;}if(p<s.size()&&(std::isdigit((unsigned char)s[p])||s[p]=='.'))return number();if(p<s.size()&&std::isalpha((unsigned char)s[p])){std::string n=name();if(n=="pi")return acos(-1);if(n=="e")return exp(1);if(n=="ans")return memory;if(!eat('('))throw std::runtime_error("missing (");double a=expr();if(!eat(')'))throw std::runtime_error("missing )");if(n=="sin")return mode?sin(a):sin(a*acos(-1)/180);if(n=="cos")return mode?cos(a):cos(a*acos(-1)/180);if(n=="tan")return mode?tan(a):tan(a*acos(-1)/180);if(n=="asin")return mode?asin(a):asin(a)*180/acos(-1);if(n=="acos")return mode?acos(a):acos(a)*180/acos(-1);if(n=="atan")return mode?atan(a):atan(a)*180/acos(-1);if(n=="sqrt")return sqrt(a);if(n=="abs")return fabs(a);if(n=="ln")return log(a);if(n=="log")return log10(a);if(n=="exp")return exp(a);if(n=="floor")return floor(a);if(n=="ceil")return ceil(a);throw std::runtime_error("unknown function");}throw std::runtime_error("expression expected");}
    double unary(){skip();if(eat('+'))return unary();if(eat('-'))return -unary();return primary();}
    double power(){double a=unary();if(eat('^'))a=pow(a,power());return a;}
    double term(){double a=power();for(;;){if(eat('*'))a*=power();else if(eat('/'))a/=power();else if(eat('%'))a=fmod(a,power());else break;}return a;}
    double expr(){double a=term();for(;;){if(eat('+'))a+=term();else if(eat('-'))a-=term();else break;}return a;}
    double eval(const std::string& x){s=x;p=0;double v=expr();skip();if(p!=s.size())throw std::runtime_error("unexpected input");return v;}
};

SDL_Color white{238,240,250,255}, gold{255,190,20,255}, dark{35,39,50,255}, panel{48,54,70,255};
void text(SDL_Renderer*r,TTF_Font*f,const std::string&v,int x,int y,SDL_Color c=white){SDL_Surface*a=TTF_RenderUTF8_Blended(f,v.c_str(),c);if(!a)return;SDL_Texture*t=SDL_CreateTextureFromSurface(r,a);SDL_Rect d{x,y,a->w,a->h};SDL_RenderCopy(r,t,nullptr,&d);SDL_DestroyTexture(t);SDL_FreeSurface(a);}
struct Button{SDL_Rect r;std::string label;};
int main(){if(SDL_Init(SDL_INIT_VIDEO)!=0||TTF_Init()!=0)return 1;SDL_Window*w=SDL_CreateWindow("Scientific Calculator",SDL_WINDOWPOS_CENTERED,SDL_WINDOWPOS_CENTERED,900,700,SDL_WINDOW_SHOWN);SDL_Renderer*r=SDL_CreateRenderer(w,-1,SDL_RENDERER_ACCELERATED|SDL_RENDERER_PRESENTVSYNC);TTF_Font*f=TTF_OpenFont("/system/fonts/Roboto-Regular.ttf",25);if(!f)f=TTF_OpenFont("/sdcard/Roboto-Regular.ttf",25);if(!f)return 2;std::vector<Button>b;std::vector<std::string> labels={"sin(","cos(","tan(","sqrt(","log(","ln(","^","(",")","C","7","8","9","/","4","5","6","*","1","2","3","-","0",".","=","+","DEG"};for(int i=0;i<(int)labels.size();++i)b.push_back({{30+(i%5)*170,185+(i/5)*82,155,65},labels[i]});std::string input="",output="0";Parser calc;bool run=true;SDL_StartTextInput();while(run){SDL_Event e;while(SDL_PollEvent(&e)){if(e.type==SDL_QUIT)run=false;if(e.type==SDL_TEXTINPUT)input+=e.text.text;if(e.type==SDL_KEYDOWN){if(e.key.keysym.sym==SDLK_BACKSPACE&&!input.empty())input.pop_back();if(e.key.keysym.sym==SDLK_RETURN){try{calc.memory=calc.eval(input);std::ostringstream z;z<<std::setprecision(14)<<calc.memory;output=z.str();}catch(const std::exception&x){output=x.what();}}}if(e.type==SDL_MOUSEBUTTONDOWN){int x=e.button.x,y=e.button.y;for(auto&q:b)if(x>=q.r.x&&x<=q.r.x+q.r.w&&y>=q.r.y&&y<=q.r.y+q.r.h){if(q.label=="C"){input.clear();output="0";}else if(q.label=="="){try{calc.memory=calc.eval(input);std::ostringstream z;z<<std::setprecision(14)<<calc.memory;output=z.str();}catch(const std::exception&x){output=x.what();}}else if(q.label=="DEG"){calc.mode=!calc.mode;q.label=calc.mode?"RAD":"DEG";}else input+=q.label;}}}SDL_SetRenderDrawColor(r,dark.r,dark.g,dark.b,255);SDL_RenderClear(r);text(r,f,"Scientific Calculator",30,25,gold);text(r,f,input.empty()?"0":input,35,85,white);text(r,f,output,35,125,gold);for(auto&q:b){SDL_SetRenderDrawColor(r,panel.r,panel.g,panel.b,255);SDL_RenderFillRect(r,&q.r);text(r,f,q.label,q.r.x+18,q.r.y+17,q.label=="="?gold:white);}SDL_RenderPresent(r);}SDL_StopTextInput();TTF_CloseFont(f);SDL_DestroyRenderer(r);SDL_DestroyWindow(w);TTF_Quit();SDL_Quit();}
