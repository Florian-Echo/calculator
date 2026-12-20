#include <SDL2/SDL.h>
#include <SDL2/SDL_ttf.h>
#include <algorithm>
#include <array>
#include <cctype>
#include <cmath>
#include <cstdio>
#include <cstdlib>
#include <functional>
#include <iomanip>
#include <limits>
#include <numeric>
#include <optional>
#include <sstream>
#include <stdexcept>
#include <string>
#include <utility>
#include <vector>

using Real = long double;
const Real pi = std::acos(-1.0L);

bool digit(char c) { return c >= '0' && c <= '9'; }
bool letter(char c) { return c >= 'a' && c <= 'z'; }

std::string format(Real value, bool scientific = false) {
    if (!std::isfinite(value)) return "Undefined or out of range";
    std::ostringstream out;
    const Real magnitude=std::abs(value);
    if (magnitude>std::numeric_limits<double>::max() ||
        (magnitude>0 && magnitude<std::numeric_limits<double>::min())) {
        const Real logMagnitude=std::log10(magnitude);
        int exponent=static_cast<int>(std::floor(logMagnitude));
        double mantissa=static_cast<double>(std::pow(10.0L,logMagnitude-exponent));
        if (mantissa>=10-5e-14) { mantissa=1; ++exponent; }
        out << std::setprecision(14) << (std::signbit(value) ? -mantissa : mantissa)
            << 'e' << (exponent>=0 ? "+" : "") << exponent;
        return out.str();
    }
    if (scientific) out << std::scientific;
    out << std::setprecision(14) << (value == 0 ? 0.0 : static_cast<double>(value));
    return out.str();
}

struct Node {
    std::string op;
    std::vector<int> args;
    Real number = 0;
};

class Expression {
    std::string input;
    size_t pos = 0;

    char peek() {
        while (pos < input.size() && std::isspace(static_cast<unsigned char>(input[pos]))) ++pos;
        return pos < input.size() ? input[pos] : '\0';
    }

    bool take(char c) {
        if (peek() != c) return false;
        ++pos;
        return true;
    }

    int add(std::string op, std::vector<int> args = {}, Real value = 0) {
        nodes.push_back({std::move(op), std::move(args), value});
        return static_cast<int>(nodes.size()) - 1;
    }

    int primary() {
        const char c = peek();
        if (take('(')) {
            const int inner = sum();
            if (!take(')')) throw std::runtime_error("Expected )");
            return inner;
        }
        if (c == '?') throw std::runtime_error("Fill in the remaining template slots");
        if (digit(c) || c == '.') {
            const size_t start = pos;
            while (pos < input.size() && digit(input[pos])) ++pos;
            if (pos < input.size() && input[pos] == '.') {
                ++pos;
                while (pos < input.size() && digit(input[pos])) ++pos;
            }
            if (pos < input.size() && (input[pos] == 'e' || input[pos] == 'E')) {
                size_t next = pos + 1;
                if (next < input.size() && (input[next] == '+' || input[next] == '-')) ++next;
                if (next < input.size() && digit(input[next])) {
                    while (next < input.size() && digit(input[next])) ++next;
                    pos = next;
                }
            }
            const auto literal = input.substr(start,pos-start);
            if (literal == ".") throw std::runtime_error("Expected a number");
            return add(literal,{},std::stold(literal));
        }
        if (!letter(c)) throw std::runtime_error("Expected a value");
        const size_t start = pos++;
        while (pos < input.size() && letter(input[pos])) ++pos;
        if (input.compare(start,pos-start,"log") == 0) {
            if (input.compare(pos,2,"10") == 0) pos += 2;
            else if (pos < input.size() && input[pos] == '2') ++pos;
        }
        const auto name = input.substr(start,pos-start);
        if (name == "pi" || name == "e" || name == "ans" || name == "mem" ||
            name == "x" || name == "y" || name == "z" || name == "t") return add(name);
        static const std::vector<std::string> oneArg{
            "sin","cos","tan","asin","acos","atan","sec","csc","cot","sinh","cosh","tanh",
            "asinh","acosh","atanh","sqrt","cbrt","abs","ln","exp","log2","log10","powten",
            "floor","ceil","round","trunc","inv"
        };
        static const std::vector<std::string> twoArgs{"root","mod","min","max","gcd","lcm","perm","comb"};
        const bool one = std::find(oneArg.begin(),oneArg.end(),name) != oneArg.end();
        const bool two = std::find(twoArgs.begin(),twoArgs.end(),name) != twoArgs.end();
        const bool series=name=="sum" || name=="prod";
        if (!one && !two && !series && name != "log") throw std::runtime_error("Unknown name: "+name);
        if (!take('(')) throw std::runtime_error("Expected ( after "+name);
        std::vector<int> args{sum()};
        while (take(',')) args.push_back(sum());
        if (!take(')')) throw std::runtime_error("Expected )");
        if ((one && args.size()!=1) || (two && args.size()!=2) || (series && args.size()!=3) ||
            (name=="log" && args.size()>2)) throw std::runtime_error("Wrong argument count for "+name);
        return add(name,std::move(args));
    }

    int unary() {
        if (take('+')) return unary();
        if (take('-')) return add("neg",{unary()});
        int value = primary();
        while (peek()=='!' || peek()=='%') {
            if (take('%')) value = add("pct",{value});
            else {
                take('!');
                value = add(take('!') ? "!!" : "!",{value});
            }
        }
        if (take('^')) value = add("^",{value,unary()});
        return value;
    }

    int product() {
        int value = unary();
        for (;;) {
            if (take('*')) value = add("*",{value,unary()});
            else if (take('/')) value = add("/",{value,unary()});
            else if (peek() == '(' || letter(peek())) value = add("*",{value,unary()});
            else return value;
        }
    }

    int sum() {
        int value = product();
        for (;;) {
            if (take('+')) value = add("+",{value,product()});
            else if (take('-')) value = add("-",{value,product()});
            else return value;
        }
    }

public:
    std::vector<Node> nodes;
    int root;

    explicit Expression(std::string source) : input(std::move(source)), root(-1) {
        if (input.size() > 480) throw std::runtime_error("Expression is too long");
        root = sum();
        if (peek()) throw std::runtime_error("Unexpected input at position "+std::to_string(pos+1));
    }
};

struct Values {
    Real x=0, y=0, z=0, t=0, ans=0, mem=0;
    bool degrees=false;
};

Real nthRoot(Real index, Real radicand) {
    if (radicand < 0 && std::fmod(std::abs(index),2)==1)
        return -std::pow(-radicand,1/index);
    return index == 0 ? std::numeric_limits<Real>::quiet_NaN() : std::pow(radicand,1/index);
}

Real integerOperation(const std::string& op, Real a, Real b) {
    if (a<0 || a>10000 || a!=std::trunc(a) ||
        ((op=="perm" || op=="comb") && (b<0 || b>a || b!=std::trunc(b))))
        return std::numeric_limits<Real>::quiet_NaN();
    if (op=="gcd" || op=="lcm") {
        if (b<0 || b>10000 || b!=std::trunc(b)) return std::numeric_limits<Real>::quiet_NaN();
        const auto i=static_cast<long long>(a), j=static_cast<long long>(b);
        return op=="gcd" ? std::gcd(i,j) : std::lcm(i,j);
    }
    Real result=1;
    if (op=="perm" || op=="comb") {
        const int n=static_cast<int>(a);
        int k=static_cast<int>(b);
        if (op=="comb") k=std::min(k,n-k);
        for (int i=1;i<=k && std::isfinite(result);++i)
            result *= (n-i+1)/(op=="comb" ? static_cast<Real>(i) : 1);
    } else {
        for (int i=static_cast<int>(a);i>1 && std::isfinite(result);i-=op=="!!" ? 2 : 1)
            result *= i;
    }
    return result;
}

bool usesSymbol(const Expression& tree,int index,const std::string& name) {
    const auto& node=tree.nodes[index];
    if (node.op==name) return true;
    for (size_t i=0;i<node.args.size();++i) {
        if (name=="t" && i==2 && (node.op=="sum" || node.op=="prod")) continue;
        if (usesSymbol(tree,node.args[i],name)) return true;
    }
    return false;
}

Real evaluateNode(const Expression& tree,int index,const Values& values,int& budget) {
    const Real undefined=std::numeric_limits<Real>::quiet_NaN();
    if (--budget<0) return undefined;
    const auto& node=tree.nodes[index];
    const auto& op=node.op;
    if (node.args.empty()) {
        if (op=="pi") return pi;
        if (op=="e") return std::exp(1.0L);
        if (op=="ans") return values.ans;
        if (op=="mem") return values.mem;
        if (op=="x") return values.x;
        if (op=="y") return values.y;
        if (op=="z") return values.z;
        if (op=="t") return values.t;
        return node.number;
    }
    const Real a=evaluateNode(tree,node.args[0],values,budget);
    const Real b=node.args.size()>=2 ? evaluateNode(tree,node.args[1],values,budget) : 0;
    if (!std::isfinite(a) || !std::isfinite(b)) return undefined;
    if (op=="sum" || op=="prod") {
        if (a!=std::trunc(a) || b!=std::trunc(b) || std::abs(a)>1e9L || std::abs(b)>1e9L || b-a>=512)
            return undefined;
        const bool product=op=="prod";
        Real total=product ? 1 : 0;
        Values local=values;
        for (long long i=static_cast<long long>(a);i<=static_cast<long long>(b);++i) {
            local.t=i;
            const Real next=evaluateNode(tree,node.args[2],local,budget);
            total=product ? total*next : total+next;
            if (!std::isfinite(total)) return undefined;
        }
        return total;
    }
    const Real angle=values.degrees ? pi/180 : 1;
    if (op=="+") return a+b;
    if (op=="-") return a-b;
    if (op=="*") return a*b;
    if (op=="/") return a/b;
    if (op=="^") return std::pow(a,b);
    if (op=="neg") return -a;
    if (op=="pct") return a/100;
    if (op=="mod") return std::fmod(a,b);
    if (op=="min") return std::min(a,b);
    if (op=="max") return std::max(a,b);
    if (op=="sin") return std::sin(a*angle);
    if (op=="cos") return std::cos(a*angle);
    if (op=="tan" || op=="sec" || op=="csc" || op=="cot") {
        const Real sine=std::sin(a*angle), cosine=std::cos(a*angle);
        const Real denominator=op=="tan" || op=="sec" ? cosine : sine;
        if (std::abs(denominator)<8*std::numeric_limits<Real>::epsilon())
            return std::numeric_limits<Real>::quiet_NaN();
        return (op=="tan" ? sine : op=="cot" ? cosine : 1)/denominator;
    }
    if (op=="asin") return std::asin(a)/angle;
    if (op=="acos") return std::acos(a)/angle;
    if (op=="atan") return std::atan(a)/angle;
    if (op=="sinh") return std::sinh(a);
    if (op=="cosh") return std::cosh(a);
    if (op=="tanh") return std::tanh(a);
    if (op=="asinh") return std::asinh(a);
    if (op=="acosh") return std::acosh(a);
    if (op=="atanh") return std::atanh(a);
    if (op=="sqrt") return std::sqrt(a);
    if (op=="cbrt") return std::cbrt(a);
    if (op=="root") return nthRoot(a,b);
    if (op=="abs") return std::abs(a);
    if (op=="ln") return std::log(a);
    if (op=="log2") return std::log2(a);
    if (op=="log10" || (op=="log" && node.args.size()==1)) return std::log10(a);
    if (op=="log") return std::log(b)/std::log(a);
    if (op=="exp") return std::exp(a);
    if (op=="powten") return std::pow(10.0L,a);
    if (op=="floor") return std::floor(a);
    if (op=="ceil") return std::ceil(a);
    if (op=="round") return std::round(a);
    if (op=="trunc") return std::trunc(a);
    if (op=="inv") return 1/a;
    return integerOperation(op,a,b);
}

Real evaluate(const Expression& tree,int index,const Values& values={}) {
    int budget=8192;
    return evaluateNode(tree,index,values,budget);
}

std::string normalize(const std::string& input) {
    static const std::array<std::pair<std::string,std::string>,10> symbols{{
        {"×","*"},{"÷","/"},{"−","-"},{"π","pi"},{"²","^2"},{"³","^3"},
        {"（","("},{"）",")"},{"＝","="},{"√","sqrt"}
    }};
    std::string result=input;
    for (const auto& pair : symbols) {
        size_t pos=0;
        while ((pos=result.find(pair.first,pos))!=std::string::npos) {
            result.replace(pos,pair.first.size(),pair.second);
            pos+=pair.second.size();
        }
    }
    return result;
}

const SDL_Color ink{236,242,246,255}, muted{166,188,202,255};
const SDL_Color background{16,27,38,255}, surface{27,44,59,255};
const SDL_Color keyColor{41,63,80,255}, accent{112,231,198,255};

class Screen {
    bool video=false, text=false;
public:
    SDL_Window* window=nullptr;
    SDL_Renderer* renderer=nullptr;
    TTF_Font* font=nullptr;
    struct Button { SDL_Rect rect; std::string id; };
    std::vector<Button> buttons;

    bool open(const char* title, int width, int height) {
        SDL_SetHint(SDL_HINT_TOUCH_MOUSE_EVENTS,"1");
        video=SDL_Init(SDL_INIT_VIDEO)==0;
        if (!video || TTF_Init()!=0) return false;
        text=true;
        window=SDL_CreateWindow(title,SDL_WINDOWPOS_CENTERED,SDL_WINDOWPOS_CENTERED,
                                width,height,SDL_WINDOW_SHOWN|SDL_WINDOW_RESIZABLE);
        if (!window) return false;
        renderer=SDL_CreateRenderer(window,-1,SDL_RENDERER_ACCELERATED|SDL_RENDERER_PRESENTVSYNC);
        if (!renderer) renderer=SDL_CreateRenderer(window,-1,SDL_RENDERER_SOFTWARE);
        if (!renderer || SDL_RenderSetLogicalSize(renderer,width,height)!=0) return false;
        const char* fonts[]{"/system/fonts/Roboto-Regular.ttf","/system/fonts/RobotoStatic-Regular.ttf",
                           "/sdcard/Roboto-Regular.ttf","/system/fonts/NotoSans-Regular.ttf",
                           "C:/Windows/Fonts/segoeui.ttf","/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf"};
        for (const char* path : fonts) if ((font=TTF_OpenFont(path,22))) return true;
        return false;
    }

    ~Screen() {
        if (font) TTF_CloseFont(font);
        if (renderer) SDL_DestroyRenderer(renderer);
        if (window) SDL_DestroyWindow(window);
        if (text) TTF_Quit();
        if (video) SDL_Quit();
    }

    void color(SDL_Color c) { SDL_SetRenderDrawColor(renderer,c.r,c.g,c.b,c.a); }
    void fill(SDL_Rect rect, SDL_Color c) { color(c); SDL_RenderFillRect(renderer,&rect); }

    void start() {
        buttons.clear();
        color(background);
        SDL_RenderClear(renderer);
    }

    int measure(const std::string& value) {
        int width=0;
        TTF_SizeUTF8(font,value.c_str(),&width,nullptr);
        return width;
    }

    void label(const std::string& value, int x, int y, SDL_Color c=ink, int maxWidth=0) {
        if (value.empty()) return;
        SDL_Surface* pixels=TTF_RenderUTF8_Blended(font,value.c_str(),c);
        if (!pixels) return;
        SDL_Texture* texture=SDL_CreateTextureFromSurface(renderer,pixels);
        if (texture && pixels->w>0) {
            const int w=maxWidth>0 ? std::min(pixels->w,maxWidth) : pixels->w;
            SDL_Rect dest{x,y,w,std::max(1,pixels->h*w/pixels->w)};
            SDL_RenderCopy(renderer,texture,nullptr,&dest);
        }
        if (texture) SDL_DestroyTexture(texture);
        SDL_FreeSurface(pixels);
    }

    void button(SDL_Rect rect, const std::string& value, const std::string& id, bool active=false) {
        fill(rect,active ? accent : keyColor);
        const int w=std::min(measure(value),rect.w-10);
        label(value,rect.x+(rect.w-w)/2,rect.y+(rect.h-TTF_FontHeight(font))/2,
              active ? background : ink,rect.w-10);
        buttons.push_back({rect,id});
    }

    std::string hit(int x,int y) const {
        const SDL_Point point{x,y};
        for (const auto& button : buttons)
            if (SDL_PointInRect(&point,&button.rect)) return button.id;
        return {};
    }

    void grid(const std::vector<std::pair<std::string,std::string>>& keys,
              int x,int y,int width,int height,int columns) {
        const int rows=(static_cast<int>(keys.size())+columns-1)/columns;
        const int w=width/columns, h=height/rows;
        for (int i=0;i<static_cast<int>(keys.size());++i) {
            const auto& key=keys[i];
            button({x+i%columns*w,y+i/columns*h,w-6,h-6},key.first,key.second,key.second=="@go");
        }
    }
};

struct Editor {
    std::string value;
    size_t cursor=0;

    void reset(std::string source={}) {
        value=std::move(source);
        const auto slot=value.find('?');
        cursor=slot==std::string::npos ? value.size() : slot;
    }

    void insert(std::string source) {
        source=normalize(source);
        if (source.size()+value.size()>480) return;
        const size_t slot=source.find('?');
        value.replace(cursor,cursor<value.size() && value[cursor]=='?' ? 1 : 0,source);
        cursor+=slot==std::string::npos ? source.size() : slot;
    }

    size_t previous(size_t pos) const {
        if (pos) --pos;
        while (pos && (static_cast<unsigned char>(value[pos])&0xc0)==0x80) --pos;
        return pos;
    }

    size_t following(size_t pos) const {
        if (pos<value.size()) ++pos;
        while (pos<value.size() && (static_cast<unsigned char>(value[pos])&0xc0)==0x80) ++pos;
        return pos;
    }

    void nextSlot() {
        auto next=value.find('?',cursor+1);
        if (next==std::string::npos) next=value.find('?');
        cursor=next==std::string::npos ? value.size() : next;
    }

    void backspace() {
        const auto start=previous(cursor);
        value.erase(start,cursor-start);
        cursor=start;
    }

    bool key(SDL_Keycode key) {
        if (key==SDLK_BACKSPACE) backspace();
        else if (key==SDLK_DELETE) value.erase(cursor,following(cursor)-cursor);
        else if (key==SDLK_LEFT) cursor=previous(cursor);
        else if (key==SDLK_RIGHT) cursor=following(cursor);
        else if (key==SDLK_HOME) cursor=0;
        else if (key==SDLK_END) cursor=value.size();
        else if (key==SDLK_TAB) nextSlot();
        else return false;
        return true;
    }

    bool action(const std::string& id) {
        if (id=="@left") key(SDLK_LEFT);
        else if (id=="@right") key(SDLK_RIGHT);
        else if (id=="@slot") nextSlot();
        else if (id=="@back") backspace();
        else if (id=="@clear") reset();
        else if (!id.empty() && id[0]!='@') insert(id);
        else return false;
        return true;
    }

    void draw(Screen& screen,SDL_Rect rect,const std::string& hint) const {
        screen.fill(rect,surface);
        size_t start=previous(cursor);
        while (start<cursor && screen.measure(value.substr(start,cursor-start))>rect.w-32)
            start=following(start);
        while (start>0 && screen.measure(value.substr(previous(start),cursor-previous(start)))<=rect.w-32)
            start=previous(start);
        const SDL_Rect clip{rect.x+12,rect.y,rect.w-24,rect.h};
        SDL_RenderSetClipRect(screen.renderer,&clip);
        const int y=rect.y+(rect.h-TTF_FontHeight(screen.font))/2;
        screen.label(value.empty() ? hint : value.substr(start),rect.x+12,y,value.empty() ? muted : ink);
        const int x=rect.x+12+screen.measure(value.substr(start,cursor-start));
        screen.fill({x,y+2,2,TTF_FontHeight(screen.font)-4},accent);
        SDL_RenderSetClipRect(screen.renderer,nullptr);
    }
};

void editorButtons(Screen& screen, int x, int y, int width) {
    screen.grid({{"<","@left"},{">","@right"},{"Slot","@slot"},{"Del","@back"},
                 {"Clear","@clear"},{"Keys","@keyboard"}},x,y,width,44,6);
}

void toggleKeyboard() {
    if (SDL_IsTextInputActive()) SDL_StopTextInput();
    else SDL_StartTextInput();
}

using Keys=std::vector<std::pair<std::string,std::string>>;

const Keys numberKeys{
    {"7","7"},{"8","8"},{"9","9"},{"÷","/"},
    {"4","4"},{"5","5"},{"6","6"},{"×","*"},
    {"1","1"},{"2","2"},{"3","3"},{"−","-"},
    {"0","0"},{".","."},{",",","},{"+","+"}
};

const Keys templates{
    {"Fraction","(?)/(?)"},{"Power","(?)^(?)"},{"Root","root(?,?)"},{"Log base","log(?,?)"},
    {"sqrt","sqrt(?)"},{"abs","abs(?)"},{"sin","sin(?)"},{"cos","cos(?)"},
    {"tan","tan(?)"},{"ln","ln(?)"},{"exp","exp(?)"},{"1/x","inv(?)"},
    {"(", "("},{")", ")"},{"π","pi"},{"e","e"}
};

std::string errorMessage() {
    const char* message=SDL_GetError();
    return message && *message ? message : "SDL2 or font initialization failed";
}

const SDL_Rect graph{20,65,625,665};
const std::array<SDL_Color,6> colors{accent,SDL_Color{240,186,105,255},
    SDL_Color{170,169,255,255},SDL_Color{249,135,160,255},
    SDL_Color{119,194,255,255},SDL_Color{225,224,134,255}};

enum class CurveType { Explicit, Implicit, Parametric };

std::vector<std::string> split(const std::string& text,char delimiter) {
    std::vector<std::string> parts;
    size_t start=0;
    for (size_t end=text.find(delimiter);end!=std::string::npos;end=text.find(delimiter,start)) {
        parts.push_back(text.substr(start,end-start));
        start=end+1;
    }
    parts.push_back(text.substr(start));
    return parts;
}

bool uses(const Expression& expression,const std::string& variable) {
    return usesSymbol(expression,expression.root,variable);
}

Real constant(const std::string& text) {
    const Expression value(text);
    for (const auto* name : {"x","y","z","t","mem","ans"})
        if (uses(value,name)) throw std::runtime_error("Expected a constant parameter bound");
    return evaluate(value,value.root);
}

struct Curve {
    CurveType type;
    Expression lhs, rhs;
    std::string source;
    Real from=0, to=2*pi;

    static Curve parse(const std::string& source) {
        std::string compact=source;
        compact.erase(std::remove_if(compact.begin(),compact.end(),[](unsigned char c) {
            return std::isspace(c);
        }),compact.end());
        const auto parts=split(compact,';');
        if (parts.size()==2 || parts.size()==4) {
            if (parts[0].rfind("x=",0)!=0 || parts[1].rfind("y=",0)!=0)
                throw std::runtime_error("Use x=f(t);y=g(t);min;max");
            Curve curve{CurveType::Parametric,Expression(parts[0].substr(2)),
                        Expression(parts[1].substr(2)),source};
            if (parts.size()==4) {
                curve.from=constant(parts[2]); curve.to=constant(parts[3]);
            }
            if (!std::isfinite(curve.from) || !std::isfinite(curve.to) ||
                !std::isfinite(curve.to-curve.from) || curve.from>=curve.to)
                throw std::runtime_error("Invalid parameter interval");
            curve.validate("t");
            return curve;
        }
        if (parts.size()!=1) throw std::runtime_error("Invalid plot format");
        const auto sides=split(compact,'=');
        if (sides.size()==1) {
            Curve curve{CurveType::Explicit,Expression(sides[0]),Expression("0"),source};
            curve.validate("x");
            return curve;
        }
        if (sides.size()!=2) throw std::runtime_error("Use one equals sign");
        if (sides[0]=="y" || sides[0]=="f(x)") {
            Curve curve{CurveType::Explicit,Expression(sides[1]),Expression("0"),source};
            if (!uses(curve.lhs,"y")) { curve.validate("x"); return curve; }
            if (sides[0]=="f(x)") throw std::runtime_error("Use only x in f(x)");
        }
        Curve curve{CurveType::Implicit,Expression(sides[0]),Expression(sides[1]),source};
        curve.validate("xy");
        return curve;
    }

    void validate(const std::string& allowed) const {
        for (const auto* name : {"x","y","z","t","mem","ans"})
            if (allowed.find(name)==std::string::npos && (uses(lhs,name) || uses(rhs,name)))
                throw std::runtime_error("Unexpected symbol: "+std::string(name));
    }
};

struct Point { Real x,y; };

template<class Sample>
std::vector<Real> axisRoots(const Sample& sample,Real start,Real end,int count,
                            const std::function<bool(Real)>& exactBoundary={}) {
    std::vector<Real> roots;
    if (!(start<end)) return roots;
    const Real step=(end-start)/count;
    std::vector<Real> values(count+1);
    const auto position=[&](int i) { return i==count ? end : start+i*step; };
    for (int i=0;i<=count;++i) values[i]=sample(position(i));
    const auto nonzero=[](Real y){return std::isfinite(y) && y!=0;};
    const auto crosses=[&](Real a,Real b) {
        return nonzero(a) && nonzero(b) && (a<0)!=(b<0);
    };
    const auto add=[&](Real x) {
        if (roots.empty() || std::abs(x-roots.back())>step*1e-5L) roots.push_back(x);
    };
    for (int i=0;i<=count;++i) {
        const Real y=values[i];
        if (y==0 && (i==0 || nonzero(values[i-1])) && (i==count || nonzero(values[i+1]))) {
            add(position(i));
        } else if (i>0 && crosses(values[i-1],y)) {
            Real a=position(i-1), b=position(i), fa=values[i-1], fb=y;
            const Real tolerance=std::min(std::abs(fa),std::abs(fb))*1e-9L;
            bool continuous=true;
            for (int repeat=0;repeat<64;++repeat) {
                const Real mid=a+(b-a)/2;
                if (mid==a || mid==b) break;
                const Real fm=sample(mid);
                if (!std::isfinite(fm)) { continuous=false; break; }
                if (fm==0) { a=b=mid; fa=fb=0; break; }
                if ((fa<0)==(fm<0)) { a=mid; fa=fm; }
                else { b=mid; fb=fm; }
            }
            if (continuous) {
                const Real x=std::abs(fa)<=std::abs(fb) ? a : b;
                const Real error=std::min(std::abs(fa),std::abs(fb));
                const Real before=sample(std::max(start,x-step/1024));
                const Real after=sample(std::min(end,x+step/1024));
                const Real nearby=nonzero(before) && nonzero(after)
                    ? std::min(std::abs(before),std::abs(after))*1e-7L : 0;
                if (error<=std::max(tolerance,nearby)) add(x);
            }
        } else if (i>0 && i<count && nonzero(values[i-1]) && nonzero(y) &&
                   nonzero(values[i+1]) && !crosses(values[i-1],y) && !crosses(y,values[i+1]) &&
                   std::abs(y)<std::abs(values[i-1]) && std::abs(y)<=std::abs(values[i+1])) {
            Real a=position(i-1), b=position(i+1);
            const Real tolerance=std::min(std::abs(values[i-1]),std::abs(values[i+1]))*1e-11L;
            for (int repeat=0;repeat<72;++repeat) {
                const Real left=a+(b-a)/3, right=b-(b-a)/3;
                const Real fl=sample(left), fr=sample(right);
                if (!std::isfinite(fl) || !std::isfinite(fr)) { a=b=position(i); break; }
                if (std::abs(fl)<std::abs(fr)) b=right;
                else a=left;
            }
            const Real mid=a+(b-a)/2;
            if (std::abs(sample(mid))<=tolerance) add(mid);
        } else if (i>0 && std::isfinite(values[i-1])!=std::isfinite(y)) {
            Real finite=std::isfinite(y) ? position(i) : position(i-1);
            Real invalid=std::isfinite(y) ? position(i-1) : position(i);
            for (int repeat=0;repeat<64;++repeat) {
                const Real mid=finite+(invalid-finite)/2;
                if (mid==finite || mid==invalid) break;
                if (std::isfinite(sample(mid))) finite=mid;
                else invalid=mid;
            }
            const Real edge=sample(finite);
            const Real nearby=std::isfinite(y) ? y : values[i-1];
            if (edge==0 || (exactBoundary && std::abs(edge)<std::abs(nearby)*1e-5L && exactBoundary(finite)))
                add(finite);
        }
    }
    return roots;
}

using Integer=long long;
constexpr Integer rationalLimit=1000000000;

struct Unsupported : std::runtime_error { using std::runtime_error::runtime_error; };

struct Rational {
    Integer n,d;
    Rational(Integer numerator=0,Integer denominator=1) : n(numerator),d(denominator) {
        if (!d) throw std::domain_error("Division by zero");
        if (d<0) { n=-n; d=-d; }
        const Integer divisor=std::gcd(n,d);
        n/=divisor;
        d/=divisor;
        if (std::abs(n)>rationalLimit || d>rationalLimit)
            throw Unsupported("Exact coefficients exceed the supported range");
    }
    std::string str() const { return std::to_string(n)+(d==1 ? "" : "/"+std::to_string(d)); }
};

Rational operator-(Rational value) { return {-value.n,value.d}; }
Rational operator+(Rational a,Rational b) { return {a.n*b.d+b.n*a.d,a.d*b.d}; }
Rational operator-(Rational a,Rational b) { return a+(-b); }
Rational operator*(Rational a,Rational b) { return {a.n*b.n,a.d*b.d}; }
Rational operator/(Rational a,Rational b) { return {a.n*b.d,a.d*b.n}; }

Rational literal(const std::string& text) {
    if (text.empty() || (!digit(text[0]) && text[0]!='.')) throw Unsupported("Non-rational coefficient");
    const auto exponentPos=text.find_first_of("eE");
    std::string digits=text.substr(0,exponentPos);
    const auto point=digits.find('.');
    int exponent=point==std::string::npos ? 0 : -static_cast<int>(digits.size()-point-1);
    if (point!=std::string::npos) digits.erase(point,1);
    if (digits.find_first_not_of('0')==std::string::npos) return 0;
    if (exponentPos!=std::string::npos) {
        try { exponent+=std::clamp(std::stoi(text.substr(exponentPos+1)),-500,500); }
        catch (const std::exception&) { throw Unsupported("Exponent outside exact range"); }
    }
    while (digits.size()>1 && digits.back()=='0') { digits.pop_back(); ++exponent; }
    const auto start=digits.find_first_not_of('0');
    digits.erase(0,start);
    if (digits.size()>18 || std::abs(exponent)>18) throw Unsupported("Literal outside exact range");
    Integer value=std::stoll(digits), denominator=1;
    if (exponent<0) {
        for (int i=0;i<-exponent;++i) denominator*=10;
    } else {
        for (int i=0;i<exponent;++i) {
            if (value>rationalLimit/10) throw Unsupported("Literal outside exact range");
            value*=10;
        }
    }
    return {value,denominator};
}

using Poly=std::vector<Rational>;

Poly trim(Poly p) {
    while (!p.empty() && p.back().n==0) p.pop_back();
    return p;
}

Poly plus(Poly a,const Poly& b,int sign=1) {
    a.resize(std::max(a.size(),b.size()));
    for (size_t i=0;i<b.size();++i) a[i]=a[i]+Rational(sign)*b[i];
    return trim(std::move(a));
}

Poly times(const Poly& a,const Poly& b) {
    if (a.empty() || b.empty()) return {};
    if (a.size()+b.size()>18) throw Unsupported("Polynomial degree exceeds 16");
    Poly result(a.size()+b.size()-1);
    for (size_t i=0;i<a.size();++i)
        for (size_t j=0;j<b.size();++j) result[i+j]=result[i+j]+a[i]*b[j];
    return trim(std::move(result));
}

std::pair<Poly,Poly> divide(Poly dividend,const Poly& divisor) {
    if (divisor.empty()) throw std::domain_error("Division by zero polynomial");
    if (dividend.size()<divisor.size()) return {{},std::move(dividend)};
    Poly quotient(dividend.size()-divisor.size()+1);
    while (dividend.size()>=divisor.size()) {
        const size_t shift=dividend.size()-divisor.size();
        const Rational coefficient=dividend.back()/divisor.back();
        quotient[shift]=coefficient;
        for (size_t i=0;i<divisor.size();++i)
            dividend[i+shift]=dividend[i+shift]-coefficient*divisor[i];
        dividend=trim(std::move(dividend));
    }
    return {trim(std::move(quotient)),std::move(dividend)};
}

Poly commonFactor(Poly a,Poly b) {
    if (a.size()==1 || b.size()==1) return {1};
    while (!b.empty()) {
        Poly remainder=divide(std::move(a),b).second;
        a=std::move(b);
        if (remainder.size()==1) return {1};
        b=std::move(remainder);
    }
    return a;
}

struct Fraction {
    Poly top,bottom{1};
    std::vector<Poly> excluded;
};

Fraction combine(const Fraction& a,const Fraction& b,const std::string& op) {
    Fraction result;
    result.excluded=a.excluded;
    result.excluded.insert(result.excluded.end(),b.excluded.begin(),b.excluded.end());
    if (op=="/") {
        if (b.top.empty()) throw std::domain_error("A denominator is identically zero");
        if (b.top.size()>1) result.excluded.push_back(b.top);
        result.top=times(a.top,b.bottom);
        result.bottom=times(a.bottom,b.top);
    } else {
        result.bottom=times(a.bottom,b.bottom);
        if (op=="*") result.top=times(a.top,b.top);
        else result.top=plus(times(a.top,b.bottom),times(b.top,a.bottom),op=="-" ? -1 : 1);
    }
    return result;
}

Fraction rationalExpression(const Expression& expression,int index) {
    const auto& node=expression.nodes[index];
    const auto& op=node.op;
    if (op=="x") return {{0,1},{1},{}};
    if (node.args.empty()) return {trim({literal(op)}),{1},{}};
    auto a=rationalExpression(expression,node.args[0]);
    if (op=="neg" || op=="pct") {
        for (auto& value : a.top) value=op=="neg" ? -value : value/100;
        return a;
    }
    if (op=="inv") return combine({{1},{1},{}},a,"/");
    if (op!="+" && op!="-" && op!="*" && op!="/" && op!="^")
        throw Unsupported("Use symbolic inversion or numerical search");
    const auto b=rationalExpression(expression,node.args[1]);
    if (op!="^") return combine(a,b,op);
    if (b.top.size()>1 || b.bottom.size()!=1 || !b.excluded.empty())
        throw Unsupported("Nonconstant polynomial exponent");
    const Rational power=b.top.empty() ? Rational(0) : b.top[0]/b.bottom[0];
    if (power.d!=1 || std::abs(power.n)>16) throw Unsupported("Exponent outside polynomial range");
    if (power.n<0) a=combine({{1},{1},{}},a,"/");
    Fraction result{{1},{1},a.excluded};
    for (Integer i=0;i<std::abs(power.n);++i) {
        result.top=times(result.top,a.top);
        result.bottom=times(result.bottom,a.bottom);
    }
    return result;
}

std::pair<Integer,Integer> radicalParts(Integer radicand) {
    Integer outside=1, inside=1;
    for (Integer i=2;i<=radicand/i && i<=20000;++i) {
        while (radicand%(i*i)==0) { outside*=i; radicand/=i*i; }
        if (radicand%i==0) { inside*=i; radicand/=i; }
    }
    const auto root=static_cast<Integer>(std::llround(std::sqrt(static_cast<Real>(radicand))));
    if (root*root==radicand) outside*=root;
    else inside*=radicand;
    return {outside,inside};
}

std::string symbolProduct(Rational factor,const std::string& symbol) {
    return (factor.n==1 ? "" : std::to_string(factor.n)+"*")+symbol+
           (factor.d==1 ? "" : "/"+std::to_string(factor.d));
}

std::vector<std::string> quadratic(const Poly& p,bool complexRoots) {
    const auto a=p[2],b=p[1],c=p[0];
    const auto center=-b/(Rational(2)*a);
    const auto discriminant=b*b-Rational(4)*a*c;
    if (discriminant.n==0) return {center.str()};
    if (discriminant.n<0 && !complexRoots) return {};
    const auto parts=radicalParts(std::abs(discriminant.n)*discriminant.d);
    const auto shift=Rational(parts.first,discriminant.d)/(Rational(2)*Rational(std::abs(a.n),a.d));
    if (discriminant.n>0 && parts.second==1)
        return {(center-shift).str(),(center+shift).str()};
    const std::string radical=parts.second==1 ? "" : "sqrt("+std::to_string(parts.second)+")";
    const std::string term=symbolProduct(shift,discriminant.n<0 ? (radical.empty() ? "i" : "i*"+radical) : radical);
    if (center.n==0) return {"-"+term,term};
    return {center.str()+" - "+term,center.str()+" + "+term};
}

std::vector<Integer> factors(Integer value) {
    std::vector<Integer> result;
    for (Integer i=1;i<=value/i;++i) if (value%i==0) {
        result.push_back(i);
        if (i!=value/i) result.push_back(value/i);
    }
    return result;
}

bool removeRationalRoot(Poly& p,Rational& root) {
    if (!p[0].n) { root=0; p.erase(p.begin()); return true; }
    Integer multiplier=1;
    for (const auto value : p) {
        multiplier=multiplier/std::gcd(multiplier,value.d)*value.d;
        if (multiplier>rationalLimit) return false;
    }
    const auto first=std::abs(p.front().n*(multiplier/p.front().d));
    const auto last=std::abs(p.back().n*(multiplier/p.back().d));
    if (first>rationalLimit || last>rationalLimit) return false;
    const auto numerators=factors(first), denominators=factors(last);
    for (const auto q : denominators) for (const auto r : numerators) {
        if (std::gcd(r,q)!=1) continue;
        for (const int sign : {-1,1}) {
            const Rational candidate{sign*r,q};
            Real rough=0, magnitude=0;
            const Real x=static_cast<Real>(candidate.n)/candidate.d;
            for (auto value=p.rbegin();value!=p.rend();++value) {
                rough=rough*x+static_cast<Real>(value->n)/value->d;
                magnitude=magnitude*std::abs(x)+std::abs(static_cast<Real>(value->n)/value->d);
            }
            if (std::abs(rough)>1e-12L*magnitude) continue;
            try {
                auto division=divide(p,{-candidate,1});
                if (division.second.empty()) {
                    p=std::move(division.first);
                    root=candidate;
                    return true;
                }
            } catch (const Unsupported&) {}
        }
    }
    return false;
}


std::string isolated(const std::string& value,const Rational& slope,const Rational& shift) {
    std::string result=value;
    if (shift.n>0) result+=" - "+shift.str();
    if (shift.n<0) result+=" + "+(-shift).str();
    if (slope.n!=slope.d) result="("+result+")/("+slope.str()+")";
    return result;
}

std::vector<std::string> inverted(const Expression& left,const Expression& right) {
    if (usesSymbol(right,right.root,"x")) return {};
    const Real target=evaluate(right,right.root);
    if (!std::isfinite(target)) throw std::domain_error("The constant side is undefined");
    const auto& top=left.nodes[left.root];
    const auto& op=top.op;
    if (top.args.empty()) return {};
    int variable=top.args[0];
    bool exponent=false;
    if (op=="^" && top.args.size()==2 && !usesSymbol(left,variable,"x")) {
        exponent=true;
        variable=top.args[1];
    }
    if (op=="log" && top.args.size()==2) variable=top.args[1];
    const auto affine=rationalExpression(left,variable);
    if (affine.top.size()!=2 || affine.bottom.size()!=1 || !affine.excluded.empty()) return {};
    const auto slope=affine.top[1]/affine.bottom[0], shift=affine.top[0]/affine.bottom[0];
    if (!slope.n) return {};
    auto targetText=[&]() {
        const auto rhs=rationalExpression(right,right.root);
        return (rhs.top.empty() ? Rational(0) : rhs.top[0]/rhs.bottom[0]).str();
    };
    const auto solveRational=[&](Rational value) { return ((value-shift)/slope).str(); };
    const auto exact=[&](const std::string& value) {
        return std::vector<std::string>{isolated(value,slope,shift)};
    };
    const std::vector<std::string> noReal{};
    if (op=="abs" || op=="sqrt") {
        if (target<0) return noReal;
        const auto rhs=rationalExpression(right,right.root);
        const auto r=rhs.top.empty() ? Rational(0) : rhs.top[0]/rhs.bottom[0];
        if (op=="sqrt") return {solveRational(r*r)};
        if (!r.n) return {solveRational(r)};
        return {solveRational(r),solveRational(-r)};
    }
    if (op=="ln" || op=="log" || op=="log2" || op=="log10") {
        std::string base=op=="ln" ? "e" : op=="log2" ? "2" : "10";
        if (op=="log" && top.args.size()==2) {
            const auto fraction=rationalExpression(left,top.args[0]);
            if (fraction.top.size()!=1 || fraction.bottom.size()!=1) return {};
            const auto value=fraction.top[0]/fraction.bottom[0];
            if (value.n<=0 || value.n==value.d) throw std::domain_error("Invalid logarithm base");
            base="("+value.str()+")";
        }
        if (target==0) return {solveRational(1)};
        return exact(base+"^("+targetText()+")");
    }
    if (op=="exp" || exponent) {
        std::string base;
        if (exponent) {
            const Real value=evaluate(left,top.args[0]);
            if (value<=0 || !std::isfinite(value)) return {};
            if (value==1) return {};
            if (left.nodes[top.args[0]].op!="e") {
                const auto fraction=rationalExpression(left,top.args[0]);
                if (fraction.top.size()!=1 || fraction.bottom.size()!=1) return {};
                base=(fraction.top[0]/fraction.bottom[0]).str();
            }
        }
        if (target<=0) return noReal;
        if (target==1) return {solveRational(0)};
        return exact("ln("+targetText()+")"+(base.empty() ? "" : "/ln("+base+")"));
    }
    if (op=="sin" || op=="cos" || op=="tan") {
        if (op!="tan" && std::abs(target)>1) return noReal;
        const std::string parameter=targetText();
        std::string angle="a"+op+"("+parameter+")";
        if (target==0) angle=op=="cos" ? "pi/2" : "0";
        if (parameter=="1/2" && op=="sin") angle="pi/6";
        if (parameter=="-1/2" && op=="sin") angle="-pi/6";
        if (parameter=="1/2" && op=="cos") angle="pi/3";
        if (parameter=="-1/2" && op=="cos") angle="2*pi/3";
        if (parameter=="1" && op=="tan") angle="pi/4";
        if (parameter=="-1" && op=="tan") angle="-pi/4";
        if (target==1 && op=="sin") angle="pi/2";
        if (target==1 && op=="cos") angle="0";
        if (target==-1 && op=="sin") angle="-pi/2";
        if (target==-1 && op=="cos") angle="pi";
        if (op=="tan") return {isolated(angle+" + k*pi",slope,shift)};
        if (op=="sin") {
            if (target==0) return {isolated("k*pi",slope,shift)};
            if (std::abs(target)==1)
                return {isolated(angle+" + 2*k*pi",slope,shift)};
            return {isolated(angle+" + 2*k*pi",slope,shift),
                    isolated("pi - "+angle+" + 2*k*pi",slope,shift)};
        }
        if (std::abs(target)==1)
            return {isolated(angle+" + 2*k*pi",slope,shift)};
        return {isolated(angle+" + 2*k*pi",slope,shift),
                isolated("-("+angle+") + 2*k*pi",slope,shift)};
    }
    return {};
}

std::vector<std::string> isolate(Expression left,const Expression& right) {
    try {
        const auto direct=inverted(left,right);
        if (!direct.empty()) return direct;
    } catch (const Unsupported&) {}
    const auto initial=rationalExpression(right,right.root);
    Rational target=initial.top.empty() ? Rational(0) : initial.top[0]/initial.bottom[0];
    bool changed=false;
    for (;;) {
        const auto& node=left.nodes[left.root];
        const auto& op=node.op;
        if (op=="neg") {
            target=-target;
            left.root=node.args[0];
            changed=true;
            continue;
        }
        if (op!="+" && op!="-" && op!="*" && op!="/") break;
        const bool leftVariable=usesSymbol(left,node.args[0],"x");
        const bool rightVariable=usesSymbol(left,node.args[1],"x");
        if (leftVariable==rightVariable) break;
        const auto fraction=rationalExpression(left,node.args[leftVariable ? 1 : 0]);
        const Rational constant=fraction.top.empty() ? Rational(0) : fraction.top[0]/fraction.bottom[0];
        if (op=="+") target=target-constant;
        else if (op=="-") target=leftVariable ? target+constant : constant-target;
        else if (op=="*") {
            if (!constant.n) return {};
            target=target/constant;
        } else if (leftVariable) {
            if (!constant.n) throw std::domain_error("Division by zero");
            target=target*constant;
        } else {
            if (!constant.n) return {};
            if (!target.n) return {};
            target=constant/target;
        }
        left.root=node.args[leftVariable ? 0 : 1];
        changed=true;
    }
    return changed ? inverted(left,Expression(target.str())) : std::vector<std::string>{};
}


std::vector<std::string> algebraicRoots(Fraction equation) {
    auto p=std::move(equation.top);
    for (const auto& restriction : equation.excluded) {
        while (p.size()>1) {
            const auto factor=commonFactor(p,restriction);
            if (factor.size()<=1) break;
            p=divide(std::move(p),factor).first;
        }
    }
    std::vector<std::string> values;
    while (p.size()>3) {
        Rational root;
        if (!removeRationalRoot(p,root)) break;
        values.push_back(root.str());
    }
    if (p.size()==3) {
        const auto roots=quadratic(p,false);
        values.insert(values.end(),roots.begin(),roots.end());
    } else if (p.size()==2) {
        values.push_back((-p[0]/p[1]).str());
    } else if (p.size()>3 && std::all_of(p.begin()+1,p.end()-1,[](Rational v){return !v.n;})) {
        const auto target=-p[0]/p.back();
        const size_t degree=p.size()-1;
        if (degree%2 || target.n>0) {
            const std::string root="root("+std::to_string(degree)+","+target.str()+")";
            values.push_back(root);
            if (degree%2==0) values.push_back("-"+root);
        }
    }
    return values;
}

std::optional<Rational> exactRational(const Expression& tree,int index) {
    try {
        const auto f=rationalExpression(tree,index);
        if (f.top.size()<=1 && f.bottom.size()==1 && f.excluded.empty())
            return f.top.empty() ? Rational(0) : f.top[0]/f.bottom[0];
    } catch (const Unsupported&) {}
    return {};
}

struct PiForm { Rational plain,coefficient; };

std::optional<PiForm> linearPi(const Expression& tree,int index) {
    if (const auto n=exactRational(tree,index)) return PiForm{*n,0};
    const auto& node=tree.nodes[index];
    const auto& op=node.op;
    if (op=="pi") return PiForm{0,1};
    if (op=="neg") {
        if (const auto a=linearPi(tree,node.args[0])) return PiForm{-a->plain,-a->coefficient};
        return {};
    }
    if (op!="+" && op!="-" && op!="*" && op!="/") return {};
    const auto a=linearPi(tree,node.args[0]),b=linearPi(tree,node.args[1]);
    if (!a || !b) return {};
    if (op=="+") return PiForm{a->plain+b->plain,a->coefficient+b->coefficient};
    if (op=="-") return PiForm{a->plain-b->plain,a->coefficient-b->coefficient};
    if (op=="/" && !b->coefficient.n && b->plain.n)
        return PiForm{a->plain/b->plain,a->coefficient/b->plain};
    if (op=="*" && !a->coefficient.n) return PiForm{a->plain*b->plain,a->plain*b->coefficient};
    if (op=="*" && !b->coefficient.n) return PiForm{a->plain*b->plain,a->coefficient*b->plain};
    return {};
}

std::string piText(const PiForm& form) {
    if (!form.coefficient.n) return form.plain.str();
    const bool negative=form.coefficient.n<0;
    const Rational magnitude{std::abs(form.coefficient.n),form.coefficient.d};
    const auto term=symbolProduct(magnitude,"pi");
    if (!form.plain.n) return negative ? "-"+term : term;
    return form.plain.str()+(negative ? " - " : " + ")+term;
}

std::string trigText(const std::string& op,const PiForm& form) {
    if (form.plain.n) return {};
    const auto multiple=form.coefficient*12;
    if (multiple.d!=1) return {};
    const int phase=static_cast<int>((multiple.n%24+24)%24);
    const int half=phase%12, slot=std::min(half,12-half);
    static const char* sine[]{"0","(sqrt(6)-sqrt(2))/4","1/2","sqrt(2)/2","sqrt(3)/2","(sqrt(6)+sqrt(2))/4","1"};
    static const char* cosine[]{"1","(sqrt(6)+sqrt(2))/4","sqrt(3)/2","sqrt(2)/2","1/2","(sqrt(6)-sqrt(2))/4","0"};
    static const char* tangent[]{"0","2-sqrt(3)","sqrt(3)/3","1","sqrt(3)","2+sqrt(3)",""};
    const int s=phase<=12 ? 1 : -1, c=phase<6 || phase>18 ? 1 : -1;
    const std::string result=(op=="sin" ? sine : op=="cos" ? cosine : tangent)[slot];
    const int sign=op=="sin" ? s : op=="cos" ? c : s*c;
    if (result.empty() || result=="0" || sign>0) return result;
    return op=="tan" && (slot==1 || slot==5) ? "-("+result+")" : "-"+result;
}

std::string exactConstant(const Expression& tree,int index) {
    if (const auto n=exactRational(tree,index)) return n->str();
    if (const auto form=linearPi(tree,index)) return piText(*form);
    const auto& node=tree.nodes[index];
    const auto& op=node.op;
    if (node.args.empty()) return op;
    if (op=="sin" || op=="cos" || op=="tan") {
        if (const auto form=linearPi(tree,node.args[0])) {
            const auto exact=trigText(op,*form);
            if (!exact.empty()) return exact;
        }
    }
    std::vector<std::string> args;
    for (const int arg : node.args) args.push_back(exactConstant(tree,arg));
    if (op=="sqrt") {
        const Expression inner(args[0]);
        const auto n=exactRational(inner,inner.root);
        if (n && n->n>=0) {
            if (!n->n) return "0";
            const auto parts=radicalParts(n->n*n->d);
            const Rational multiplier{parts.first,n->d};
            if (parts.second==1) return multiplier.str();
            return symbolProduct(multiplier,"sqrt("+std::to_string(parts.second)+")");
        }
    }
    if ((op=="ln" || op=="log10" || op=="log2" || op=="log") && args.back()=="1") return "0";
    if (op=="ln" && args[0]=="e") return "1";
    if (op=="exp" && args[0]=="0") return "1";
    if (op=="abs" || op=="cbrt") {
        const Expression inner(args[0]);
        if (const auto n=exactRational(inner,inner.root)) {
            if (op=="abs") return Rational(std::abs(n->n),n->d).str();
            const auto a=static_cast<Integer>(std::llround(std::cbrt(static_cast<Real>(n->n))));
            const auto b=static_cast<Integer>(std::llround(std::cbrt(static_cast<Real>(n->d))));
            if (a*a*a==n->n && b*b*b==n->d) return Rational(a,b).str();
        }
    }
    if ((op=="+" || op=="-") && args[1]=="0") return args[0];
    if (op=="+" && args[0]=="0") return args[1];
    if (op=="*" && (args[0]=="0" || args[1]=="0")) return "0";
    if (op=="*" && args[0]=="1") return args[1];
    if ((op=="*" || op=="/" || op=="^") && args[1]=="1") return args[0];
    std::string arithmetic;
    if (op=="neg") {
        int depth=0;
        bool sum=false;
        for (size_t i=0;i<args[0].size();++i) {
            const char c=args[0][i];
            if (c=='(') ++depth;
            else if (c==')') --depth;
            else if (!depth && i && (c=='+' || c=='-') &&
                     args[0][i-1]!='e' && args[0][i-1]!='E') sum=true;
        }
        if (sum) arithmetic="-("+args[0]+")";
        else if (args[0].front()=='-') arithmetic=args[0].substr(1);
        else arithmetic="-"+args[0];
    }
    else if (op=="pct") arithmetic="("+args[0]+")/100";
    else if (op=="!" || op=="!!") return "("+args[0]+")"+op;
    else if (op=="+" || op=="-" || op=="*" || op=="/" || op=="^")
        arithmetic="("+args[0]+")"+op+"("+args[1]+")";
    else {
        std::string result=op+"(";
        for (size_t i=0;i<args.size();++i) result+=(i ? "," : "")+args[i];
        return result+")";
    }
    if (arithmetic.size()<=480) {
        const Expression compact(arithmetic);
        if (const auto form=linearPi(compact,compact.root)) return piText(*form);
    }
    return arithmetic;
}

Expression replaceSymbol(const Expression& tree,const std::string& symbol,const Expression& replacement) {
    Expression result=tree;
    const int offset=static_cast<int>(result.nodes.size());
    for (auto node : replacement.nodes) {
        for (int& index : node.args) index+=offset;
        result.nodes.push_back(std::move(node));
    }
    for (int i=0;i<offset;++i)
        if (result.nodes[i].op==symbol) result.nodes[i]=result.nodes[offset+replacement.root];
    return result;
}

std::vector<std::string> independentRoots(Expression left,Expression right) {
    try {
        return algebraicRoots(combine(rationalExpression(left,left.root),rationalExpression(right,right.root),"-"));
    } catch (const Unsupported&) {}
    if (usesSymbol(right,right.root,"x")) std::swap(left,right);
    if (usesSymbol(right,right.root,"x")) return {};
    const auto target=exactRational(right,right.root);
    if (target) {
        const auto& node=left.nodes[left.root];
        const auto& op=node.op;
        if ((op=="abs" && !target->n) || (op=="sqrt" && target->n>=0) ||
            op=="cbrt" || (op=="ln" && !target->n)) {
            Rational reduced=0;
            if (op=="ln") reduced=1;
            if (op=="sqrt" || op=="cbrt") reduced=*target * *target;
            if (op=="cbrt") reduced=reduced * *target;
            try {
                const Expression constantSide(reduced.str());
                return algebraicRoots(combine(rationalExpression(left,node.args[0]),
                                              rationalExpression(constantSide,constantSide.root),"-"));
            } catch (const Unsupported&) {}
        }
    }
    return isolate(left,right);
}

std::string substituteIndex(const std::string& text,Integer k) {
    const std::string number="("+std::to_string(k)+")";
    std::string result;
    for (const char c : text) result+=c=='k' ? number : std::string(1,c);
    return result;
}

std::optional<Expression> matchingRoot(const Expression& left,const Expression& right,Real guess) {
    std::optional<Expression> best;
    Real distance=1e-8L+64*std::numeric_limits<Real>::epsilon()*std::abs(guess);
    for (const auto& root : independentRoots(left,right)) {
        std::string concrete=root;
        if (root.find('k')!=std::string::npos) {
            const Real first=constant(substituteIndex(root,0)), step=constant(substituteIndex(root,1))-first;
            if (step==0) continue;
            const Real k=std::round((guess-first)/step);
            if (!std::isfinite(k) || std::abs(k)>rationalLimit) continue;
            concrete=substituteIndex(root,static_cast<Integer>(k));
        }
        Expression candidate(concrete);
        const Real value=evaluate(candidate,candidate.root);
        if (!(std::abs(value-guess)<distance)) continue;
        Values v;
        v.x=value;
        Real a=evaluate(left,left.root,v), b=evaluate(right,right.root,v);
        const auto& lhs=left.nodes[left.root];
        const auto& rhs=right.nodes[right.root];
        if (lhs.op=="sqrt" && !usesSymbol(right,right.root,"x") && b>=0) {
            a=evaluate(left,lhs.args[0],v);
            b*=b;
        } else if (rhs.op=="sqrt" && !usesSymbol(left,left.root,"x") && a>=0) {
            b=evaluate(right,rhs.args[0],v);
            a*=a;
        }
        if (!std::isfinite(a) || !std::isfinite(b) ||
            std::abs(a-b)>1e-10L*std::max({1.0L,std::abs(a),std::abs(b)})) continue;
        distance=std::abs(value-guess);
        best=std::move(candidate);
    }
    return best;
}

std::string exactTypography(std::string text) {
    for (size_t pos=0;(pos=text.find("sqrt(",pos))!=std::string::npos;) {
        size_t end=pos+5;
        while (end<text.size() && digit(text[end])) ++end;
        if (end>pos+5 && end<text.size() && text[end]==')') {
            text.erase(end,1);
            text.replace(pos,5,"√");
        } else text.replace(pos,4,"√");
        pos+=3;
    }
    for (size_t pos=0;(pos=text.find("pi",pos))!=std::string::npos;pos+=2) text.replace(pos,2,"π");
    for (size_t pos=0;(pos=text.find('*',pos))!=std::string::npos;pos+=2) text.replace(pos,1,"·");
    return text;
}

struct AxisSample { bool xAxis; Real parameter; };

std::optional<Expression> axisRoot(const Curve& curve,bool xAxis,Real guess) {
    const Expression zero("0"), variable("x");
    if (curve.type==CurveType::Explicit) return matchingRoot(curve.lhs,zero,guess);
    if (curve.type==CurveType::Parametric) {
        const auto& find=xAxis ? curve.rhs : curve.lhs;
        for (const auto& node : find.nodes) if (node.op=="sum" || node.op=="prod") return {};
        return matchingRoot(replaceSymbol(find,"t",variable),zero,guess);
    }
    const auto reduce=[&](const Expression& side) {
        if (xAxis) return replaceSymbol(side,"y",zero);
        return replaceSymbol(replaceSymbol(side,"x",zero),"y",variable);
    };
    return matchingRoot(reduce(curve.lhs),reduce(curve.rhs),guess);
}

struct MarkedPoint {
    Point position;
    size_t curve;
    std::optional<size_t> other;
    std::optional<AxisSample> axis;
};

struct Segment {
    Point start,end;
    std::array<int,4> pixels;
};

std::optional<Point> crossing(const Segment& a,const Segment& b) {
    const Point u{a.end.x-a.start.x,a.end.y-a.start.y};
    const Point v{b.end.x-b.start.x,b.end.y-b.start.y};
    const Point delta{b.start.x-a.start.x,b.start.y-a.start.y};
    const auto cross=[](Point p,Point q) { return p.x*q.y-p.y*q.x; };
    const Real divisor=cross(u,v);
    if (std::abs(divisor)<=1e-10L*std::hypot(u.x,u.y)*std::hypot(v.x,v.y)) return {};
    const Real t=cross(delta,v)/divisor, s=cross(delta,u)/divisor;
    if (t<0 || t>1 || s<0 || s>1) return {};
    return Point{a.start.x+t*u.x,a.start.y+t*u.y};
}

class Plotter {
    Screen screen;
    Editor input;
    std::vector<Curve> curves;
    std::vector<std::vector<Segment>> cache;
    std::vector<MarkedPoint> intercepts;
    std::optional<MarkedPoint> selected;
    std::string selectedExact;
    std::string status;
    Real scale=60, centerX=0, centerY=0;
    bool dirty=true, axisDirty=true, pressed=false, dragging=false;
    int lastX=0,lastY=0,page=0;

    Point toWorld(Real px,Real py) const {
        return {centerX+(px-graph.x-graph.w/2)/scale,centerY-(py-graph.y-graph.h/2)/scale};
    }

    Point toPixel(Real x,Real y) const {
        return {graph.x+graph.w/2+(x-centerX)*scale,graph.y+graph.h/2-(y-centerY)*scale};
    }

    void addIntercept(Point location,size_t index,std::optional<size_t> other={},std::optional<AxisSample> axis={}) {
        const auto pixel=toPixel(location.x,location.y);
        if (!(pixel.x>=graph.x && pixel.x<graph.x+graph.w &&
              pixel.y>=graph.y && pixel.y<graph.y+graph.h)) return;
        for (const auto& point : intercepts) {
            if (point.curve==index && point.other==other && std::abs(point.position.x-location.x)*scale<0.5L &&
               std::abs(point.position.y-location.y)*scale<0.5L) return;
        }
        intercepts.push_back({location,index,other,axis});
    }

    Real residual(const Curve& curve,Point position) const {
        Values v;
        v.x=position.x; v.y=position.y;
        if (curve.type==CurveType::Explicit) {
            const Real y=evaluate(curve.lhs,curve.lhs.root,v);
            const Real difference=position.y-y;
            const Real tolerance=8*std::numeric_limits<Real>::epsilon()*std::max(std::abs(position.y),std::abs(y));
            return std::isfinite(difference) && std::abs(difference)<=tolerance ? 0 : difference;
        }
        const Real left=evaluate(curve.lhs,curve.lhs.root,v), right=evaluate(curve.rhs,curve.rhs.root,v);
        return (left-right)/std::max({1.0L,std::abs(left),std::abs(right)});
    }

    void intersectSegments(size_t first,size_t second) {
        constexpr int tile=24;
        const int columns=(graph.w+tile-1)/tile, rows=(graph.h+tile-1)/tile;
        std::vector<std::vector<size_t>> bins(columns*rows);
        const auto visitTiles=[&](const Segment& line,const auto& visit) {
            const auto& p=line.pixels;
            const int x0=std::max(0,std::min(p[0],p[2])-graph.x-1)/tile;
            const int x1=std::min(graph.w-1,std::max(p[0],p[2])-graph.x+1)/tile;
            const int y0=std::max(0,std::min(p[1],p[3])-graph.y-1)/tile;
            const int y1=std::min(graph.h-1,std::max(p[1],p[3])-graph.y+1)/tile;
            for (int y=y0;y<=y1;++y) for (int x=x0;x<=x1;++x) visit(bins[y*columns+x]);
        };
        for (size_t i=0;i<cache[first].size();++i)
            visitTiles(cache[first][i],[&](auto& bin){bin.push_back(i);});
        std::vector<size_t> checked(cache[first].size());
        for (size_t j=0;j<cache[second].size();++j) {
            const auto& line=cache[second][j];
            visitTiles(line,[&](const auto& bin) {
                for (const size_t i : bin) {
                    if (checked[i]==j+1) continue;
                    checked[i]=j+1;
                    const auto point=crossing(cache[first][i],line);
                    if (point) addIntercept(toWorld(point->x,point->y),first,second);
                }
            });
        }
    }

    void findCurveIntersections(Real left,Real right) {
        for (size_t i=0;i<curves.size();++i) for (size_t j=i+1;j<curves.size();++j) {
            const Curve* trace=&curves[i], *other=&curves[j];
            if (trace->source==other->source) continue;
            if (other->type==CurveType::Parametric ||
                (trace->type==CurveType::Implicit && other->type==CurveType::Explicit)) std::swap(trace,other);
            if (trace->type==CurveType::Implicit || other->type==CurveType::Parametric) {
                intersectSegments(i,j);
                continue;
            }
            const bool parametric=trace->type==CurveType::Parametric;
            const auto pointAt=[&](Real t) {
                Values v;
                if (parametric) {
                    v.t=t;
                    return Point{evaluate(trace->lhs,trace->lhs.root,v),evaluate(trace->rhs,trace->rhs.root,v)};
                }
                v.x=t;
                return Point{t,evaluate(trace->lhs,trace->lhs.root,v)};
            };
            const auto difference=[&](Real t) {
                const auto p=pointAt(t);
                if (!std::isfinite(p.x) || !std::isfinite(p.y)) return std::numeric_limits<Real>::quiet_NaN();
                return residual(*other,p);
            };
            for (const Real t : axisRoots(difference,parametric ? trace->from : left,
                                         parametric ? trace->to : right,parametric ? 1400 : graph.w))
                addIntercept(pointAt(t),i,j);
        }
    }

    void findIntercepts() {
        intercepts.clear();
        const auto topLeft=toWorld(graph.x,graph.y);
        const auto bottomRight=toWorld(graph.x+graph.w,graph.y+graph.h);
        const bool hasXAxis=bottomRight.y<=0 && topLeft.y>=0;
        const bool hasYAxis=topLeft.x<=0 && bottomRight.x>=0;
        for (size_t i=0;i<curves.size();++i) {
            const auto& curve=curves[i];
            const auto boundary=[&](bool xAxis) {
                return [&,xAxis](Real guess) {
                    try { return axisRoot(curve,xAxis,guess).has_value(); }
                    catch (const std::exception&) { return false; }
                };
            };
            if (curve.type==CurveType::Explicit) {
                const auto yAt=[&](Real x) { Values v; v.x=x; return evaluate(curve.lhs,curve.lhs.root,v); };
                if (hasYAxis) addIntercept({0,yAt(0)},i,{},AxisSample{false,0});
                if (hasXAxis) for (const Real x : axisRoots(yAt,topLeft.x,bottomRight.x,graph.w,boundary(true)))
                    addIntercept({x,0},i,{},AxisSample{true,x});
            } else if (curve.type==CurveType::Implicit) {
                if (hasXAxis) for (const Real x : axisRoots([&](Real x){return residual(curve,{x,0});},topLeft.x,bottomRight.x,graph.w,boundary(true)))
                    addIntercept({x,0},i,{},AxisSample{true,x});
                if (hasYAxis) for (const Real y : axisRoots([&](Real y){return residual(curve,{0,y});},bottomRight.y,topLeft.y,graph.h,boundary(false)))
                    addIntercept({0,y},i,{},AxisSample{false,y});
            } else {
                const auto coordinate=[&](const Expression& expr,Real t) {
                    Values v; v.t=t; return evaluate(expr,expr.root,v);
                };
                if (hasXAxis) for (const Real t : axisRoots([&](Real t){return coordinate(curve.rhs,t);},curve.from,curve.to,1400,boundary(true)))
                    addIntercept({coordinate(curve.lhs,t),0},i,{},AxisSample{true,t});
                if (hasYAxis) for (const Real t : axisRoots([&](Real t){return coordinate(curve.lhs,t);},curve.from,curve.to,1400,boundary(false)))
                    addIntercept({0,coordinate(curve.rhs,t)},i,{},AxisSample{false,t});
            }
        }
        findCurveIntersections(topLeft.x,bottomRight.x);
    }

    std::string exactAxisLabel(const MarkedPoint& point) const {
        if (!point.axis) return {};
        const auto& curve=curves[point.curve];
        const bool xAxis=point.axis->xAxis;
        const auto series=[](const Expression& expression) {
            return std::any_of(expression.nodes.begin(),expression.nodes.end(),[](const Node& n) {
                return n.op=="sum" || n.op=="prod";
            });
        };
        if (series(curve.lhs) || series(curve.rhs)) return {};
        const Expression zero("0");
        const auto coordinate=[&]() -> std::string {
            if (curve.type==CurveType::Explicit && !xAxis) {
                const auto value=replaceSymbol(curve.lhs,"x",zero);
                return exactConstant(value,value.root);
            }
            const auto root=axisRoot(curve,xAxis,point.axis->parameter);
            if (!root) return {};
            if (curve.type==CurveType::Parametric) {
                const auto& get=xAxis ? curve.lhs : curve.rhs;
                const Real t=evaluate(*root,root->root);
                const Real tolerance=64*std::numeric_limits<Real>::epsilon()*std::max(1.0L,std::abs(t));
                if (t<curve.from-tolerance || t>curve.to+tolerance) return {};
                const auto value=replaceSymbol(get,"t",*root);
                return exactConstant(value,value.root);
            }
            return exactConstant(*root,root->root);
        };
        try {
            const auto text=exactTypography(coordinate());
            if (text.empty()) return {};
            return xAxis ? "("+text+", 0)" : "(0, "+text+")";
        } catch (const std::exception&) {
            return {};
        }
    }

    void selectIntercept(int x,int y) {
        selected.reset();
        selectedExact.clear();
        Real nearest=18*18;
        for (const auto& point : intercepts) {
            const auto p=toPixel(point.position.x,point.position.y);
            const Real distance=(p.x-x)*(p.x-x)+(p.y-y)*(p.y-y);
            if (distance<nearest || (selected && distance==nearest && point.other && !selected->other)) {
                nearest=distance;
                selected=point;
            }
        }
        if (selected) selectedExact=exactAxisLabel(*selected);
    }

    void drawIntercepts() {
        for (const auto& point : intercepts) {
            const auto p=toPixel(point.position.x,point.position.y);
            const int x=static_cast<int>(std::lround(p.x)), y=static_cast<int>(std::lround(p.y));
            screen.fill({x-5,y-5,11,11},background);
            if (point.other) {
                for (int dy=-5;dy<=5;++dy) {
                    const int radius=5-std::abs(dy);
                    screen.fill({x-radius,y+dy,2*radius+1,1},ink);
                }
            } else screen.fill({x-3,y-3,7,7},colors[point.curve]);
        }
        if (!selected) return;
        const auto p=toPixel(selected->position.x,selected->position.y);
        if (!(p.x>=graph.x && p.x<graph.x+graph.w && p.y>=graph.y && p.y<graph.y+graph.h)) return;
        const std::string prefix=selected->other ? "Curves "+std::to_string(selected->curve+1)+" & "+std::to_string(*selected->other+1)+"  " : "";
        const std::string label=selectedExact.empty()
            ? prefix+"≈ ("+format(selected->position.x)+", "+format(selected->position.y)+")" : selectedExact;
        const int w=std::min(graph.w-12,screen.measure(label)+24);
        const int x=std::clamp(static_cast<int>(p.x)+12,graph.x+6,graph.x+graph.w-w-6);
        const int y=std::clamp(static_cast<int>(p.y)-43,graph.y+6,graph.y+graph.h-44);
        screen.fill({x,y,w,36},background);
        screen.label(label,x+12,y+4,selected->other ? ink : colors[selected->curve],w-24);
    }

    void zoom(Real factor,int px,int py) {
        const auto point=toWorld(px,py);
        scale=std::clamp(scale*factor,0.0001L,1000000.0L);
        const auto shifted=toWorld(px,py);
        centerX=std::clamp(centerX+point.x-shifted.x,-1e10L,1e10L);
        centerY=std::clamp(centerY+point.y-shifted.y,-1e10L,1e10L);
        dirty=true;
    }

    void segment(std::vector<Segment>& lines,Point a,Point b) {
        if (!std::isfinite(a.x) || !std::isfinite(a.y) || !std::isfinite(b.x) || !std::isfinite(b.y))
            return;
        if (std::max({std::abs(a.x),std::abs(a.y),std::abs(b.x),std::abs(b.y)})>1e6L) return;
        int x1=static_cast<int>(std::lround(a.x)),y1=static_cast<int>(std::lround(a.y));
        int x2=static_cast<int>(std::lround(b.x)),y2=static_cast<int>(std::lround(b.y));
        if (SDL_IntersectRectAndLine(&graph,&x1,&y1,&x2,&y2)) lines.push_back({a,b,{x1,y1,x2,y2}});
    }

    void sampled(const Curve& curve,std::vector<Segment>& lines) {
        const bool param=curve.type==CurveType::Parametric;
        const int samples=param ? 1400 : graph.w;
        const auto point=[&](Real sample) {
            Values values;
            if (param) {
                values.t=curve.from+(curve.to-curve.from)*sample/samples;
                return toPixel(evaluate(curve.lhs,curve.lhs.root,values),
                               evaluate(curve.rhs,curve.rhs.root,values));
            }
            const Real px=graph.x+sample;
            values.x=toWorld(px,0).x;
            return Point{px,toPixel(values.x,evaluate(curve.lhs,curve.lhs.root,values)).y};
        };
        Point previous=point(0);
        for (int i=1;i<=samples;++i) {
            const auto next=point(i);
            if (std::abs(next.y-previous.y)<graph.h/2 && std::abs(next.x-previous.x)<graph.w/2) {
                const auto middle=point(i-0.5L);
                if (std::isfinite(middle.x) && std::isfinite(middle.y) &&
                    std::abs(middle.y-(next.y+previous.y)/2)<30 &&
                    std::abs(middle.x-(next.x+previous.x)/2)<30) segment(lines,previous,next);
            }
            previous=next;
        }
    }

    void implicit(const Curve& curve,std::vector<Segment>& lines) {
        constexpr int step=6;
        const int columns=(graph.w+step-1)/step, rows=(graph.h+step-1)/step;
        const auto sample=[&](Point px) {
            const auto world=toWorld(px.x,px.y);
            Values values;
            values.x=world.x; values.y=world.y;
            return evaluate(curve.lhs,curve.lhs.root,values)-evaluate(curve.rhs,curve.rhs.root,values);
        };
        std::vector<Real> data((columns+1)*(rows+1));
        const auto at=[&](int x,int y)->Real& { return data[y*(columns+1)+x]; };
        for (int y=0;y<=rows;++y)
            for (int x=0;x<=columns;++x)
                at(x,y)=sample({static_cast<Real>(graph.x+x*step),static_cast<Real>(graph.y+y*step)});
        for (int y=0;y<rows;++y) for (int x=0;x<columns;++x) {
            const Real px=graph.x+x*step,py=graph.y+y*step;
            const std::array<Point,4> corners{{{px,py},{px+step,py},{px+step,py+step},{px,py+step}}};
            const std::array<Real,4> values{{at(x,y),at(x+1,y),at(x+1,y+1),at(x,y+1)}};
            if (!std::all_of(values.begin(),values.end(),[](Real n){return std::isfinite(n);})) continue;
            std::array<Point,4> hits{};
            int used=0;
            for (int i=0;i<4;++i) {
                const int j=(i+1)%4;
                if ((values[i]<0)==(values[j]<0)) continue;
                const Real t=values[i]/(values[i]-values[j]);
                hits[used++]={corners[i].x+t*(corners[j].x-corners[i].x),
                              corners[i].y+t*(corners[j].y-corners[i].y)};
            }
            if (used==2) segment(lines,hits[0],hits[1]);
            else if (used==4) {
                const bool adjacent=(sample({px+step/2.0L,py+step/2.0L})<0)!=(values[1]<0);
                segment(lines,hits[0],hits[adjacent ? 1 : 3]);
                segment(lines,hits[2],hits[adjacent ? 3 : 1]);
            }
        }
    }

    void drawGraph() {
        if (dirty) {
            cache.assign(curves.size(),{});
            for (size_t i=0;i<curves.size();++i) {
                if (curves[i].type==CurveType::Implicit) implicit(curves[i],cache[i]);
                else sampled(curves[i],cache[i]);
            }
            dirty=false;
            axisDirty=true;
            intercepts.clear();
        }
        if (axisDirty && !dragging) {
            findIntercepts();
            axisDirty=false;
        }
        screen.fill(graph,surface);
        SDL_RenderSetClipRect(screen.renderer,&graph);
        const auto a=toWorld(graph.x,graph.y), b=toWorld(graph.x+graph.w,graph.y+graph.h);
        const Real raw=65/scale;
        const Real decade=std::pow(10.0L,std::floor(std::log10(raw)));
        const Real ratio=raw/decade;
        const Real step=decade*(ratio<=1 ? 1 : ratio<=2 ? 2 : ratio<=5 ? 5 : 10);
        const auto origin=toPixel(0,0);
        const int tickY=static_cast<int>(std::clamp(origin.y,Real(graph.y+2),Real(graph.y+graph.h-28)));
        const int tickX=static_cast<int>(std::clamp(origin.x,Real(graph.x+4),Real(graph.x+graph.w-80)));
        for (Real x=std::ceil(a.x/step)*step;x<=b.x;x+=step) {
            const int px=static_cast<int>(std::lround(toPixel(x,0).x));
            screen.color(keyColor);
            SDL_RenderDrawLine(screen.renderer,px,graph.y,px,graph.y+graph.h);
            if (std::abs(x)>step/10 && px+4<graph.x+graph.w)
                screen.label(format(x),px+3,tickY,muted,63);
        }
        for (Real y=std::ceil(b.y/step)*step;y<=a.y;y+=step) {
            const int py=static_cast<int>(std::lround(toPixel(0,y).y));
            screen.color(keyColor);
            SDL_RenderDrawLine(screen.renderer,graph.x,py,graph.x+graph.w,py);
            if (std::abs(y)>step/10) screen.label(format(y),tickX,py+2,muted,72);
        }
        screen.color(muted);
        if (origin.x>=graph.x && origin.x<=graph.x+graph.w)
            SDL_RenderDrawLine(screen.renderer,static_cast<int>(origin.x),graph.y,static_cast<int>(origin.x),graph.y+graph.h);
        if (origin.y>=graph.y && origin.y<=graph.y+graph.h)
            SDL_RenderDrawLine(screen.renderer,graph.x,static_cast<int>(origin.y),graph.x+graph.w,static_cast<int>(origin.y));
        for (size_t i=0;i<cache.size();++i) {
            screen.color(colors[i]);
            for (const auto& line : cache[i])
                SDL_RenderDrawLine(screen.renderer,line.pixels[0],line.pixels[1],line.pixels[2],line.pixels[3]);
        }
        drawIntercepts();
        SDL_RenderSetClipRect(screen.renderer,nullptr);
    }

    void draw() {
        screen.start();
        screen.label("Function plotter",20,18,accent);
        screen.button({354,13,90,40},"Zoom −","@out");
        screen.button({450,13,90,40},"Zoom +","@in");
        screen.button({546,13,99,40},"Reset","@reset");
        drawGraph();
        input.draw(screen,{663,65,317,52},"y=f(x) or x^2+y^2=1");
        editorButtons(screen,663,126,324);
        screen.grid({{"Plot","@go"},{"Add","@add"},{"Remove","@remove"}},663,180,324,47,3);
        screen.label(status,664,235,muted,312);
        for (size_t i=0;i<curves.size();++i)
            screen.label(std::to_string(i+1)+". "+curves[i].source,665,263+static_cast<int>(i)*26,colors[i],310);
        const Keys tabs{{"Numbers","@numbers"},{"Functions","@math"},{"Examples","@examples"}};
        for (int i=0;i<3;++i)
            screen.button({663+108*i,429,102,42},tabs[i].first,tabs[i].second,i==page);
        const Keys examples{{"Line","@line"},{"Parabola","@parabola"},{"Reciprocal","@reciprocal"},
                            {"Sine","@sine"},{"Circle","@circle"},{"Parametric","@param"},
                            {"Exponential","@exp"},{"Logarithm","@log"},{"x","x"},{"y","y"},
                            {"t","t"},{"=","="}};
        Keys numbers=numberKeys;
        numbers.insert(numbers.end(),{{"x","x"},{"y","y"},{"t","t"},{"=","="},
                                      {"(","("},{")",")"},{";",";"},{"^","^"}});
        screen.grid(page==0 ? numbers : page==1 ? templates : examples,663,482,324,248,page==2 ? 3 : 4);
        SDL_RenderPresent(screen.renderer);
    }

    void plot(bool append) {
        try {
            Curve curve=Curve::parse(input.value);
            if (append && curves.size()==colors.size()) { status="Remove a curve before adding another"; return; }
            if (!append) curves.clear();
            curves.push_back(std::move(curve));
            status="Tap a marker for coordinates";
            selected.reset();
            dirty=true;
        } catch (const std::exception& error) { status=error.what(); }
    }

    void action(const std::string& id) {
        if (id=="@go") plot(false);
        else if (id=="@add") plot(true);
        else if (id=="@remove") { if (!curves.empty()) curves.pop_back(); selected.reset(); dirty=true; }
        else if (id=="@in" || id=="@out") zoom(id=="@in" ? 1.25L : 0.8L,graph.x+graph.w/2,graph.y+graph.h/2);
        else if (id=="@reset") { scale=60; centerX=centerY=0; dirty=true; }
        else if (id=="@numbers") page=0;
        else if (id=="@math") page=1;
        else if (id=="@examples") page=2;
        else if (id=="@line") input.reset("y=?*x+?");
        else if (id=="@parabola") input.reset("y=?*(x-?)^2+?");
        else if (id=="@reciprocal") input.reset("y=?/x");
        else if (id=="@sine") input.reset("y=?*sin(?*x)");
        else if (id=="@circle") input.reset("(x-?)^2+(y-?)^2=?^2");
        else if (id=="@param") input.reset("x=?*cos(t);y=?*sin(t);0;2*pi");
        else if (id=="@exp") input.reset("y=(?)^x");
        else if (id=="@log") input.reset("y=log(?,x)");
        else if (id=="@keyboard") toggleKeyboard();
        else input.action(id);
    }

public:
    int run() {
        if (!screen.open("Function plotter",1000,750)) {
            std::fprintf(stderr,"%s\n",errorMessage().c_str());
            return 1;
        }
        SDL_StopTextInput();
        input.reset("y=sin(x)");
        plot(false);
        draw();
        SDL_Event event;
        while (SDL_WaitEvent(&event)) {
            if (event.type==SDL_QUIT) break;
            if (event.type==SDL_MOUSEBUTTONDOWN && event.button.button==SDL_BUTTON_LEFT) {
                lastX=event.button.x; lastY=event.button.y;
                const SDL_Point point{lastX,lastY};
                pressed=SDL_PointInRect(&point,&graph);
                dragging=false;
                if (!pressed) action(screen.hit(lastX,lastY));
            } else if (event.type==SDL_MOUSEBUTTONUP && event.button.button==SDL_BUTTON_LEFT) {
                const SDL_Point point{event.button.x,event.button.y};
                if (pressed && !dragging && SDL_PointInRect(&point,&graph)) selectIntercept(point.x,point.y);
                pressed=dragging=false;
            } else if (event.type==SDL_WINDOWEVENT &&
                       (event.window.event==SDL_WINDOWEVENT_FOCUS_LOST || event.window.event==SDL_WINDOWEVENT_LEAVE)) {
                pressed=dragging=false;
            } else if (event.type==SDL_MOUSEMOTION && pressed) {
                if (!dragging && std::abs(event.motion.x-lastX)+std::abs(event.motion.y-lastY)<8) continue;
                dragging=true;
                selected.reset();
                centerX=std::clamp(centerX-(event.motion.x-lastX)/scale,-1e10L,1e10L);
                centerY=std::clamp(centerY+(event.motion.y-lastY)/scale,-1e10L,1e10L);
                lastX=event.motion.x; lastY=event.motion.y; dirty=true;
            } else if (event.type==SDL_MOUSEWHEEL && event.wheel.y)
                zoom(event.wheel.y>0 ? 1.25L : 0.8L,graph.x+graph.w/2,graph.y+graph.h/2);
            else if (event.type==SDL_TEXTINPUT) input.insert(event.text.text);
            else if (event.type==SDL_KEYDOWN) {
                const auto key=event.key.keysym.sym;
                if (key==SDLK_RETURN || key==SDLK_KP_ENTER) plot(false);
                else if (key==SDLK_ESCAPE || key==SDLK_AC_BACK) {
                    if (SDL_IsTextInputActive()) SDL_StopTextInput();
                    else break;
                } else input.key(key);
            } else if (event.type==SDL_MOUSEMOTION) continue;
            draw();
        }
        return 0;
    }
};

int main(int,char**) { return Plotter().run(); }
