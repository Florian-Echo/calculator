#include <SDL2/SDL.h>
#include <SDL2/SDL_ttf.h>
#include <algorithm>
#include <array>
#include <cctype>
#include <cmath>
#include <cstdio>
#include <cstdlib>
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
std::vector<Real> axisRoots(const Sample& sample,Real start,Real end,int count) {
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
            if (sample(finite)==0) add(finite);
        }
    }
    return roots;
}

struct AxisPoint { Point position; size_t curve; };

class Plotter {
    Screen screen;
    Editor input;
    std::vector<Curve> curves;
    std::vector<std::vector<std::array<int,4>>> cache;
    std::vector<AxisPoint> intercepts;
    std::optional<AxisPoint> selected;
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

    void addIntercept(Point location,size_t index) {
        const auto pixel=toPixel(location.x,location.y);
        if (!(pixel.x>=graph.x && pixel.x<graph.x+graph.w &&
              pixel.y>=graph.y && pixel.y<graph.y+graph.h)) return;
        for (const auto& point : intercepts) {
            if (point.curve==index && std::abs(point.position.x-location.x)*scale<0.5L &&
               std::abs(point.position.y-location.y)*scale<0.5L) return;
        }
        intercepts.push_back({location,index});
    }

    void findIntercepts() {
        intercepts.clear();
        const auto topLeft=toWorld(graph.x,graph.y);
        const auto bottomRight=toWorld(graph.x+graph.w,graph.y+graph.h);
        const bool hasXAxis=bottomRight.y<=0 && topLeft.y>=0;
        const bool hasYAxis=topLeft.x<=0 && bottomRight.x>=0;
        for (size_t i=0;i<curves.size();++i) {
            const auto& curve=curves[i];
            if (curve.type==CurveType::Explicit) {
                const auto yAt=[&](Real x) { Values v; v.x=x; return evaluate(curve.lhs,curve.lhs.root,v); };
                if (hasYAxis) addIntercept({0,yAt(0)},i);
                if (hasXAxis) for (const Real x : axisRoots(yAt,topLeft.x,bottomRight.x,graph.w))
                    addIntercept({x,0},i);
            } else if (curve.type==CurveType::Implicit) {
                const auto residual=[&](Real x,Real y) {
                    Values v; v.x=x; v.y=y;
                    const Real a=evaluate(curve.lhs,curve.lhs.root,v), b=evaluate(curve.rhs,curve.rhs.root,v);
                    return (a-b)/std::max({1.0L,std::abs(a),std::abs(b)});
                };
                if (hasXAxis) for (const Real x : axisRoots([&](Real x){return residual(x,0);},topLeft.x,bottomRight.x,graph.w))
                    addIntercept({x,0},i);
                if (hasYAxis) for (const Real y : axisRoots([&](Real y){return residual(0,y);},bottomRight.y,topLeft.y,graph.h))
                    addIntercept({0,y},i);
            } else {
                const auto coordinate=[&](const Expression& expr,Real t) {
                    Values v; v.t=t; return evaluate(expr,expr.root,v);
                };
                if (hasXAxis) for (const Real t : axisRoots([&](Real t){return coordinate(curve.rhs,t);},curve.from,curve.to,1400))
                    addIntercept({coordinate(curve.lhs,t),0},i);
                if (hasYAxis) for (const Real t : axisRoots([&](Real t){return coordinate(curve.lhs,t);},curve.from,curve.to,1400))
                    addIntercept({0,coordinate(curve.rhs,t)},i);
            }
        }
    }

    void selectIntercept(int x,int y) {
        selected.reset();
        Real nearest=18*18;
        for (const auto& point : intercepts) {
            const auto p=toPixel(point.position.x,point.position.y);
            const Real distance=(p.x-x)*(p.x-x)+(p.y-y)*(p.y-y);
            if (distance<nearest) { nearest=distance; selected=point; }
        }
    }

    void drawIntercepts() {
        for (const auto& point : intercepts) {
            const auto p=toPixel(point.position.x,point.position.y);
            const int x=static_cast<int>(std::lround(p.x)), y=static_cast<int>(std::lround(p.y));
            screen.fill({x-5,y-5,11,11},background);
            screen.fill({x-3,y-3,7,7},colors[point.curve]);
        }
        if (!selected) return;
        const auto p=toPixel(selected->position.x,selected->position.y);
        if (!(p.x>=graph.x && p.x<graph.x+graph.w && p.y>=graph.y && p.y<graph.y+graph.h)) return;
        const std::string label="≈ ("+format(selected->position.x)+", "+format(selected->position.y)+")";
        const int w=std::min(graph.w-12,screen.measure(label)+24);
        const int x=std::clamp(static_cast<int>(p.x)+12,graph.x+6,graph.x+graph.w-w-6);
        const int y=std::clamp(static_cast<int>(p.y)-43,graph.y+6,graph.y+graph.h-44);
        screen.fill({x,y,w,36},background);
        screen.label(label,x+12,y+4,colors[selected->curve],w-24);
    }

    void zoom(Real factor,int px,int py) {
        const auto point=toWorld(px,py);
        scale=std::clamp(scale*factor,0.0001L,1000000.0L);
        const auto shifted=toWorld(px,py);
        centerX=std::clamp(centerX+point.x-shifted.x,-1e10L,1e10L);
        centerY=std::clamp(centerY+point.y-shifted.y,-1e10L,1e10L);
        dirty=true;
    }

    void segment(std::vector<std::array<int,4>>& lines,Point a,Point b) {
        if (!std::isfinite(a.x) || !std::isfinite(a.y) || !std::isfinite(b.x) || !std::isfinite(b.y))
            return;
        if (std::max({std::abs(a.x),std::abs(a.y),std::abs(b.x),std::abs(b.y)})>1e6L) return;
        int x1=static_cast<int>(std::lround(a.x)),y1=static_cast<int>(std::lround(a.y));
        int x2=static_cast<int>(std::lround(b.x)),y2=static_cast<int>(std::lround(b.y));
        if (SDL_IntersectRectAndLine(&graph,&x1,&y1,&x2,&y2)) lines.push_back({x1,y1,x2,y2});
    }

    void sampled(const Curve& curve,std::vector<std::array<int,4>>& lines) {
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

    void implicit(const Curve& curve,std::vector<std::array<int,4>>& lines) {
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
                SDL_RenderDrawLine(screen.renderer,line[0],line[1],line[2],line[3]);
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
            screen.label(curves[i].source,665,263+static_cast<int>(i)*26,colors[i],310);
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
            status="Tap a dot for coordinates";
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
