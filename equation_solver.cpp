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

std::string polynomial(const Poly& p) {
    std::string result;
    for (size_t i=p.size();i>0;--i) {
        const size_t power=i-1;
        const auto coefficient=p[power];
        if (!coefficient.n) continue;
        if (!result.empty()) result+=coefficient.n<0 ? " - " : " + ";
        else if (coefficient.n<0) result+="-";
        const Rational magnitude{std::abs(coefficient.n),coefficient.d};
        if (power==0 || magnitude.n!=magnitude.d)
            result+=magnitude.str()+(power ? "*" : "");
        if (power) result+="x";
        if (power>1) result+="^"+std::to_string(power);
    }
    return result.empty() ? "0" : result;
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

struct Equation {
    Expression left,right;
    explicit Equation(const std::string& input) :
        left(input.substr(0,input.find('='))),
        right(input.find('=')==std::string::npos ? "0" : input.substr(input.find('=')+1)) {}
};

bool contains(const Expression& tree,int index,const std::string& name) {
    return usesSymbol(tree,index,name);
}

struct Linear {
    std::array<Rational,4> terms{};
    bool constant() const { return !terms[0].n && !terms[1].n && !terms[2].n; }
};

Linear linear(const Expression& tree,int index) {
    const auto& node=tree.nodes[index];
    const auto& op=node.op;
    Linear result;
    if (node.args.empty()) {
        if (op=="x" || op=="y" || op=="z") result.terms[op[0]-'x']=1;
        else result.terms[3]=literal(op);
        return result;
    }
    auto a=linear(tree,node.args[0]);
    if (op=="neg" || op=="pct") {
        for (auto& term : a.terms) term=op=="neg" ? -term : term/100;
        return a;
    }
    if (op!="+" && op!="-" && op!="*" && op!="/")
        throw Unsupported("Expected a linear expression");
    auto b=linear(tree,node.args[1]);
    if (op=="*" && a.constant()) std::swap(a,b);
    if ((op=="*" || op=="/") && !b.constant()) throw Unsupported("Expected a linear expression");
    for (size_t i=0;i<result.terms.size();++i) {
        if (op=="+") result.terms[i]=a.terms[i]+b.terms[i];
        if (op=="-") result.terms[i]=a.terms[i]-b.terms[i];
        if (op=="*") result.terms[i]=a.terms[i]*b.terms[3];
        if (op=="/") result.terms[i]=a.terms[i]/b.terms[3];
    }
    return result;
}

std::vector<std::string> systemRoots(const std::vector<std::string>& expressions) {
    const size_t count=expressions.size();
    std::vector<std::array<Rational,4>> matrix;
    std::vector<int> variables;
    std::array<bool,3> used{};
    for (const auto& source : expressions) {
        Equation equation(source);
        if (source.find('=')==std::string::npos) throw std::runtime_error("Each equation needs an equals sign");
        for (int i=0;i<3;++i) {
            const std::string name(1,static_cast<char>('x'+i));
            if (contains(equation.left,equation.left.root,name) || contains(equation.right,equation.right.root,name))
                used[i]=true;
        }
        const auto left=linear(equation.left,equation.left.root), right=linear(equation.right,equation.right.root);
        std::array<Rational,4> row{};
        for (int i=0;i<3;++i) row[i]=left.terms[i]-right.terms[i];
        row[3]=right.terms[3]-left.terms[3];
        matrix.push_back(row);
    }
    for (int i=0;i<3;++i) if (used[i]) variables.push_back(i);
    std::vector<int> pivots;
    for (const int col : variables) {
        const size_t row=pivots.size();
        if (row==count) break;
        size_t next=row;
        while (next<count && !matrix[next][col].n) ++next;
        if (next==count) continue;
        std::swap(matrix[row],matrix[next]);
        const auto divisor=matrix[row][col];
        for (auto& cell : matrix[row]) cell=cell/divisor;
        for (size_t i=0;i<count;++i) if (i!=row) {
            const auto factor=matrix[i][col];
            if (!factor.n) continue;
            for (int j=0;j<4;++j) matrix[i][j]=matrix[i][j]-factor*matrix[row][j];
        }
        pivots.push_back(col);
    }
    for (size_t i=pivots.size();i<count;++i) if (matrix[i][3].n) return {"No solution"};
    if (variables.empty()) return {"All real values satisfy the equations"};
    std::vector<std::string> result{"Exact solution"};
    for (const int col : variables) {
        const std::string name(1,static_cast<char>('x'+col));
        const auto pivot=std::find(pivots.begin(),pivots.end(),col);
        if (pivot==pivots.end()) { result.push_back(name+" is any real number"); continue; }
        const auto& row=matrix[static_cast<size_t>(pivot-pivots.begin())];
        std::string line=name+" = "+row[3].str();
        for (const int free : variables) if (free!=col && row[free].n) {
            const Rational magnitude{std::abs(row[free].n),row[free].d};
            line+=(row[free].n>0 ? " - " : " + ")+symbolProduct(magnitude,std::string(1,static_cast<char>('x'+free)));
        }
        result.push_back(line);
    }
    return result;
}

std::vector<std::string> polynomialRoots(Fraction equation) {
    auto p=std::move(equation.top);
    const auto& excluded=equation.excluded;
    if (p.empty()) {
        std::vector<std::string> result{"All real x in the original domain"};
        for (const auto& restriction : excluded) {
            const auto line=polynomial(restriction)+" != 0";
            if (std::find(result.begin(),result.end(),line)==result.end()) result.push_back(line);
        }
        return result;
    }
    for (const auto& restriction : excluded) {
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
        const auto roots=quadratic(p,excluded.empty());
        values.insert(values.end(),roots.begin(),roots.end());
    } else if (p.size()==2) values.push_back((-p[0]/p[1]).str());
    std::vector<std::string> result;
    for (const auto& value : values) {
        const auto line="x = "+value;
        if (std::find(result.begin(),result.end(),line)==result.end()) result.push_back(line);
    }
    if (p.size()>3) {
        if (!result.empty()) result.insert(result.begin(),"Exact roots found");
        result.push_back("Remaining polynomial: "+polynomial(p)+" = 0");
    } else if (result.empty()) result.push_back("No real solution in the original domain");
    else result.insert(result.begin(),"Exact solution");
    return result;
}

std::string isolated(const std::string& value,const Rational& slope,const Rational& shift) {
    std::string result=value;
    if (shift.n>0) result+=" - "+shift.str();
    if (shift.n<0) result+=" + "+(-shift).str();
    if (slope.n!=slope.d) result="("+result+")/("+slope.str()+")";
    return "x = "+result;
}

std::vector<std::string> inverted(const Expression& left,const Expression& right) {
    if (contains(right,right.root,"x")) return {};
    const Real target=evaluate(right,right.root);
    if (!std::isfinite(target)) throw std::domain_error("The constant side is undefined");
    const auto& top=left.nodes[left.root];
    const auto& op=top.op;
    if (top.args.empty()) return {};
    int variable=top.args[0];
    bool exponent=false;
    if (op=="^" && top.args.size()==2 && !contains(left,variable,"x")) {
        exponent=true;
        variable=top.args[1];
    }
    if (op=="log" && top.args.size()==2) variable=top.args[1];
    const auto affine=linear(left,variable);
    const auto slope=affine.terms[0], shift=affine.terms[3];
    if (!slope.n) return {};
    auto targetText=[&]() {
        const auto rhs=rationalExpression(right,right.root);
        return (rhs.top.empty() ? Rational(0) : rhs.top[0]/rhs.bottom[0]).str();
    };
    const auto solveRational=[&](Rational value) { return "x = "+((value-shift)/slope).str(); };
    const auto exact=[&](const std::string& value) {
        return std::vector<std::string>{"Exact solution",isolated(value,slope,shift)};
    };
    const std::vector<std::string> noReal{"No real solution"};
    if (op=="abs" || op=="sqrt") {
        if (target<0) return noReal;
        const auto rhs=rationalExpression(right,right.root);
        const auto r=rhs.top.empty() ? Rational(0) : rhs.top[0]/rhs.bottom[0];
        if (op=="sqrt") return {"Exact solution",solveRational(r*r)};
        if (!r.n) return {"Exact solution",solveRational(r)};
        return {"Exact solution",solveRational(r),solveRational(-r)};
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
        if (target==0) return {"Exact solution",solveRational(1)};
        return exact(base+"^("+targetText()+")");
    }
    if (op=="exp" || exponent) {
        std::string base;
        if (exponent) {
            const Real value=evaluate(left,top.args[0]);
            if (value<=0 || !std::isfinite(value)) return {};
            if (value==1) return target==1 ? std::vector<std::string>{"All real x"} : noReal;
            if (left.nodes[top.args[0]].op!="e") {
                const auto fraction=rationalExpression(left,top.args[0]);
                if (fraction.top.size()!=1 || fraction.bottom.size()!=1) return {};
                base=(fraction.top[0]/fraction.bottom[0]).str();
            }
        }
        if (target<=0) return noReal;
        if (target==1) return {"Exact solution",solveRational(0)};
        return exact("ln("+targetText()+")"+(base.empty() ? "" : "/ln("+base+")"));
    }
    if (op=="sin" || op=="cos" || op=="tan") {
        if (op!="tan" && std::abs(target)>1) return noReal;
        const std::string parameter=targetText();
        std::string angle="a"+op+"("+parameter+")";
        if (target==0) angle=op=="cos" ? "pi/2" : "0";
        if (target==1 && op=="sin") angle="pi/2";
        if (target==1 && op=="cos") angle="0";
        if (target==-1 && op=="sin") angle="-pi/2";
        if (target==-1 && op=="cos") angle="pi";
        if (op=="tan") return {"Exact solution (radians)",isolated(angle+" + k*pi",slope,shift),"k is any integer"};
        if (op=="sin") {
            if (target==0) return {"Exact solution (radians)",isolated("k*pi",slope,shift),"k is any integer"};
            if (std::abs(target)==1)
                return {"Exact solution (radians)",isolated(angle+" + 2*k*pi",slope,shift),"k is any integer"};
            return {"Exact solution (radians)",isolated(angle+" + 2*k*pi",slope,shift),
                    isolated("pi - "+angle+" + 2*k*pi",slope,shift),"k is any integer"};
        }
        if (std::abs(target)==1)
            return {"Exact solution (radians)",isolated(angle+" + 2*k*pi",slope,shift),"k is any integer"};
        return {"Exact solution (radians)",isolated(angle+" + 2*k*pi",slope,shift),
                isolated("-("+angle+") + 2*k*pi",slope,shift),"k is any integer"};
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
        const bool leftVariable=contains(left,node.args[0],"x");
        const bool rightVariable=contains(left,node.args[1],"x");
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
            if (!target.n) return {"No real solution"};
            target=constant/target;
        }
        left.root=node.args[leftVariable ? 0 : 1];
        changed=true;
    }
    return changed ? inverted(left,Expression(target.str())) : std::vector<std::string>{};
}

std::vector<std::string> numerical(const Equation& equation,Real minimum,Real maximum) {
    constexpr int intervals=4096;
    const auto error=[&](Real x) {
        Values values;
        values.x=x;
        const Real a=evaluate(equation.left,equation.left.root,values);
        const Real b=evaluate(equation.right,equation.right.root,values);
        if (!std::isfinite(a) || !std::isfinite(b)) return std::numeric_limits<Real>::quiet_NaN();
        return (a-b)/std::max({1.0L,std::abs(a),std::abs(b)});
    };
    const Real step=(maximum-minimum)/intervals;
    std::vector<Real> roots;
    const auto record=[&](Real position) {
        if (std::abs(error(position))<=1e-13L &&
            (roots.empty() || std::abs(roots.back()-position)>step*1e-3L))
            roots.push_back(position);
    };
    Real last=error(minimum), earlier=last;
    if (last==0) record(minimum);
    int flatSamples=last==0 ? 1 : 0;
    for (int i=1;i<=intervals;++i) {
        const Real x=i==intervals ? maximum : minimum+i*step;
        const Real y=error(x);
        if (y==0) ++flatSamples;
        if (std::isfinite(last) && std::isfinite(y) && (last<0)!=(y<0)) {
            Real a=x-step,b=x,fa=last;
            for (int iteration=0;iteration<74;++iteration) {
                const Real mid=a+(b-a)/2, fm=error(mid);
                if (!std::isfinite(fm)) break;
                if (fm==0) { a=b=mid; break; }
                if ((fm<0)==(fa<0)) { a=mid; fa=fm; }
                else b=mid;
            }
            record(a+(b-a)/2);
        } else if (i>=2 && std::isfinite(earlier) && std::isfinite(last) && std::isfinite(y) &&
                   std::abs(last)<std::abs(earlier) && std::abs(last)<std::abs(y)) {
            Real a=x-2*step,b=x;
            for (int iteration=0;iteration<70;++iteration) {
                const Real l=a+(b-a)/3,r=b-(b-a)/3;
                if (std::abs(error(l))<std::abs(error(r))) b=r;
                else a=l;
            }
            record(a+(b-a)/2);
        }
        if (y==0 && last!=0) record(x);
        earlier=last;
        last=y;
    }
    if (flatSamples>intervals/3) return {"Many sampled points satisfy the equation", "An isolated-root search cannot classify this case"};
    std::vector<std::string> result{"Numerical search on ["+format(minimum)+", "+format(maximum)+"]"};
    if (roots.empty()) result.push_back("No roots found in this search");
    const size_t shown=std::min<size_t>(roots.size(),40);
    for (size_t i=0;i<shown;++i) result.push_back("x ≈ "+format(roots[i]));
    if (roots.size()>shown) result.push_back("Showing the first 40 candidates");
    return result;
}

std::vector<std::string> separate(const std::string& source) {
    std::vector<std::string> parts;
    size_t start=0;
    for (size_t end=source.find(';');end!=std::string::npos;end=source.find(';',start)) {
        parts.push_back(source.substr(start,end-start));
        start=end+1;
    }
    parts.push_back(source.substr(start));
    return parts;
}

void allow(const Expression& expression,const std::string& variables) {
    for (const auto* symbol : {"x","y","z","t","ans","mem"})
        if (variables.find(symbol)==std::string::npos && contains(expression,expression.root,symbol))
            throw std::runtime_error("Unexpected symbol: "+std::string(symbol));
}

std::vector<std::string> solve(const std::string& source) {
    const auto parts=separate(source);
    if (parts.size()>1 && parts[1].find('=')!=std::string::npos) {
        if (parts.size()>8) throw std::runtime_error("At most eight linear equations");
        return systemRoots(parts);
    }
    Equation equation(parts[0]);
    allow(equation.left,"x");
    allow(equation.right,"x");
    Real minimum=-100,maximum=100;
    if (parts.size()==3) {
        const Expression left(parts[1]),right(parts[2]);
        allow(left,""); allow(right,"");
        minimum=evaluate(left,left.root); maximum=evaluate(right,right.root);
        if (!std::isfinite(minimum) || !std::isfinite(maximum) ||
            !std::isfinite(maximum-minimum) || minimum>=maximum ||
            (maximum-minimum)/4096<16*std::numeric_limits<Real>::epsilon()*std::max(std::abs(minimum),std::abs(maximum)))
            throw std::runtime_error("Enter a valid search interval");
    } else if (parts.size()!=1) throw std::runtime_error("Use equation;minimum;maximum for a search");
    std::vector<std::string> exact;
    try {
        exact=polynomialRoots(combine(rationalExpression(equation.left,equation.left.root),
                                      rationalExpression(equation.right,equation.right.root),"-"));
        if (exact.back().rfind("Remaining polynomial:",0)!=0) return exact;
    } catch (const Unsupported&) {
        try {
            if (!contains(equation.right,equation.right.root,"x")) exact=isolate(equation.left,equation.right);
            else if (!contains(equation.left,equation.left.root,"x")) exact=isolate(equation.right,equation.left);
            if (!exact.empty()) return exact;
        } catch (const Unsupported&) {}
    }
    auto approximate=numerical(equation,minimum,maximum);
    if (exact.empty()) exact.push_back("No exact form found");
    exact.insert(exact.end(),approximate.begin(),approximate.end());
    return exact;
}

class Solver {
    Screen screen;
    Editor input;
    std::vector<std::string> result;
    int first=0, page=0;

    void runSolve() {
        first=0;
        try { result=solve(input.value); }
        catch (const std::exception& error) { result={error.what()}; }
    }

    void scroll(int delta) {
        first=std::clamp(first+delta,0,std::max(0,static_cast<int>(result.size())-7));
    }

    void action(const std::string& id) {
        if (id=="@go") runSolve();
        else if (id=="@up") scroll(-1);
        else if (id=="@down") scroll(1);
        else if (id=="@keyboard") toggleKeyboard();
        else if (id=="@numbers") page=0;
        else if (id=="@math") page=1;
        else if (id=="@examples") page=2;
        else if (id=="@linear") input.reset("?*x+?=?");
        else if (id=="@quadratic") input.reset("?*x^2+?*x+?=0");
        else if (id=="@rational") input.reset("(?)/(?)=?");
        else if (id=="@system") input.reset("?*x+?*y=?;?*x+?*y=?");
        else if (id=="@sine") input.reset("sin(?*x+?)=?");
        else if (id=="@log") input.reset("log(?,?*x+?)=?");
        else if (id=="@exp") input.reset("(?)^(?*x+?)=?");
        else if (id=="@bounds") {
            auto parts=separate(input.value);
            if (parts.size()>1 && parts[1].find('=')!=std::string::npos) {
                result={"Search intervals apply to a single equation"};
                first=0;
                return;
            }
            input.reset((parts[0].empty() ? "?" : parts[0])+";?;?");
        } else if (id=="@clear") { input.reset(); result.clear(); first=0; }
        else input.action(id);
    }

    void draw() {
        screen.start();
        screen.label("Equation solver",24,15,accent);
        screen.label("Trig uses radians",685,15,muted,190);
        input.draw(screen,{24,54,852,56},"Enter an equation or an expression equal to zero");
        editorButtons(screen,24,122,858);
        screen.fill({24,177,852,218},surface);
        if (result.empty()) screen.label("Enter an equation and tap Solve",36,192,muted);
        else {
            for (int i=0;i<7 && i+first<static_cast<int>(result.size());++i) {
                auto line=result[i+first];
                for (size_t pos=line.find("sqrt(");pos!=std::string::npos;pos=line.find("sqrt(",pos+3))
                    line.replace(pos,4,"√");
                screen.label(line,36,184+i*29,i+first==0 ? accent : ink,755);
            }
            if (result.size()>7) {
                screen.button({804,188,61,44},"Up","@up");
                screen.button({804,238,61,44},"Down","@down");
                screen.label(std::to_string(first+1)+"/"+std::to_string(result.size()),804,290,muted,60);
            }
        }
        screen.grid({{"Solve","@go"},{"Set search interval","@bounds"}},24,404,858,48,2);
        const Keys tabs{{"Keypad","@numbers"},{"Expressions","@math"},{"Equation templates","@examples"}};
        for (int i=0;i<3;++i)
            screen.button({24+286*i,461,279,42},tabs[i].first,tabs[i].second,page==i);
        Keys numericalKeys=numberKeys;
        numericalKeys.insert(numericalKeys.end(),{{"x","x"},{"y","y"},{"z","z"},{"=","="},
                                                 {"(", "("},{")",")"},{"^","^"},{";",";"}});
        const Keys examples{
            {"Linear","@linear"},{"Quadratic","@quadratic"},{"Fraction","@rational"},{"Linear system","@system"},
            {"Sine","@sine"},{"Logarithm","@log"},{"Exponential","@exp"},{"Search interval","@bounds"}
        };
        screen.grid(page==0 ? numericalKeys : page==1 ? templates : examples,24,514,858,218,4);
        SDL_RenderPresent(screen.renderer);
    }

public:
    int run() {
        if (!screen.open("Equation solver",900,750)) {
            std::fprintf(stderr,"%s\n",errorMessage().c_str());
            return 1;
        }
        SDL_StopTextInput();
        input.reset("x^2-2=0");
        runSolve();
        draw();
        SDL_Event event;
        while (SDL_WaitEvent(&event)) {
            if (event.type==SDL_QUIT) break;
            if (event.type==SDL_MOUSEBUTTONDOWN && event.button.button==SDL_BUTTON_LEFT)
                action(screen.hit(event.button.x,event.button.y));
            else if (event.type==SDL_MOUSEWHEEL) scroll(-event.wheel.y);
            else if (event.type==SDL_TEXTINPUT) input.insert(event.text.text);
            else if (event.type==SDL_KEYDOWN) {
                const auto key=event.key.keysym.sym;
                if (key==SDLK_RETURN || key==SDLK_KP_ENTER) runSolve();
                else if (key==SDLK_PAGEUP) scroll(-7);
                else if (key==SDLK_PAGEDOWN) scroll(7);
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

int main(int,char**) { return Solver().run(); }
