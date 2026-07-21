#define _USE_MATH_DEFINES
#define MAX_POINTS 10000
#include <stdio.h>
#include <string.h>
#include <ctype.h>
#include <stdlib.h>
#include <math.h>
#include <complex.h>


void eqmode();
 
#ifndef M_PI
#define M_PI 3.14159265358979323846
#endif

double sgn(double x){
    if (x > 0) return 1;
    if (x < 0) return -1;
    return 0;
}
double H(double x) {
    if (x >= 0) return 1; 
    return 0;
}

double kroneker(double i, double j){
    return (i == j)? 1.0 : 0.0;
}

double akkerman(double m, double n){
    if (m == 0) return n+1;
    if (m > 0 && n == 0) return akkerman(m-1, 1);
    if (m>0 && n>0) return akkerman(m-1, akkerman(m, n-1));
}


typedef enum { ERROR, T_EOF, NUM, MINUS, PLUS, MOD, MUL, SQRT, POW, DIV, L_PAREN, R_PAREN, FACT, SIN, COS, TAN, COT, SEC, COSEC, ARCSIN, ARCCOS, ARCTAN, ARCCOT, ARCSEC, ARCCOSEC,
    GAMMA, DELTA, SGN, HEVISIDE, ABS, LN, LG, LD, LOG, KRONEKER, AKKER
} TokenType;
// не забыть добавить: гамма функцию, дельта-функцию, 
// обратттные к ним
typedef struct {
    TokenType type;
    int value;
} Token;

typedef struct Node {
    TokenType type;
    int value;
    struct Node *right, *left;
} Node;

int pos = 0;
Token current;
const char *input;

Token getNextToken() {
    Token t;
    while (input[pos] != '\0') {
        char c = input[pos];
        if (isspace(c)) { pos++; continue; }
        
        if (isalpha(c)) {
            char buf[10];
            int i = 0;
            while (isalpha(input[pos])) {
                buf[i++] = input[pos++];
            }
            buf[i] = '\0';
            if (strcmp(buf, "sin") == 0) { t.type = SIN; return t; }
            if (strcmp(buf, "cos") == 0) { t.type = COS; return t; }
            if (strcmp(buf, "tan") == 0) { t.type = TAN; return t; }
            if (strcmp(buf, "cot") == 0) { t.type = COT; return t; }
            if (strcmp(buf, "sec") == 0) { t.type = SEC; return t; }
            if (strcmp(buf, "csc") == 0) { t.type = COSEC; return t; }
            if (strcmp(buf, "arcsin") == 0) { t.type = ARCSIN; return t;}
            if (strcmp(buf, "arccos") == 0) { t.type = ARCCOS; return t;}
            if (strcmp(buf, "arctan") == 0) { t.type = ARCTAN; return t;}
            if (strcmp(buf, "arccot") == 0) { t.type = ARCCOT; return t;}
            if (strcmp(buf, "arcsec") == 0) { t.type = ARCSEC; return t;}
            if (strcmp(buf, "arccsc") == 0) { t.type = ARCCOSEC; return t;}
            if (strcmp(buf, "gamma") == 0) {t.type = GAMMA; return t;}
            if (strcmp(buf, "delta") == 0) {t.type = DELTA; return t;}
            if (strcmp(buf, "sgn") == 0) {t.type = SGN;  return t;}
            if (strcmp(buf, "H") == 0) {t.type = HEVISIDE; return t;}
            if (strcmp(buf, "abs") == 0) {t.type = ABS; return t;}
            if (strcmp(buf, "ln") == 0) {t.type = LN; return t;}
            if (strcmp(buf, "lg") == 0) {t.type = LG; return t;}
            if (strcmp(buf, "ld") == 0) {t.type = LD; return t;}
            if (strcmp(buf, "kroneker") == 0) {t.type = KRONEKER; return t;}
            if (strcmp(buf, "akkerman") == 0) {t.type = AKKER; return t;}
            if (buf[0] == 'e') { t.type = T_EOF; return t; } 
        }

        if (isdigit(c)) {
            int value = 0;
            while (isdigit(input[pos])) {
                value = value * 10 + (input[pos] - '0');
                pos++;
            }
            t.type = NUM; t.value = value;
            return t;
        }

        pos++;
        switch (c) {
            case '*': t.type = MUL; return t;
            case '+': t.type = PLUS; return t;
            case '-': t.type = MINUS; return t;
            case '/': t.type = DIV; return t;
            case '%': t.type = MOD; return t;
            case 'S': t.type = SQRT; return t;
            case '^': t.type = POW; return t;
            case '(': t.type = L_PAREN; return t;
            case ')': t.type = R_PAREN; return t;
            case '!': t.type = FACT; return t;
        }
    }
    t.type = T_EOF;
    return t;
}


void next() { current = getNextToken(); }

Node* new_node(TokenType type, Node* left, Node* right) {
    Node* n = malloc(sizeof(Node));
    n->type = type; n->left = left; n->right = right;
    return n;
}

Node* parse_expr();

Node* parse_factor() {
    Node* node = NULL;

    if (current.type == NUM) {
        node = malloc(sizeof(Node));
        node->type = NUM; node->value = current.value; node->left = node->right = NULL;
        next();
    } else if (
                current.type == SQRT || 
                current.type == SIN || 
                current.type == COS || 
                current.type == TAN || 
                current.type == COT || 
                current.type == SEC || 
                current.type == COSEC ||
                current.type == ARCSIN ||
                current.type == ARCCOS ||
                current.type == ARCTAN ||
                current.type == ARCCOT ||
                current.type == ARCSEC ||
                current.type == ARCCOSEC ||
                current.type == GAMMA ||
                current.type == DELTA ||
                current.type == SGN ||
                current.type == HEVISIDE ||
                current.type == ABS ||
                current.type == LN ||
                current.type == LG ||
                current.type == LD ||
                current.type == LOG ||
                current.type == KRONEKER ||
                current.type == AKKER
        ) {
        TokenType op = current.type;
        next();
        node = new_node(op, parse_factor(), NULL); 
    } else if (current.type == L_PAREN) {
        next();
        node = parse_expr();
        next(); 
    }

    while (current.type == FACT) {
        node = new_node(FACT, node, NULL);
        next();
    }

    return node;
}


Node* parse_power() {
    Node* node = parse_factor();
    if (current.type == POW) {
        next();
        node = new_node(POW, node, parse_power());
    }
    return node;
}

Node* parse_term() {
    Node* node = parse_power();
    while (current.type == MUL || current.type == DIV || current.type == MOD) {
        TokenType op = current.type;
        next();
        node = new_node(op, node, parse_power());
    }
    return node;
}
Node* parse_expr() {
    Node* node = parse_term();
    while (current.type == PLUS || current.type == MINUS) {
        TokenType op = current.type;
        next();
        node = new_node(op, node, parse_term());
    }
    return node;
}

double eval(Node* n) {
    if (!n) return 0;
    switch (n->type) {
        case NUM:   return n->value;
        case PLUS:  return eval(n->left) + eval(n->right);
        case MINUS: return eval(n->left) - eval(n->right);
        case MUL:   return eval(n->left) * eval(n->right);
        case DIV: {
            double r = eval(n->right);
            return (r != 0) ? eval(n->left) / r : 0;
        }
        case MOD:   return fmod(eval(n->left), eval(n->right));
        case POW:   return pow(eval(n->left), eval(n->right));
        case SQRT:  return sqrt(eval(n->left));
        case FACT: return tgamma(eval(n->left) + 1);
        case SIN: return sin(eval(n->left) * M_PI/180.0);
        case COS: return cos(eval(n->left) * M_PI/180.0);
        case TAN: return tan(eval(n->left) * M_PI/180.0);
        case COT: return 1.0/tan((eval(n->left) * M_PI/180.0));
        case SEC: return 1.0/cos(eval(n->left) * M_PI/180.0);
        case COSEC: return 1.0/sin(eval(n->left) * M_PI/180.0);
        case ARCSIN: return asin(eval(n->left) * M_PI/180.0);
        case ARCCOS: return acos(eval(n->left) * M_PI/180.0);
        case ARCTAN: return atan(eval(n->left) * M_PI/180.0);
        case ARCCOT: return atan(1.0/(eval(n->left) * M_PI/180.0));
        case ARCSEC: return acos(1.0/(eval(n->left) * M_PI/180.0));
        case ARCCOSEC: return asin(1.0/(eval(n->left) * M_PI/180.0));
        case GAMMA: return tgamma(eval(n->left));
        case SGN: return sgn(eval(n->left));
        case HEVISIDE: return H(eval(n->left));
        case ABS: return fabs(eval(n->left));
        case LN: return log(eval(n->left));
        case LG: return log10(eval(n->left));
        case LD: return log2(eval(n->left));
        case LOG: return log(eval(n->left)) / log(eval(n->right));
        case KRONEKER: return kroneker(eval(n->left), eval(n->right));
        case AKKER: return akkerman(eval(n->left), eval(n->right));
        default:    return 0;
    }
}
char *operators[32][2] = {
	{"+", "plus. example: 2+2"},
	{"-", "minus. exampe: 5-3"},
	{"*", "mul. example: 5*5"},
	{"/", "divide. example: 9/3"},
	{"S", "?. example: S2 = 1.41429"},
	{"^", "a^b. example: 2^2"},
    {"F", "n!. example: 3! = 1*2*3 = 6"},
    {"sin", "sinus. example: sin 45 = 0.7071"},
    {"cos", "cosinus. example: cos 45 = 0.7071"},
    {"tan", "tangens. example: tan 45 = 1"},
    {"cot", "cotangens. example: cot 45 = 1"},
    {"sec", "secans. example: sec 45 = 1.41429"},
    {"csc", "cosecans. example: csc 45 = 1.41429"},
    {"arcsin", "sin^-1. example: arcsin 1 = 90"},
    {"arccos", "cos^-1. example: arccos 1 = 0"},
    {"arctan", "tan^-1. example: arctan 1 = 45"},
    {"arccot", "cot^-1. example: arccot 1 = 45"},
    {"arcsec", "sec^-1. example: arcsec S2 = 45"},
    {"arccsc", "csc^-1. example: arccsc S2 = 45"},
    {"gamma", "gamma-function. example: gamma 2 = 1! = 1"},
    {"sgn", "signum-function. example: sgn -54565  = 1"},
    {"H", "Heviside-function. example: H 5 = 1"},
    {"abs", "|x|. example: |-3| = |3| = 3"},
    {"ln", "natural log. example: ln 2.71828182859 ~ 1"},
    {"lg", "log_10 x. example: lg 10 = 1"},
    {"ld", "log_2 x. example: ld 1 = 0"},
    {"log", "log_a b. example: 2 log 4 = 2"},
    {"kroneker", "kroneker's symbol or delta of kroneker. example: 2 kroneker 3 = 0"},
    {"akkerman", "akkerman-function. example: 1 akkerman 1 = 3"},
    {"d", "eq-solver mode"},
    {"e", "exit. example: e"},
	{"5+(S9 + 2^2*2)/2", "EXAMPLE"}
};

int main() {
    char expr[100];
    printf("<< INTERMATH MATHEMATIC COMPILER 2.0 >> (C) ABOBIX INC.\n");
    
    while (1) {
        printf("> ");
        if (!fgets(expr, sizeof(expr), stdin)) break;
        if (expr[0] == 'd') eqmode();
        if (expr[0] == 'e') break;

        input = expr;
        pos = 0;
        next();
        
        Node* root = parse_expr();
        if (root) {
            printf("Result: %g\n", eval(root));
        }
    }
    return 0;
}


char *equtypes[6][2] = {
    {"ax^2 + bx + c = 0", "square eq. example: 2x^2 + 3x + 1 = 0"},
    {"trig x = a", "trigonometryc eq. example: cos x = 1"},
    {"ax^4 + bx^2 + c = 0", "double-square equ. example: 2x^4 + 3x^2 + 1 = 0"},
    {"ax + b = c", "basic linear equation. example: 5x + 1 = 6"},
    {"ax^3 + bx^2 + cx + d = 0", "full cube equ"},
    {"q", "quit from mode. "}
}; 

/*void eqmode() {
    int a_loop = 1; 
    printf("<<< INTERMATH MATHEMATIC COMPILER - EQU SOLVER MODE >>> (C) ABOBIX INC.\n");
    
    for(int i = 0; i < 6; i++) { 
        printf("%s: %s\n", equtypes[i][0], equtypes[i][1]);
    }

    while (a_loop == 1) {
        printf("\nselect type of equ (1-4, 5 to quit): "); 
        int select;
        if (scanf("%d", &select) != 1) break; 

        if (select == 1) {
            double a, b, c;
            printf("write a, b, c: ");
            scanf("%lf %lf %lf", &a, &b, &c); 
            
            double D = (b*b) - 4*a*c;
            if (D >= 0) {
                double x1 = (-b + sqrt(D))/(2*a);
                double x2 = (-b - sqrt(D))/(2*a);
                printf("your x_n: %g, %g\n", x1, x2);
            } else {
                double x1 = (-b + sqrt(abs(D)) * I)/(2*a);
                double x2 = (-b - sqrt(abs(D)) * I)/(2*a);
                printf("your x_n: %g, %g\n", x1, x2);
            }
        }
        else if (select == 2) {
            int type; 
            double val;
            printf("select: 1:sin, 2:cos, 3:tan, 4:cot, 5:sec, 6:csc\n");
            scanf("%d", &type);
            printf("write a: ");
            scanf("%lf", &val);
            
            double x;
            switch(type) { 
                case 1: x = asin(val); break;
                case 2: x = acos(val); break;
                case 3: x = atan(val); break;
                case 4: x = M_PI/2 - atan(val); break;
                case 5: x = acos(1.0/val); break;
                case 6: x = asin(1.0/val); break;
                default: continue;
            }
            printf("your x (rad): %g\n", x);
        }
        else if (select == 3) {
            double a, b, c;
            printf("write a, b, c: ");
            scanf("%lf %lf %lf", &a, &b, &c);
            double D = (b*b) - 4*a*c;
            if (D >= 0) {
                double t1 = (-b + sqrt(D))/(2*a);
                double t2 = (-b - sqrt(D))/(2*a);
                printf("your x_n`s: ");
                if (t1 >= 0) printf("x1,2 = ±%g ", sqrt(t1));
                if (t2 >= 0) printf("x3,4 = ±%g ", sqrt(t2));
                printf("\n");
            } else {
                double t1 = (-b + sqrt(abs(D)) * I)/(2*a);
                double t2 = (-b - sqrt(abs(D)) * I)/(2*a);
                double x1 = csqrt(t1);
                double x2 = -csqrt(t1);
                double x3 = csqrt(t2);
                double x4 = -csqrt(t2);
                printf("yout x_n`s: %g, %g, %g, %g", x1,x2,x3,x4);
            }
        }
        else if (select == 4) {
            double a, b, c;
            printf("write a, b, c: ");
            scanf("%lf %lf %lf", &a, &b, &c);
            if (a != 0) printf("your x: %g\n", (c - b) / a);
            else printf("error: a = 0\n");
        }
        else if (select == 5){
            double a, b, c, d;
            printf("write a, b, c, d:");
            scanf("%lf %lf %lf %lf", &a, &b, &c, &d);
            double p = ((3 * a * c)-(b*b)) / (3 * (a*a));
            double q = ((2 * (b*b*b)) - (9 * a * b * c) + (27 * (a*a) * d)) / (27 * (a*a*a));
            double y = cbrt(-(q/2) + sqrt(((q*q)/4) + ((p*p*p)/27))) + cbrt(-(q/2) - sqrt(((q*q)/4) + ((p*p*p)/27)));
            double complex omega = CMPLX(-0.5, sqrt(3.0) / 2.0);
            double complex omega2 = CMPLX(-0.5, -sqrt(3.0) / 2.0);
            double y2 = (cbrt(-(q/2) + sqrt(((q*q)/4) + ((p*p*p)/27))) * omega) + (cbrt(-(q/2) - sqrt(((q*q)/4) + ((p*p*p)/27))) * omega2);
            double y3  = (cbrt(-(q/2) + sqrt(((q*q)/4) + ((p*p*p)/27))) * omega2) + (cbrt(-(q/2) - sqrt(((q*q)/4) + ((p*p*p)/27))) * omega);
            double x1 = y -(b/(3*a));
            double x2 = y2 - (b/(3*a));
            double x3 = y2 - (b/(3*a));
            printf("your x_n`s: x1 = %f + %fi, x2 = %f + %fi, x3 = %f + %fi", creal(x1), cimag(x1), creal(x2), cimag(x2), creal(x3), cimag(x3));
            
        }
        else if (select == 6) {
            return;
        }
    }
}
*/
typedef struct {
    double x, y;
} Point;

/*void draw_plane(Point points[], int count, int size) {
    printf("\n<<<   PLANE  C. (POINTS: %d) >>>\n", count);
    
    for (int y = size; y >= -size; y--) {
        for (int x = -size; x <= size; x++) {
            int found = 0;
            for (int i = 0; i < count; i++) {
                if (round(points[i].x) == x && round(points[i].y) == y) {
                    found = 1;
                    break;
                }
            }

            if (found) printf(" * ");
            else if (x == 0 && y == 0) printf(" +  ");
            else if (x == 0) printf(" | ");
            else if (y == 0) printf("---");
            else printf("   ");
        }
        printf("\n");
    }
}
*/

void complexmode(){
    Point history[MAX_POINTS];
    b:
    printf("<<< INTERMATH MATHEMATIC COMPLIER - COMPLEX NUMBERS MODE >>> (C) ABOBIX INC.");
    int select;
    while(1){
        if (scanf("%d", &select) != 1){
            while (getchar() != '\n'); 
                continue;
        }
        if (select == 1){
            int point_count = 0;
            double a, b;
            int size;
            a:
            printf("INPUT PLANE SIZE:");
            if (scanf("%lf", &size) != 1) goto a;
            printf("INSTRUCTION. INPUT N+1 N+1 (WHERE N - SIZE) TO QUIT FROM HERE");

            while (1) {
                printf("\nINPUT a b: ");
                if (scanf("%lf %lf", &a, &b) != 2) {
                    while (getchar() != '\n'); 
                    continue;
                }
                if (a == size + 1 && b == size + 1) goto  b; // P.S. Я знаю что гото это вред, но здесь я не вижу как безопасно выбраться
                if (point_count < MAX_POINTS) {
                    history[point_count].x = a;
                    history[point_count].y = b;
                    point_count++;
                }

                draw_plane(history, point_count, size);
            }

        }
        else if(select == 2){
            printf("coming  soooooooooooooooooooooooooooooooooooooooooooooooooooooooooonnnnnnnnnnnnnnnnnnnnnn!!!!!!!!!!!!!!");
        }
        else if (select == 3){
            printf("coming  soooooooooooooooooooooooooooooooooooooooooooooooooooooooooonnnnnnnnnnnnnnnnnnnnnn!!!!!!!!!!!!!!");
        }
    }
}