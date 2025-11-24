#include "calculadora.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>
#include <math.h>
#include <errno.h>

#ifndef M_PI
#define M_PI 3.14159265358979323846
#endif


static void comma_to_dot(char *s) { for (; *s; ++s) if (*s == ',') *s = '.'; }
static int streqi(const char *a, const char *b) { while (*a && *b) { if (tolower((unsigned char)*a) != tolower((unsigned char)*b)) return 0; a++; b++; } return *a==0 && *b==0; }
static int is_number_token(const char *tok) { if (!tok || !*tok) return 0; const char *p = tok; if (*p=='+'||*p=='-') p++; int hasdigit=0, hasdot=0; while(*p){ if(isdigit((unsigned char)*p)) hasdigit=1; else if(*p=='.'){ if(hasdot) return 0; hasdot=1; } else return 0; p++; } return hasdigit; }
static int is_binary_op(const char *tok){ return streqi(tok,"+")||streqi(tok,"-")||streqi(tok,"*")||streqi(tok,"/")||streqi(tok,"%")||streqi(tok,"^"); }
static int is_unary_func(const char *tok){ return streqi(tok,"sen")||streqi(tok,"cos")||streqi(tok,"tg")||streqi(tok,"log")||streqi(tok,"raiz"); }

typedef enum { LEFT_ASSOC, RIGHT_ASSOC } assoc_t;
static int op_prec(const char *op){ if (streqi(op,"+")||streqi(op,"-")) return 2; if (streqi(op,"*")||streqi(op,"/")||streqi(op,"%")) return 3; if (streqi(op,"^")) return 4; return 0; }
static assoc_t op_assoc(const char *op){ if (streqi(op,"^")) return RIGHT_ASSOC; return LEFT_ASSOC; }


char * getFormaPosFixa(char *StrInFixa) {
    if (!StrInFixa) return NULL;
    char *s = strdup(StrInFixa);
    if (!s) return NULL;
    comma_to_dot(s);

    
    char **opstack = NULL; int opcap = 0, optop = 0;
    char **out = NULL; int outcap = 0, outlen = 0;

    #define PUSH_OP(tok) do { if(optop>=opcap){ int nc = opcap?opcap*2:64; char **tmp=realloc(opstack,sizeof(char*)*nc); if(!tmp) goto err; opstack=tmp; opcap=nc; } opstack[optop++]=tok; } while(0)
    #define POP_OP() (optop>0?opstack[--optop]:NULL)
    #define PEEK_OP() (optop>0?opstack[optop-1]:NULL)
    #define APPEND_OUT(tok) do { if(outlen>=outcap){ int nc = outcap?outcap*2:128; char **tmp=realloc(out,sizeof(char*)*nc); if(!tmp) goto err; out=tmp; outcap=nc; } out[outlen++]=tok; } while(0)

    
    char *p = s;
    while (*p) {
        if (isspace((unsigned char)*p)) { p++; continue; }
        if (isdigit((unsigned char)*p) || ((*p=='+'||*p=='-') && isdigit((unsigned char)*(p+1)))) {
            char *start = p;
            if (*p=='+'||*p=='-') p++;
            while (isdigit((unsigned char)*p)) p++;
            if (*p=='.') { p++; while (isdigit((unsigned char)*p)) p++; }
            size_t n = p - start;
            char *num = malloc(n+1); if(!num) goto err;
            memcpy(num, start, n); num[n]=0;
            APPEND_OUT(num);
            continue;
        }
        if (isalpha((unsigned char)*p)) {
            char *start = p;
            while (isalpha((unsigned char)*p)) p++;
            size_t n = p - start;
            char *id = malloc(n+1); if(!id) goto err;
            memcpy(id,start,n); id[n]=0;
            PUSH_OP(id);
            continue;
        }

        char ch = *p;
        if (ch=='+'||ch=='-'||ch=='*'||ch=='/'||ch=='%'||ch=='^') {
            char *op = malloc(2); if(!op) goto err; op[0]=ch; op[1]=0;
            while (PEEK_OP() && (is_binary_op(PEEK_OP()) || is_unary_func(PEEK_OP()))) {
                char *top = PEEK_OP();
                int top_prec = is_binary_op(top)?op_prec(top):5; /* functions high */
                int cur_prec = op_prec(op);
                if ( (op_assoc(op)==LEFT_ASSOC && top_prec >= cur_prec) || (op_assoc(op)==RIGHT_ASSOC && top_prec > cur_prec) ) {
                    char *popped = POP_OP();
                    APPEND_OUT(popped);
                } else break;
            }
            PUSH_OP(op);
            p++; continue;
        }
        if (ch=='(') { char *t = malloc(2); if(!t) goto err; t[0]='('; t[1]=0; PUSH_OP(t); p++; continue; }
        if (ch==')') {
            int found = 0;
            while (optop>0) {
                char *top = POP_OP();
                if (top[0]=='(' && top[1]==0) { free(top); found = 1; break; }
                APPEND_OUT(top);
            }
            if (!found) goto err; 
            if (PEEK_OP() && is_unary_func(PEEK_OP())) {
                char *fn = POP_OP(); APPEND_OUT(fn);
            }
            p++; continue;
        }
        goto err;
    }


    while (optop>0) {
        char *top = POP_OP();
        if (top[0]=='(' && top[1]==0) { free(top); goto err; }
        APPEND_OUT(top);
    }


    size_t tot = 0; for (int i=0;i<outlen;i++) tot += strlen(out[i]) + 1;
    char *res = malloc(tot+1); if(!res) goto err;
    char *q = res; for (int i=0;i<outlen;i++){
        size_t l = strlen(out[i]); memcpy(q, out[i], l); q+=l; if (i<outlen-1) *q++=' '; else *q++='\0';
        free(out[i]);
    }

    free(out); free(opstack); free(s);
    return res;

err:
    if (opstack) { for (int i=0;i<optop;i++) free(opstack[i]); free(opstack); }
    if (out) { for (int i=0;i<outlen;i++) free(out[i]); free(out); }
    free(s);
    return NULL;
}


static char * maybe_paren_left(char *left, int left_prec, int op_prec_val) {
    if (left_prec < op_prec_val) {
        size_t n = strlen(left) + 3;
        char *res = malloc(n);
        if (!res) { free(left); return NULL; }
        snprintf(res, n, "(%s)", left);
        free(left);
        return res;
    }
    return left;
}
static char * maybe_paren_right(char *right, int right_prec, int op_prec_val, const char *op) {
    if (right_prec < op_prec_val || (streqi(op,"^") && right_prec == op_prec_val)) {
        size_t n = strlen(right) + 3;
        char *res = malloc(n);
        if (!res) { free(right); return NULL; }
        snprintf(res, n, "(%s)", right);
        free(right);
        return res;
    }
    return right;
}

typedef struct { char *expr; int prec; } ExprItem;
typedef struct { ExprItem *items; int top; int cap; } ExprStack;
static ExprStack *es_create(int cap){ ExprStack *s=malloc(sizeof(ExprStack)); if(!s) return NULL; s->items=malloc(sizeof(ExprItem)*cap); if(!s->items){ free(s); return NULL;} s->top=0; s->cap=cap; return s; }
static void es_free(ExprStack *s){ if(!s) return; for (int i=0;i<s->top;i++) free(s->items[i].expr); free(s->items); free(s); }
static int es_push(ExprStack *s, char *expr, int prec){ if(s->top>=s->cap){ int ncap=s->cap*2; ExprItem *nitems=realloc(s->items,sizeof(ExprItem)*ncap); if(!nitems) return 0; s->items=nitems; s->cap=ncap; } s->items[s->top].expr=expr; s->items[s->top].prec=prec; s->top++; return 1; }
static int es_pop(ExprStack *s, char **expr_out, int *prec_out){ if(s->top<=0) return 0; s->top--; *expr_out=s->items[s->top].expr; *prec_out=s->items[s->top].prec; return 1; }

char * getFormaInFixa(char *Str) {
    if (!Str) return NULL;
    char *s = strdup(Str);
    if (!s) return NULL;
    comma_to_dot(s);

    ExprStack *st = es_create(64);
    if (!st) { free(s); return NULL; }

    char *saveptr = NULL;
    char *tok = strtok_r(s, " \t\r\n", &saveptr);
    while (tok) {
        if (is_number_token(tok)) {
            char *num = strdup(tok);
            if (!num) { es_free(st); free(s); return NULL; }
            es_push(st, num, 6);
        } else if (is_unary_func(tok)) {
            char *opnd; int opnd_prec;
            if (!es_pop(st, &opnd, &opnd_prec)) { es_free(st); free(s); return NULL; }
            size_t n = strlen(tok) + 1 + strlen(opnd) + 3;
            char *res = malloc(n);
            if (!res) { free(opnd); es_free(st); free(s); return NULL; }
            snprintf(res, n, "%s(%s)", tok, opnd);
            free(opnd);
            es_push(st, res, 5);
        } else if (is_binary_op(tok)) {
            char *right; int rprec; char *left; int lprec;
            if (!es_pop(st, &right, &rprec) || !es_pop(st, &left, &lprec)) { if (right) free(right); es_free(st); free(s); return NULL; }
            int prec = op_prec(tok);
            left = maybe_paren_left(left, lprec, prec);
            if (!left) { free(right); es_free(st); free(s); return NULL; }
            right = maybe_paren_right(right, rprec, prec, tok);
            if (!right) { free(left); es_free(st); free(s); return NULL; }
            size_t n = strlen(left) + strlen(tok) + strlen(right) + 2;
            char *res = malloc(n+1);
            if (!res) { free(left); free(right); es_free(st); free(s); return NULL; }
            snprintf(res, n+1, "%s%s%s", left, tok, right);
            free(left); free(right);
            es_push(st, res, prec);
        } else {
            es_free(st); free(s); return NULL;
        }
        tok = strtok_r(NULL, " \t\r\n", &saveptr);
    }

    if (st->top != 1) { es_free(st); free(s); return NULL; }
    char *final_expr = NULL; int final_prec = 0;
    es_pop(st, &final_expr, &final_prec);
    es_free(st);
    free(s);
    return final_expr;
}


typedef struct { double *items; int top; int cap; } NumStack;
static NumStack *ns_create(int cap){ NumStack *s=malloc(sizeof(NumStack)); if(!s) return NULL; s->items=malloc(sizeof(double)*cap); if(!s->items){ free(s); return NULL; } s->top=0; s->cap=cap; return s; }
static void ns_free(NumStack *s){ if(!s) return; free(s->items); free(s); }
static int ns_push(NumStack *s, double v){ if(s->top>=s->cap){ int ncap=s->cap*2; double *nitems=realloc(s->items,sizeof(double)*ncap); if(!nitems) return 0; s->items=nitems; s->cap=ncap; } s->items[s->top++]=v; return 1; }
static int ns_pop(NumStack *s, double *out){ if(s->top<=0) return 0; s->top--; *out = s->items[s->top]; return 1; }

float getValorPosFixa(char *StrPosFixa) {
    if (!StrPosFixa) return NAN;
    char *s = strdup(StrPosFixa);
    if (!s) return NAN;
    comma_to_dot(s);

    NumStack *st = ns_create(64);
    if (!st) { free(s); return NAN; }

    char *saveptr = NULL;
    char *tok = strtok_r(s, " \t\r\n", &saveptr);
    errno = 0;
    while (tok) {
        if (is_number_token(tok)) {
            char *endptr = NULL;
            double val = strtod(tok, &endptr);
            if (endptr == tok) { ns_free(st); free(s); return NAN; }
            ns_push(st, val);
        } else if (is_unary_func(tok)) {
            double a;
            if (!ns_pop(st, &a)) { ns_free(st); free(s); return NAN; }
            double res;
            if (streqi(tok,"sen")) {
                res = sin(a * M_PI / 180.0);
            } else if (streqi(tok,"cos")) {
                res = cos(a * M_PI / 180.0);
            } else if (streqi(tok,"tg")) {
                double rad = a * M_PI / 180.0;
                double c = cos(rad);
                if (fabs(c) < 1e-12) { ns_free(st); free(s); return NAN; }
                res = tan(rad);
            } else if (streqi(tok,"log")) {
                if (a <= 0.0) { ns_free(st); free(s); return NAN; }
                res = log10(a);
            } else if (streqi(tok,"raiz")) {
                if (a < 0.0) { ns_free(st); free(s); return NAN; }
                res = sqrt(a);
            } else { ns_free(st); free(s); return NAN; }
            ns_push(st, res);
        } else if (is_binary_op(tok)) {
            double b,a;
            if (!ns_pop(st, &b) || !ns_pop(st, &a)) { ns_free(st); free(s); return NAN; }
            double r;
            if (streqi(tok,"+")) r = a + b;
            else if (streqi(tok,"-")) r = a - b;
            else if (streqi(tok,"*")) r = a * b;
            else if (streqi(tok,"/")) { if (b == 0.0) { ns_free(st); free(s); return NAN; } r = a / b; }
            else if (streqi(tok,"%")) { if (b == 0.0) { ns_free(st); free(s); return NAN; } r = fmod(a, b); }
            else if (streqi(tok,"^")) { r = pow(a, b); if (errno != 0) { ns_free(st); free(s); return NAN; } }
            else { ns_free(st); free(s); return NAN; }
            ns_push(st, r);
        } else {
            ns_free(st); free(s); return NAN;
        }
        tok = strtok_r(NULL, " \t\r\n", &saveptr);
    }

    if (st->top != 1) { ns_free(st); free(s); return NAN; }
    double finalv; ns_pop(st, &finalv);
    ns_free(st); free(s);
    return (float)finalv;
}
