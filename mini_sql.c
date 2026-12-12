/*
 * Mini SQL Database Engine  -  PPS Hackathon A.Y. 2026-27
 *
 * Supports:
 *   CREATE TABLE t (col1, col2, ...)
 *   INSERT INTO t VALUES (v1, v2, ...)
 *   SELECT * | col1, col2 FROM t [WHERE col op val] [ORDER BY col [ASC|DESC]]
 *   SELECT COUNT(*) | SUM(col) | AVG(col) | MIN(col) | MAX(col) FROM t [WHERE ...]
 *   WHERE conditions can be joined with AND / OR  (AND binds tighter)
 *   UPDATE t SET col = val [, col = val ...] [WHERE col op val]
 *   DELETE FROM t [WHERE col op val]
 *   DROP TABLE t | SHOW TABLES | HELP | EXIT
 *
 * Tables are saved to  <name>.tbl  and listed in  tables.db
 * They are loaded automatically when the program starts.
 *
 * Compile:  gcc mini_sql.c -o mini_sql
 * Run:      ./mini_sql
 */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>

/* ---------- limits ---------- */
#define MAX_TABLES 10
#define MAX_COLS   10
#define MAX_ROWS   200
#define VAL_LEN    64
#define MAX_TOK    64
#define LINE_LEN   512
#define INDEX_FILE "tables.db"

/* ---------- ANSI colours ---------- */
#define RESET   "\033[0m"
#define RED     "\033[1;31m"
#define GREEN   "\033[1;32m"
#define YELLOW  "\033[1;33m"
#define BLUE    "\033[1;34m"
#define CYAN    "\033[1;36m"

/* ---------- data structures ---------- */
typedef struct {
    char name[VAL_LEN];
    int  ncols;
    int  nrows;
    char cols[MAX_COLS][VAL_LEN];
    char data[MAX_ROWS][MAX_COLS][VAL_LEN];
} Table;

#define MAX_TERMS 5
typedef struct {            /* one test:  col op value */
    int  col;
    char op[3];
    char val[VAL_LEN];
} Term;

typedef struct {            /* WHERE t0 [AND|OR t1] [AND|OR t2] ... */
    int  n;                 /* number of terms (0 = no WHERE) */
    Term t[MAX_TERMS];
    int  join[MAX_TERMS];   /* join[i]: 0 = AND, 1 = OR  (links term i-1 and i) */
} Cond;

static Table tables[MAX_TABLES];
static int   ntables = 0;

typedef char Tokens[MAX_TOK][VAL_LEN];

/* ---------- small helpers ---------- */
static void err(const char *m) { printf(RED "Error: %s" RESET "\n", m); }
static void ok(const char *m)  { printf(GREEN "%s" RESET "\n", m); }

static int ieq(const char *a, const char *b) {      /* case-insensitive == */
    while (*a && *b) {
        if (tolower((unsigned char)*a) != tolower((unsigned char)*b)) return 0;
        a++; b++;
    }
    return *a == *b;
}

static int valid_ident(const char *s) {
    if (!*s) return 0;
    for (; *s; s++)
        if (!isalnum((unsigned char)*s) && *s != '_') return 0;
    return 1;
}

static Table *find_table(const char *name) {
    for (int i = 0; i < ntables; i++)
        if (ieq(tables[i].name, name)) return &tables[i];
    return NULL;
}

static int col_index(Table *t, const char *name) {
    for (int i = 0; i < t->ncols; i++)
        if (ieq(t->cols[i], name)) return i;
    return -1;
}

/* numbers compare numerically, everything else as text */
static int is_num(const char *s, double *d) {
    char *e;
    if (!*s) return 0;
    *d = strtod(s, &e);
    return *e == '\0';
}
static int cmp_values(const char *a, const char *b) {
    double x, y;
    if (is_num(a, &x) && is_num(b, &y)) return (x < y) ? -1 : (x > y);
    return strcmp(a, b);
}

/* ---------- string parsing: split a line into tokens ---------- */
static int tokenize(const char *s, Tokens tok) {
    int n = 0;
    while (*s) {
        if (isspace((unsigned char)*s) || *s == ';') { s++; continue; }
        if (n >= MAX_TOK) return -1;

        if (*s == '\'' || *s == '"') {                 /* quoted string */
            char q = *s++;
            int k = 0;
            while (*s && *s != q) { if (k < VAL_LEN - 1) tok[n][k++] = *s; s++; }
            if (*s != q) return -1;                    /* missing closing quote */
            s++;
            tok[n][k] = '\0';
            n++;
        } else if (strchr("(),=*", *s)) {              /* one-char symbol */
            tok[n][0] = *s++; tok[n][1] = '\0'; n++;
        } else if (*s == '<' || *s == '>' || *s == '!') {   /* < > <= >= != */
            tok[n][0] = *s++; tok[n][1] = '\0';
            if (*s == '=') { tok[n][1] = '='; tok[n][2] = '\0'; s++; }
            n++;
        } else {                                       /* word or number */
            int k = 0;
            while (*s && !isspace((unsigned char)*s) && !strchr("(),=*;<>!'\"", *s)) {
                if (k < VAL_LEN - 1) tok[n][k++] = *s;
                s++;
            }
            tok[n][k] = '\0';
            n++;
        }
    }
    return n;
}

/* ---------- file handling ---------- */
static void save_table(Table *t) {
    char fn[VAL_LEN + 8];
    snprintf(fn, sizeof fn, "%s.tbl", t->name);
    FILE *f = fopen(fn, "w");
    if (!f) { err("could not write table file"); return; }
    for (int c = 0; c < t->ncols; c++)
        fprintf(f, "%s%c", t->cols[c], c == t->ncols - 1 ? '\n' : '|');
    for (int r = 0; r < t->nrows; r++)
        for (int c = 0; c < t->ncols; c++)
            fprintf(f, "%s%c", t->data[r][c], c == t->ncols - 1 ? '\n' : '|');
    fclose(f);
}

static void save_index(void) {
    FILE *f = fopen(INDEX_FILE, "w");
    if (!f) return;
    for (int i = 0; i < ntables; i++) fprintf(f, "%s\n", tables[i].name);
    fclose(f);
}

/* split "a|b|c" into fields; returns number of fields */
static int split_line(const char *line, char out[][VAL_LEN], int max) {
    int n = 0, k = 0;
    for (;; line++) {
        if (*line == '\r') continue;
        if (*line == '|' || *line == '\n' || *line == '\0') {
            if (n < max) { out[n][k] = '\0'; n++; }
            k = 0;
            if (*line != '|') break;
        } else if (k < VAL_LEN - 1 && n < max) {
            out[n][k++] = *line;
        }
    }
    return n;
}

static void load_all(void) {
    FILE *idx = fopen(INDEX_FILE, "r");
    if (!idx) return;
    char name[LINE_LEN], line[LINE_LEN];

    while (ntables < MAX_TABLES && fgets(name, sizeof name, idx)) {
        name[strcspn(name, "\r\n")] = '\0';
        if (!*name) continue;

        char fn[LINE_LEN + 8];
        snprintf(fn, sizeof fn, "%s.tbl", name);
        FILE *f = fopen(fn, "r");
        if (!f) continue;

        Table *t = &tables[ntables];
        memset(t, 0, sizeof *t);
        strncpy(t->name, name, VAL_LEN - 1);

        if (fgets(line, sizeof line, f))
            t->ncols = split_line(line, t->cols, MAX_COLS);

        while (t->nrows < MAX_ROWS && fgets(line, sizeof line, f)) {
            if (split_line(line, t->data[t->nrows], MAX_COLS) == t->ncols)
                t->nrows++;
        }
        fclose(f);
        ntables++;
    }
    fclose(idx);
}

/* ---------- WHERE handling ---------- */
/* parses  WHERE col op val [AND|OR col op val ...]  starting at tok[pos].
   Returns the new position, or -1 on error. */
static int parse_where(Tokens tok, int n, int pos, Table *t, Cond *c) {
    c->n = 0;
    if (pos >= n || !ieq(tok[pos], "WHERE")) return pos;
    pos++;
    for (;;) {
        if (pos + 2 >= n) { err("incomplete WHERE clause"); return -1; }
        if (c->n >= MAX_TERMS) { err("too many conditions in WHERE"); return -1; }
        Term *tm = &c->t[c->n];
        tm->col = col_index(t, tok[pos]);
        if (tm->col < 0) { err("unknown column in WHERE"); return -1; }
        const char *op = tok[pos + 1];
        if (strcmp(op, "=") && strcmp(op, "!=") && strcmp(op, "<") &&
            strcmp(op, ">") && strcmp(op, "<=") && strcmp(op, ">=")) {
            err("operator must be one of = != < > <= >="); return -1;
        }
        strcpy(tm->op, op);
        strcpy(tm->val, tok[pos + 2]);
        c->n++;
        pos += 3;

        if (pos < n && (ieq(tok[pos], "AND") || ieq(tok[pos], "OR"))) {
            if (c->n >= MAX_TERMS) { err("too many conditions in WHERE"); return -1; }
            c->join[c->n] = ieq(tok[pos], "OR");
            pos++;
        } else break;
    }
    return pos;
}

static int term_true(Table *t, int r, Term *tm) {
    int d = cmp_values(t->data[r][tm->col], tm->val);
    if (!strcmp(tm->op, "="))  return d == 0;
    if (!strcmp(tm->op, "!=")) return d != 0;
    if (!strcmp(tm->op, "<"))  return d < 0;
    if (!strcmp(tm->op, ">"))  return d > 0;
    if (!strcmp(tm->op, "<=")) return d <= 0;
    return d >= 0;                                      /* ">=" */
}

/* AND binds tighter than OR:  a OR b AND c  ==  a OR (b AND c) */
static int row_matches(Table *t, int r, Cond *c) {
    if (c->n == 0) return 1;
    int result = 0;
    int group = term_true(t, r, &c->t[0]);              /* current AND-group */
    for (int i = 1; i < c->n; i++) {
        int v = term_true(t, r, &c->t[i]);
        if (c->join[i] == 0) group = group && v;        /* AND: extend group */
        else { result = result || group; group = v; }   /* OR: close group   */
    }
    return result || group;
}

/* ---------- neat table output ---------- */
static void print_sep(int w[], int nc) {
    printf(BLUE);
    for (int c = 0; c < nc; c++) {
        putchar('+');
        for (int i = 0; i < w[c] + 2; i++) putchar('-');
    }
    printf("+" RESET "\n");
}

static void print_table(Table *t, int cols[], int nc, int rows[], int nr) {
    int w[MAX_COLS];
    for (int c = 0; c < nc; c++) {
        w[c] = (int)strlen(t->cols[cols[c]]);
        for (int r = 0; r < nr; r++) {
            int l = (int)strlen(t->data[rows[r]][cols[c]]);
            if (l > w[c]) w[c] = l;
        }
    }
    print_sep(w, nc);
    for (int c = 0; c < nc; c++)
        printf(BLUE "|" CYAN " %-*s " RESET, w[c], t->cols[cols[c]]);
    printf(BLUE "|" RESET "\n");
    print_sep(w, nc);
    for (int r = 0; r < nr; r++) {
        for (int c = 0; c < nc; c++)
            printf(BLUE "|" RESET " %-*s ", w[c], t->data[rows[r]][cols[c]]);
        printf(BLUE "|" RESET "\n");
    }
    if (nr) print_sep(w, nc);
    printf(YELLOW "(%d row%s)" RESET "\n", nr, nr == 1 ? "" : "s");
}

/* ---------- commands ---------- */
static void do_create(Tokens tok, int n) {
    if (n < 6 || !ieq(tok[1], "TABLE") || strcmp(tok[3], "(")) {
        err("usage: CREATE TABLE name (col1, col2, ...)"); return;
    }
    if (!valid_ident(tok[2])) { err("table name may use letters, digits, _ only"); return; }
    if (find_table(tok[2])) { err("table already exists"); return; }
    if (ntables >= MAX_TABLES) { err("too many tables"); return; }

    Table *t = &tables[ntables];
    memset(t, 0, sizeof *t);
    strcpy(t->name, tok[2]);

    int pos = 4;
    while (pos < n) {
        if (t->ncols >= MAX_COLS) { err("too many columns"); return; }
        if (!valid_ident(tok[pos])) { err("bad column name"); return; }
        if (col_index(t, tok[pos]) >= 0) { err("duplicate column name"); return; }
        strcpy(t->cols[t->ncols++], tok[pos++]);
        if (pos < n && !strcmp(tok[pos], ","))      pos++;
        else if (pos < n && !strcmp(tok[pos], ")")) { pos++; break; }
        else { err("expected ',' or ')'"); return; }
    }
    if (pos != n || t->ncols == 0) { err("syntax error in CREATE TABLE"); return; }

    ntables++;
    save_table(t);
    save_index();
    ok("Table created.");
}

static void do_insert(Tokens tok, int n) {
    if (n < 6 || !ieq(tok[1], "INTO") || !ieq(tok[3], "VALUES") || strcmp(tok[4], "(")) {
        err("usage: INSERT INTO name VALUES (v1, v2, ...)"); return;
    }
    Table *t = find_table(tok[2]);
    if (!t) { err("no such table"); return; }
    if (t->nrows >= MAX_ROWS) { err("table is full"); return; }

    int pos = 5, k = 0;
    while (pos < n) {
        if (k >= t->ncols) { err("too many values"); return; }
        char *dst = t->data[t->nrows][k++];
        strcpy(dst, tok[pos++]);
        for (char *p = dst; *p; p++) if (*p == '|') *p = '/';   /* '|' is our file separator */
        if (pos < n && !strcmp(tok[pos], ","))      pos++;
        else if (pos < n && !strcmp(tok[pos], ")")) { pos++; break; }
        else { err("expected ',' or ')'"); return; }
    }
    if (pos != n)        { err("syntax error in INSERT"); return; }
    if (k != t->ncols)   { err("number of values does not match number of columns"); return; }

    t->nrows++;
    save_table(t);
    ok("1 row inserted.");
}

static void do_select(Tokens tok, int n) {
    int from = -1;
    for (int i = 1; i < n; i++)
        if (ieq(tok[i], "FROM")) { from = i; break; }
    if (from < 2 || from + 1 >= n) { err("usage: SELECT * FROM name [WHERE ...] [ORDER BY ...]"); return; }

    Table *t = find_table(tok[from + 1]);
    if (!t) { err("no such table"); return; }

    const char *fn = tok[1];
    int is_agg = (from == 5 && (ieq(fn, "COUNT") || ieq(fn, "SUM") || ieq(fn, "AVG") ||
                                ieq(fn, "MIN")   || ieq(fn, "MAX")) &&
                  !strcmp(tok[2], "(") && !strcmp(tok[4], ")"));
    int agg_col = -1;
    if (is_agg && strcmp(tok[3], "*")) {
        agg_col = col_index(t, tok[3]);
        if (agg_col < 0) { err("unknown column in function"); return; }
    } else if (is_agg && !ieq(fn, "COUNT")) {
        err("only COUNT accepts *"); return;
    }

    int cols[MAX_COLS], nc = 0;
    if (!is_agg) {
        if (!strcmp(tok[1], "*") && from == 2) {
            for (int c = 0; c < t->ncols; c++) cols[nc++] = c;
        } else {
            for (int i = 1; i < from; i += 2) {
                int c = col_index(t, tok[i]);
                if (c < 0) { err("unknown column in SELECT"); return; }
                if (nc >= MAX_COLS) { err("too many columns"); return; }
                cols[nc++] = c;
                if (i + 1 < from && strcmp(tok[i + 1], ",")) { err("expected ',' between columns"); return; }
            }
        }
    }

    Cond cond;
    int pos = parse_where(tok, n, from + 2, t, &cond);
    if (pos < 0) return;

    int order_col = -1, desc = 0;
    if (!is_agg && pos < n && ieq(tok[pos], "ORDER")) {
        if (pos + 2 >= n || !ieq(tok[pos + 1], "BY")) { err("usage: ORDER BY column [ASC|DESC]"); return; }
        order_col = col_index(t, tok[pos + 2]);
        if (order_col < 0) { err("unknown column in ORDER BY"); return; }
        pos += 3;
        if (pos < n && ieq(tok[pos], "DESC")) { desc = 1; pos++; }
        else if (pos < n && ieq(tok[pos], "ASC")) pos++;
    }
    if (pos != n) { err("syntax error: unexpected text at end of command"); return; }

    int rows[MAX_ROWS], nr = 0;
    for (int r = 0; r < t->nrows; r++)
        if (row_matches(t, r, &cond)) rows[nr++] = r;

    if (is_agg) {                                     /* one-cell result table */
        static Table tmp;
        memset(&tmp, 0, sizeof tmp);
        tmp.ncols = 1; tmp.nrows = 1;
        char up[8];
        int k = 0;
        for (; fn[k] && k < 7; k++) up[k] = (char)toupper((unsigned char)fn[k]);
        up[k] = '\0';
        snprintf(tmp.cols[0], VAL_LEN, "%s(%s)", up, tok[3]);
        char *out = tmp.data[0][0];

        if (!strcmp(up, "COUNT")) {
            snprintf(out, VAL_LEN, "%d", nr);
        } else if (nr == 0) {
            strcpy(out, strcmp(up, "SUM") ? "NULL" : "0");
        } else if (!strcmp(up, "SUM") || !strcmp(up, "AVG")) {
            double sum = 0, d;
            for (int i = 0; i < nr; i++) {
                if (!is_num(t->data[rows[i]][agg_col], &d)) { err("column is not numeric"); return; }
                sum += d;
            }
            if (!strcmp(up, "SUM")) snprintf(out, VAL_LEN, "%.10g", sum);
            else                    snprintf(out, VAL_LEN, "%.2f", sum / nr);
        } else {                                      /* MIN / MAX */
            int best = rows[0], want_min = !strcmp(up, "MIN");
            for (int i = 1; i < nr; i++) {
                int d = cmp_values(t->data[rows[i]][agg_col], t->data[best][agg_col]);
                if (want_min ? d < 0 : d > 0) best = rows[i];
            }
            strcpy(out, t->data[best][agg_col]);
        }
        int c0[1] = {0}, r0[1] = {0};
        print_table(&tmp, c0, 1, r0, 1);
        return;
    }

    if (order_col >= 0) {                             /* stable insertion sort of row indexes */
        for (int i = 1; i < nr; i++) {
            int key = rows[i], j = i - 1;
            while (j >= 0) {
                int d = cmp_values(t->data[rows[j]][order_col], t->data[key][order_col]);
                if (desc) d = -d;
                if (d <= 0) break;
                rows[j + 1] = rows[j];
                j--;
            }
            rows[j + 1] = key;
        }
    }
    print_table(t, cols, nc, rows, nr);
}

static void do_update(Tokens tok, int n) {
    if (n < 6 || !ieq(tok[2], "SET")) { err("usage: UPDATE name SET col = val [WHERE ...]"); return; }
    Table *t = find_table(tok[1]);
    if (!t) { err("no such table"); return; }

    int set_col[MAX_COLS], ns = 0, pos = 3;
    char set_val[MAX_COLS][VAL_LEN];
    for (;;) {
        if (pos + 2 >= n || strcmp(tok[pos + 1], "=")) { err("expected  col = value"); return; }
        int c = col_index(t, tok[pos]);
        if (c < 0) { err("unknown column in SET"); return; }
        if (ns >= MAX_COLS) { err("too many assignments"); return; }
        set_col[ns] = c;
        strcpy(set_val[ns], tok[pos + 2]);
        ns++;
        pos += 3;
        if (pos < n && !strcmp(tok[pos], ",")) pos++; else break;
    }

    Cond cond;
    pos = parse_where(tok, n, pos, t, &cond);
    if (pos < 0) return;
    if (pos != n) { err("syntax error: unexpected text at end of command"); return; }

    int changed = 0;
    for (int r = 0; r < t->nrows; r++) {
        if (!row_matches(t, r, &cond)) continue;
        for (int i = 0; i < ns; i++) strcpy(t->data[r][set_col[i]], set_val[i]);
        changed++;
    }
    save_table(t);
    printf(GREEN "%d row(s) updated." RESET "\n", changed);
}

static void do_delete(Tokens tok, int n) {
    if (n < 3 || !ieq(tok[1], "FROM")) { err("usage: DELETE FROM name [WHERE ...]"); return; }
    Table *t = find_table(tok[2]);
    if (!t) { err("no such table"); return; }

    Cond cond;
    int pos = parse_where(tok, n, 3, t, &cond);
    if (pos < 0) return;
    if (pos != n) { err("syntax error: unexpected text at end of command"); return; }

    int w = 0, removed = 0;
    for (int r = 0; r < t->nrows; r++) {
        if (row_matches(t, r, &cond)) { removed++; continue; }
        if (w != r) memcpy(t->data[w], t->data[r], sizeof t->data[r]);
        w++;
    }
    t->nrows = w;
    save_table(t);
    printf(GREEN "%d row(s) deleted." RESET "\n", removed);
}

static void do_drop(Tokens tok, int n) {
    if (n != 3 || !ieq(tok[1], "TABLE")) { err("usage: DROP TABLE name"); return; }
    Table *t = find_table(tok[2]);
    if (!t) { err("no such table"); return; }

    char fn[VAL_LEN + 8];
    snprintf(fn, sizeof fn, "%s.tbl", t->name);
    remove(fn);

    int i = (int)(t - tables);
    for (; i < ntables - 1; i++) tables[i] = tables[i + 1];
    ntables--;
    save_index();
    ok("Table dropped.");
}

static void do_show(void) {
    if (!ntables) { printf(YELLOW "(no tables)" RESET "\n"); return; }
    for (int i = 0; i < ntables; i++) {
        printf(CYAN "%s" RESET " (", tables[i].name);
        for (int c = 0; c < tables[i].ncols; c++)
            printf("%s%s", tables[i].cols[c], c < tables[i].ncols - 1 ? ", " : "");
        printf(") - %d row(s)\n", tables[i].nrows);
    }
}

static void do_help(void) {
    printf(YELLOW
        "Commands:\n" RESET
        "  CREATE TABLE t (col1, col2, ...)\n"
        "  INSERT INTO t VALUES (v1, v2, ...)\n"
        "  SELECT * FROM t [WHERE col op val] [ORDER BY col [ASC|DESC]]\n"
        "  SELECT col1, col2 FROM t ...\n"
        "  SELECT COUNT(*) | SUM(col) | AVG(col) | MIN(col) | MAX(col) FROM t [WHERE ...]\n"
        "  WHERE c1 op v1 AND c2 op v2 OR c3 op v3   (AND binds tighter than OR)\n"
        "  UPDATE t SET col = val [, col = val] [WHERE col op val]\n"
        "  DELETE FROM t [WHERE col op val]\n"
        "  DROP TABLE t | SHOW TABLES | HELP | EXIT\n"
        "  operators: = != < > <= >=     (use 'quotes' for text with spaces)\n");
}

/* ---------- main loop ---------- */
int main(void) {
#ifdef _WIN32
    system("");                 /* enables ANSI colours on Windows 10+ consoles */
#endif
    char line[LINE_LEN];
    Tokens tok;

    load_all();
    printf(CYAN "Mini SQL Database Engine" RESET " - type HELP for commands, EXIT to quit.\n");
    if (ntables) printf(YELLOW "Loaded %d table(s) from disk." RESET "\n", ntables);

    for (;;) {
        printf(GREEN "sql> " RESET);
        fflush(stdout);
        if (!fgets(line, sizeof line, stdin)) break;

        int n = tokenize(line, tok);
        if (n < 0) { err("bad input (unclosed quote or too many tokens)"); continue; }
        if (n == 0) continue;

        if      (ieq(tok[0], "CREATE")) do_create(tok, n);
        else if (ieq(tok[0], "INSERT")) do_insert(tok, n);
        else if (ieq(tok[0], "SELECT")) do_select(tok, n);
        else if (ieq(tok[0], "UPDATE")) do_update(tok, n);
        else if (ieq(tok[0], "DELETE")) do_delete(tok, n);
        else if (ieq(tok[0], "DROP"))   do_drop(tok, n);
        else if (ieq(tok[0], "SHOW"))   do_show();
        else if (ieq(tok[0], "HELP"))   do_help();
        else if (ieq(tok[0], "EXIT") || ieq(tok[0], "QUIT")) break;
        else err("unknown command (type HELP)");
    }
    printf(CYAN "Bye!" RESET "\n");
    return 0;
}
