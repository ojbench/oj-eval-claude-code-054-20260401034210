#include <iostream>
#include <vector>
#include <string>
#include <algorithm>
using namespace std;

class Term {
public:
    int a, b, c, d;

    Term(int _a = 0, int _b = 0, int _c = 0, int _d = 0)
        : a(_a), b(_b), c(_c), d(_d) {}

    bool operator==(const Term& other) const {
        return b == other.b && c == other.c && d == other.d;
    }

    bool operator<(const Term& other) const {
        if (b != other.b) return b > other.b;
        if (c != other.c) return c > other.c;
        return d > other.d;
    }
};

class Poly {
public:
    vector<Term> terms;

    Poly() {}
    Poly(const vector<Term>& _terms) : terms(_terms) {}
    Poly(const Term& t) { terms.push_back(t); }

    void simplify() {
        if (terms.empty()) return;

        sort(terms.begin(), terms.end());

        vector<Term> merged;
        for (const auto& term : terms) {
            if (!merged.empty() && merged.back() == term) {
                merged.back().a += term.a;
            } else {
                merged.push_back(term);
            }
        }

        terms.clear();
        for (const auto& t : merged) {
            if (t.a != 0) {
                terms.push_back(t);
            }
        }
    }

    Poly operator+(const Poly& other) const {
        vector<Term> result = terms;
        result.insert(result.end(), other.terms.begin(), other.terms.end());
        Poly p(result);
        p.simplify();
        return p;
    }

    Poly operator-(const Poly& other) const {
        vector<Term> result = terms;
        for (const auto& t : other.terms) {
            result.push_back(Term(-t.a, t.b, t.c, t.d));
        }
        Poly p(result);
        p.simplify();
        return p;
    }

    Poly operator*(const Poly& other) const {
        vector<Term> result;
        for (const auto& t1 : terms) {
            for (const auto& t2 : other.terms) {
                result.push_back(Term(t1.a * t2.a, t1.b + t2.b, t1.c + t2.c, t1.d + t2.d));
            }
        }
        Poly p(result);
        p.simplify();
        return p;
    }

    Poly derivate() const {
        vector<Term> result;
        for (const auto& t : terms) {
            if (t.b > 0) {
                result.push_back(Term(t.a * t.b, t.b - 1, t.c, t.d));
            }
            if (t.c > 0) {
                result.push_back(Term(t.a * t.c, t.b, t.c - 1, t.d + 1));
            }
            if (t.d > 0) {
                result.push_back(Term(-t.a * t.d, t.b, t.c + 1, t.d - 1));
            }
        }
        Poly p(result);
        p.simplify();
        return p;
    }
};

class Frac {
public:
    Poly p, q;

    Frac() {
        q = Poly(Term(1, 0, 0, 0));
    }

    Frac(int val) {
        p = Poly(Term(val, 0, 0, 0));
        q = Poly(Term(1, 0, 0, 0));
    }

    Frac(const Term& t) {
        p = Poly(t);
        q = Poly(Term(1, 0, 0, 0));
    }

    Frac(const Poly& _p, const Poly& _q) : p(_p), q(_q) {}

    Frac operator+(const Frac& other) const {
        Poly new_p = p * other.q + other.p * q;
        Poly new_q = q * other.q;
        return Frac(new_p, new_q);
    }

    Frac operator-(const Frac& other) const {
        Poly new_p = p * other.q - other.p * q;
        Poly new_q = q * other.q;
        return Frac(new_p, new_q);
    }

    Frac operator*(const Frac& other) const {
        Poly new_p = p * other.p;
        Poly new_q = q * other.q;
        return Frac(new_p, new_q);
    }

    Frac operator/(const Frac& other) const {
        Poly new_p = p * other.q;
        Poly new_q = q * other.p;
        return Frac(new_p, new_q);
    }

    Frac derivate() const {
        Poly p_prime = p.derivate();
        Poly q_prime = q.derivate();
        Poly new_p = p_prime * q - q_prime * p;
        Poly new_q = q * q;
        return Frac(new_p, new_q);
    }

    string formatTerm(const Term& t) const {
        string result = "";

        if (t.b == 0 && t.c == 0 && t.d == 0) {
            result = to_string(abs(t.a));
        } else {
            if (abs(t.a) != 1) {
                result = to_string(abs(t.a));
            }
        }

        if (t.b > 0) {
            result += "x";
            if (t.b > 1) {
                result += "^" + to_string(t.b);
            }
        }

        if (t.c > 0) {
            result += "sin";
            if (t.c > 1) {
                result += "^" + to_string(t.c);
            }
            result += "x";
        }

        if (t.d > 0) {
            result += "cos";
            if (t.d > 1) {
                result += "^" + to_string(t.d);
            }
            result += "x";
        }

        return result;
    }

    string formatPoly(const Poly& poly) const {
        if (poly.terms.empty()) {
            return "0";
        }

        string result = "";
        for (size_t i = 0; i < poly.terms.size(); i++) {
            string term_str = formatTerm(poly.terms[i]);
            if (i == 0) {
                if (poly.terms[i].a < 0) {
                    result += "-" + term_str;
                } else {
                    result += term_str;
                }
            } else {
                if (poly.terms[i].a < 0) {
                    result += "-" + term_str;
                } else {
                    result += "+" + term_str;
                }
            }
        }

        return result;
    }

    void output() const {
        string p_str = formatPoly(p);
        string q_str = formatPoly(q);

        if (p_str == "0") {
            cout << "0" << endl;
            return;
        }

        if (q_str == "1") {
            cout << p_str << endl;
            return;
        }

        bool need_p_bracket = p.terms.size() > 1;
        bool need_q_bracket = q.terms.size() > 1;

        if (need_p_bracket) {
            p_str = "(" + p_str + ")";
        }
        if (need_q_bracket) {
            q_str = "(" + q_str + ")";
        }

        cout << p_str << "/" << q_str << endl;
    }
};

int get_number(const string& s, int l, int r) {
    if (l >= r) return 1;

    bool neg = false;
    if (s[l] == '-') {
        neg = true;
        l++;
    } else if (s[l] == '+') {
        l++;
    }

    if (l >= r) return neg ? -1 : 1;

    string num_str = "";
    while (l < r && isdigit(s[l])) {
        num_str += s[l];
        l++;
    }

    if (num_str.empty()) return neg ? -1 : 1;

    int result = stoi(num_str);
    return neg ? -result : result;
}

Term get_term(const string& s, int l, int r) {
    int a = 0, b = 0, c = 0, d = 0;
    int i = l;

    int coef_end = i;
    while (coef_end < r) {
        char ch = s[coef_end];
        if (ch == 'x' || ch == 's' || ch == 'c') {
            break;
        }
        coef_end++;
    }

    a = get_number(s, i, coef_end);
    i = coef_end;

    while (i < r) {
        if (s[i] == 'x') {
            if (i + 1 < r && s[i + 1] == '^') {
                int exp_start = i + 2;
                int exp_end = exp_start;
                while (exp_end < r && isdigit(s[exp_end])) {
                    exp_end++;
                }
                b = stoi(s.substr(exp_start, exp_end - exp_start));
                i = exp_end;
            } else {
                b = 1;
                i++;
            }
        } else if (i + 3 <= r && s.substr(i, 3) == "sin") {
            i += 3;
            if (i < r && s[i] == '^') {
                int exp_start = i + 1;
                int exp_end = exp_start;
                while (exp_end < r && isdigit(s[exp_end])) {
                    exp_end++;
                }
                c = stoi(s.substr(exp_start, exp_end - exp_start));
                i = exp_end;
            } else {
                c = 1;
            }
            if (i < r && s[i] == 'x') {
                i++;
            }
        } else if (i + 3 <= r && s.substr(i, 3) == "cos") {
            i += 3;
            if (i < r && s[i] == '^') {
                int exp_start = i + 1;
                int exp_end = exp_start;
                while (exp_end < r && isdigit(s[exp_end])) {
                    exp_end++;
                }
                d = stoi(s.substr(exp_start, exp_end - exp_start));
                i = exp_end;
            } else {
                d = 1;
            }
            if (i < r && s[i] == 'x') {
                i++;
            }
        } else {
            i++;
        }
    }

    return Term(a, b, c, d);
}

Frac dfs(const string& s, int l, int r) {
    int depth = 0;
    for (int i = r - 1; i >= l; i--) {
        if (s[i] == ')') {
            depth++;
        } else if (s[i] == '(') {
            depth--;
        } else if (depth == 0 && (s[i] == '+' || s[i] == '-')) {
            if (i > l) {
                Frac left = dfs(s, l, i);
                Frac right = dfs(s, i + 1, r);
                if (s[i] == '+') {
                    return left + right;
                } else {
                    return left - right;
                }
            }
        }
    }

    depth = 0;
    for (int i = r - 1; i >= l; i--) {
        if (s[i] == ')') {
            depth++;
        } else if (s[i] == '(') {
            depth--;
        } else if (depth == 0 && (s[i] == '*' || s[i] == '/')) {
            Frac left = dfs(s, l, i);
            Frac right = dfs(s, i + 1, r);
            if (s[i] == '*') {
                return left * right;
            } else {
                return left / right;
            }
        }
    }

    if (s[l] == '(') {
        return dfs(s, l + 1, r - 1);
    }

    Term term = get_term(s, l, r);
    return Frac(term);
}

void solve(const string& s) {
    int n = s.length();
    Frac f = dfs(s, 0, n);
    Frac f_prime = f.derivate();

    f.output();
    f_prime.output();
}

int main() {
    string expr;
    getline(cin, expr);
    solve(expr);
    return 0;
}
