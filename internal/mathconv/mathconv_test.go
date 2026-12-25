package mathconv

import "testing"

// The cases are taken from real notes, or from the shared fixtures.
func TestConvert(t *testing.T) {
	tests := []struct {
		name, in string
		want     string // "" when the body must not change
		math     bool
	}{
		{name: "greek", in: `$\alpha$`, want: `\(\alpha\)`, math: true},
		{
			name: "several on a line",
			in:   `- Posterior $p(\theta|x)$ for a parameter $\theta$ given data $x$.`,
			want: `- Posterior \(p(\theta|x)\) for a parameter \(\theta\) given data \(x\).`,
			math: true,
		},
		{name: "starts with a digit", in: `$95\%$ CI, $10/14 = 0.714$ and $3$.`, want: `\(95\%\) CI, \(10/14 = 0.714\) and \(3\).`, math: true},
		{name: "starts with an operator", in: `Want $< 1.01$, not $> 30$`, want: `Want \(< 1.01\), not \(> 30\)`, math: true},
		{name: "table cell", in: `| $\gamma_j = 1$ | $R^2$ |`, want: `| \(\gamma_j = 1\) | \(R^2\) |`, math: true},
		{
			name: "pipe in a table cell",
			in:   `| $p(x|\theta)$ | \(\sum|y_t| \|a\|\) |`,
			want: `| \(p(x\vert \theta)\) | \(\sum\vert y_t\vert  \|a\|\) |`,
			math: true,
		},
		{
			name: "bare superscript is left alone",
			in:   `2. Propose $\theta^$ from $J(\theta^|\theta^{(t)})$`,
			want: `2. Propose $\theta^$ from \(J(\theta^|\theta^{(t)})\)`,
			math: true,
		},

		{name: "range of returns", in: `A return of $1.50 to $7 per dollar.`},
		{name: "per QALY", in: `A ceiling of $50,000/QALY.`},
		{name: "range in brackets", in: `Hardware at ($50-150) or ($30-100), ~$2 or Int$) here.`},
		{name: "range with a hyphen", in: `Programmes return $1.50-$7 per $1 invested`},
		{name: "fee formula", in: `- Trading fee: max($45 × 0.3%, $0.10) = $0.10`},
		{name: "price per unit", in: `$0.02/MAU, Account Linking $0.01/MAU`},
		{name: "two prices", in: `**Price**: $239-$274 vs $789-$949`},
		{name: "number and words", in: `$5 and 10$`},
		{name: "digit start with TeX", in: `$5 \times 10$`, want: `\(5 \times 10\)`, math: true},
		{name: "escaped dollar", in: `\$x$ and \$y`},
		{name: "not over two lines", in: "$x\ny$"},

		{name: "display", in: "$$\n\\beta_j \\sim N(0, \\tau^2) $x$\n$$\n", math: true},
		{name: "display on a line", in: `$$\gamma_j \sim \text{Bernoulli}(\pi)$$`, math: true},
		{name: "backslash parentheses", in: `If \(\rho = 0\), with $x$ inside: \(\text{$x$}\)`, want: `If \(\rho = 0\), with \(x\) inside: \(\text{$x$}\)`, math: true},
		{name: "backslash brackets", in: "\\[\nz_j = $y$\n\\]\n", math: true},

		{name: "code span", in: "Use `df$y ~ df$x` and ``a ` $b$``."},
		{name: "code span over lines", in: "`a\n$b$`"},
		{name: "math in code only", in: "`\\(x\\)` and `$$`"},
		{name: "stray backtick", in: "a ` b\n\n$x$ `", want: "a ` b\n\n\\(x\\) `", math: true},
		{name: "backtick in another list item", in: "- a ` b\n- $x$ `", want: "- a ` b\n- \\(x\\) `", math: true},
		{name: "backtick fence", in: "```r\nfit$coef$x\n```\n"},
		{name: "tilde fence", in: "~~~\n$x$\n```\n$y$\n~~~\n"},
		{name: "long fence", in: "````\n```\n$x$\n````\n"},
		{name: "fence in a list", in: "- item\n\n      ```bash\n      echo $a$\n      ```\n"},
		{name: "fence after a list marker", in: "1. ```\n   $x$\n   ```\n"},
		{name: "fence in a quote", in: "> ```\n> $x$\n> ```\n"},
		{name: "unclosed fence", in: "```\n$x$\n"},
		{name: "after a fence", in: "```\n$x$\n```\n$y$\n", want: "```\n$x$\n```\n\\(y\\)\n", math: true},
		{name: "quote ends its fence", in: "> ```\n> $x$\n\n$y$\n", want: "> ```\n> $x$\n\n\\(y\\)\n", math: true},
		{name: "triple backticks in a line", in: "``` $x$ ``` $y$", want: "``` $x$ ``` \\(y\\)", math: true},
		{name: "CRLF", in: "```\r\n$x$\r\n```\r\n$y$\r\n", want: "```\r\n$x$\r\n```\r\n\\(y\\)\r\n", math: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			want := tt.want
			if want == "" {
				want = tt.in
			}
			out, math := Convert(tt.in)
			if out != want || math != tt.math {
				t.Errorf("Convert(%q) = %q, %v; want %q, %v", tt.in, out, math, want, tt.math)
			}
		})
	}
}
