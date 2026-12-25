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
			in:   "|a|b|\n|-|-|\n" + `| $p(x|\theta)$ | \(\sum|y_t| \|a\|\) |`,
			want: "|a|b|\n|-|-|\n" + `| \(p(x\vert \theta)\) | \(\sum\vert y_t\vert  \|a\|\) |`,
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

		// Fences: a closer has no list marker and little indentation.
		{name: "list marker does not close", in: "```\n- ```\n$x$\n```\n\n$y$\n", want: "```\n- ```\n$x$\n```\n\n\\(y\\)\n", math: true},
		{name: "indented line does not close", in: "```\n    ```\n$x$\n```\n\n$y$\n", want: "```\n    ```\n$x$\n```\n\n\\(y\\)\n", math: true},
		{name: "deeper quote does not close", in: "```\n> ```\n$x$\n```\n$y$\n", want: "```\n> ```\n$x$\n```\n\\(y\\)\n", math: true},
		{name: "indented too far in an item", in: "- ```\n  a\n      ```\n  $x$\n  ```\n\n$y$\n", want: "- ```\n  a\n      ```\n  $x$\n  ```\n\n\\(y\\)\n", math: true},
		{name: "closer at the item indent", in: "-   ```\n    $x$\n       ```\n$y$\n", want: "-   ```\n    $x$\n       ```\n\\(y\\)\n", math: true},
		{name: "fence deep in a list", in: "10. a\n\n    ```\n    $x$\n    ```\n$y$\n", want: "10. a\n\n    ```\n    $x$\n    ```\n\\(y\\)\n", math: true},

		// Display math goes on over a "|" or a number other than 1.
		{name: "display with a pipe line", in: "$$\n|x| \\le 1\n$$\n", math: true},
		{name: "display with a numbered line", in: "$$\n2. x\n$$\n", math: true},
		{name: "brackets with a pipe line", in: "\\[\n|x|\n\\]\n", math: true},
		{name: "brackets with a numbered line", in: "\\[\n2) x\n\\]\n", math: true},
		{name: "a list ends display", in: "$$\n1. x\n$$\n"},
		{name: "a bullet ends display", in: "$$\n- x\n$$\n"},
		{name: "a quote ends display", in: "$$\n> $x$\n$$\n", want: "$$\n> \\(x\\)\n$$\n", math: true},
		{name: "a lazy line does not", in: "> $$\n$x$\n> $$\n", math: true},
		{name: "a blank line ends display", in: "$$\n\nx\n$$\n"},

		// Tables without a leading pipe.
		{name: "bare table", in: "a | b\n--|--\n$p(x|y)$ | 2\n", want: "a | b\n--|--\n\\(p(x\\vert y)\\) | 2\n", math: true},
		{
			name: "rows until a blank line",
			in:   "text\na | b\n:--|--:\n1 | 2\nstill $q|r$\n\n$s|t$\n",
			want: "text\na | b\n:--|--:\n1 | 2\nstill \\(q\\vert r\\)\n\n\\(s|t\\)\n",
			math: true,
		},
		{name: "short header", in: "- z\n|---|---|\n| $a|b$ | 1 |\n", want: "- z\n|---|---|\n| \\(a\\vert b\\) | 1 |\n", math: true},
		{name: "lazy header in a quote", in: "> text\n$p|q$ | 2\n> --|--\n", want: "> text\n\\(p\\vert q\\) | 2\n> --|--\n", math: true},
		{name: "a list ends a table", in: "a | b\n--|--\n- $p|q$\n", want: "a | b\n--|--\n- \\(p|q\\)\n", math: true},
		{name: "math in the header", in: "$p|q$ | b\n--|--\n", want: "\\(p\\vert q\\) | b\n--|--\n", math: true},
		{name: "table in a quote", in: "> a | b\n> --|--\n> $p|q$ | 2\n", want: "> a | b\n> --|--\n> \\(p\\vert q\\) | 2\n", math: true},
		{name: "cell counts differ", in: "a | b | c\n--|--\n$p|q$ | 2\n", want: "a | b | c\n--|--\n\\(p|q\\) | 2\n", math: true},

		// Inputs that would stop the site build.
		{name: "bare subscript after a backslash pair", in: `$a\\_$`},
		{name: "escaped underscore", in: `$a\_$`, want: `\(a\_\)`, math: true},
		{name: "pipe in text in a table", in: "| a |\n|---|\n| $\\text{a|b}$ |\n"},
		{name: "pipe in columns in a table", in: "| a |\n|---|\n| $\\begin{array}{c|c}1&2\\end{array}$ |\n"},
		{name: "such a span in parentheses", in: "| a |\n|---|\n| \\(\\text{a|b}\\) |\n"},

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
