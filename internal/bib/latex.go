package bib

import (
	"html"
	"regexp"
	"strings"
	"unicode"
	"unicode/utf8"
)

// accents maps the name of a LaTeX accent command to its combining mark.
var accents = map[string]rune{
	"'": 0x301, "`": 0x300, "^": 0x302, `"`: 0x308, "~": 0x303, "=": 0x304, ".": 0x307,
	"c": 0x327, "v": 0x30C, "u": 0x306, "H": 0x30B, "k": 0x328, "r": 0x30A,
}

var symbols = map[string]string{
	"ss": "ß", "o": "ø", "O": "Ø", "aa": "å", "AA": "Å", "l": "ł", "L": "Ł",
	"ae": "æ", "AE": "Æ", "oe": "œ", "OE": "Œ", "i": "ı", "j": "ȷ",
	"dj": "đ", "DJ": "Đ", "dh": "ð", "DH": "Ð", "th": "þ", "TH": "Þ", "ng": "ŋ",
	"textquoteleft": "‘", "textquoteright": "’",
	"textquotedblleft": "“", "textquotedblright": "”",
	"textendash": "–", "textemdash": "—",
	"textregistered": "®", "texttrademark": "™", "textasciigrave": "`",
}

var superscripts = strings.NewReplacer("0", "⁰", "1", "¹", "2", "²", "3", "³", "4", "⁴",
	"5", "⁵", "6", "⁶", "7", "⁷", "8", "⁸", "9", "⁹", "+", "⁺", "-", "⁻")

// entity matches a complete HTML character reference.
var entity = regexp.MustCompile(`&(#[0-9]+|#[xX][0-9a-fA-F]+|[A-Za-z][A-Za-z0-9]*);`)

func unentity(s string) string {
	return entity.ReplaceAllStringFunc(s, func(m string) string {
		d := html.UnescapeString(m)
		// An unknown name may still be decoded by a prefix that needs no ";".
		if strings.HasSuffix(d, ";") && m != "&semi;" {
			return m
		}
		return d
	})
}

var urlEscapes = strings.NewReplacer(`\&`, "&", `\%`, "%", `\_`, "_", `\$`, "$", `\#`, "#")

// decode turns the LaTeX of a text field into plain text, in NFC as far as
// compose reaches.
func decode(s string) string {
	return strings.Join(strings.Fields(compose(delatex(unentity(s)))), " ")
}

func delatex(s string) string {
	var b strings.Builder
	for i := 0; i < len(s); {
		switch {
		case s[i] == '\\':
			i = command(&b, s, i+1)
		case s[i] == '{' || s[i] == '}':
			i++
		case s[i] == '~':
			b.WriteByte(' ')
			i++
		case strings.HasPrefix(s[i:], "---"):
			b.WriteString("—")
			i += 3
		case strings.HasPrefix(s[i:], "--"):
			b.WriteString("–")
			i += 2
		case strings.HasPrefix(s[i:], "``"):
			b.WriteString("“")
			i += 2
		case strings.HasPrefix(s[i:], "''"):
			b.WriteString("”")
			i += 2
		default:
			b.WriteByte(s[i])
			i++
		}
	}
	return b.String()
}

func isLetter(c byte) bool { return c >= 'a' && c <= 'z' || c >= 'A' && c <= 'Z' }

func skipSpace(s string, i int) int {
	return len(s) - len(strings.TrimLeftFunc(s[i:], unicode.IsSpace))
}

// command decodes the command whose name starts at s[i], after the backslash,
// and returns the position after it.
func command(b *strings.Builder, s string, i int) int {
	if i >= len(s) {
		return i
	}
	if !isLetter(s[i]) {
		_, n := utf8.DecodeRuneInString(s[i:])
		name := s[i : i+n]
		if mark, ok := accents[name]; ok {
			return accent(b, s, i+n, mark)
		}
		if strings.Contains("&%_$#", name) {
			b.WriteString(name)
		}
		return i + n
	}
	j := i
	for j < len(s) && isLetter(s[j]) {
		j++
	}
	name := s[i:j]
	j = skipSpace(s, j)
	if mark, ok := accents[name]; ok {
		return accent(b, s, j, mark)
	}
	if len(name) == 2 { // an accent written together with its letter: \cs
		if mark, ok := accents[name[:1]]; ok {
			if c, ok := composed[[2]rune{rune(name[1]), mark}]; ok {
				b.WriteRune(c)
				return j
			}
		}
	}
	if name == "textsuperscript" {
		arg, k := argument(s, j)
		b.WriteString(superscripts.Replace(arg))
		return k
	}
	b.WriteString(symbols[name])
	return j
}

// argument decodes the command argument at s[i], which is a braced group, a
// command or a single character, and returns the position after it.
func argument(s string, i int) (string, int) {
	i = skipSpace(s, i)
	if i >= len(s) || s[i] == '}' {
		return "", i
	}
	switch s[i] {
	case '{':
		end := closing(s, i)
		return delatex(s[i+1 : end]), min(end+1, len(s))
	case '\\':
		var a strings.Builder
		i = command(&a, s, i+1)
		return a.String(), i
	default:
		_, n := utf8.DecodeRuneInString(s[i:])
		return s[i : i+n], i + n
	}
}

// accent puts mark on the first letter of the argument at s[i].
func accent(b *strings.Builder, s string, i int, mark rune) int {
	arg, i := argument(s, i)
	arg = strings.TrimSpace(arg)
	if arg == "" {
		return i
	}
	r, n := utf8.DecodeRuneInString(arg)
	switch r {
	case 'ı':
		r = 'i'
	case 'ȷ':
		r = 'j'
	}
	b.WriteRune(r)
	b.WriteRune(mark)
	b.WriteString(arg[n:])
	return i
}

// closing returns the position of the brace that closes the one at s[open], or
// len(s).
func closing(s string, open int) int {
	depth := 0
	for i := open; i < len(s); i++ {
		switch s[i] {
		case '{':
			depth++
		case '}':
			if depth--; depth == 0 {
				return i
			}
		}
	}
	return len(s)
}
