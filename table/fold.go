package table

import (
	"strings"
	"unicode"

	"golang.org/x/text/unicode/norm"
)

// Fold reduces a name to what matters to compare it: "Valor (R$)", "valor" and
// "VALOR:" are all "valor", and "Descrição" is "descricao".
func Fold(name string) string {
	var folded strings.Builder
	folded.Grow(len(name))
	depth := 0
	for _, letter := range norm.NFD.String(name) {
		switch {
		case letter == '(':
			depth++
		case letter == ')' && depth > 0:
			depth--
		case depth > 0 || unicode.Is(unicode.Mn, letter):
		case unicode.IsLetter(letter) || unicode.IsDigit(letter):
			folded.WriteRune(unicode.ToLower(letter))
		default:
			folded.WriteByte(' ')
		}
	}
	return strings.Join(strings.Fields(folded.String()), " ")
}
