// Package category identifies what an entry is about: one of the built-in
// categories, or one created by a person.
package category

import (
	"errors"
	"fmt"
	"slices"
	"strings"

	"github.com/google/uuid"
)

const customPrefix = "custom-"

// ErrUnknownCategory reports a text that identifies no category.
var ErrUnknownCategory = errors.New("unknown category")

// Other is the built-in category of what fits nowhere else.
var Other = ID{value: "outro"}

// builtins is the single source of the built-in categories, in display order:
// what a person spends, then what a person receives, then the rest.
var builtins = [...]Info{
	{ID: ID{value: "moradia"}, Label: "Moradia", Icon: "🏠"},
	{ID: ID{value: "contas"}, Label: "Contas de casa", Icon: "💡"},
	{ID: ID{value: "mercado"}, Label: "Mercado", Icon: "🛒"},
	{ID: ID{value: "alimentacao"}, Label: "Alimentação", Icon: "🍽️"},
	{ID: ID{value: "transporte"}, Label: "Transporte", Icon: "🚗"},
	{ID: ID{value: "saude"}, Label: "Saúde", Icon: "🏥"},
	{ID: ID{value: "educacao"}, Label: "Educação", Icon: "📚"},
	{ID: ID{value: "filhos"}, Label: "Filhos", Icon: "🧸"},
	{ID: ID{value: "pets"}, Label: "Pets", Icon: "🐾"},
	{ID: ID{value: "vestuario"}, Label: "Vestuário", Icon: "👕"},
	{ID: ID{value: "beleza"}, Label: "Beleza", Icon: "💇"},
	{ID: ID{value: "lazer"}, Label: "Lazer", Icon: "🎮"},
	{ID: ID{value: "assinatura"}, Label: "Assinatura", Icon: "📱"},
	{ID: ID{value: "viagem"}, Label: "Viagem", Icon: "✈️"},
	{ID: ID{value: "presentes"}, Label: "Presentes", Icon: "🎁"},
	{ID: ID{value: "impostos"}, Label: "Impostos", Icon: "🧾"},
	{ID: ID{value: "seguros"}, Label: "Seguros", Icon: "🛡️"},
	{ID: ID{value: "dividas"}, Label: "Dívidas", Icon: "💳"},
	{ID: ID{value: "investimentos"}, Label: "Investimentos", Icon: "📈"},
	{ID: ID{value: "salario"}, Label: "Salário", Icon: "💰", Income: true},
	{ID: ID{value: "renda-extra"}, Label: "Renda extra", Icon: "💼", Income: true},
	{ID: Other, Label: "Outro", Icon: "📦"},
}

// ID identifies a category. The zero value is invalid.
type ID struct {
	value string
}

// Info is a category as a person sees it.
type Info struct {
	ID    ID     `json:"id"`
	Label string `json:"label"`
	Icon  string `json:"icon"`
	// Income tells that the category only makes sense for money that comes in.
	Income bool `json:"income,omitempty"`
}

// Builtins returns every built-in category, in display order.
func Builtins() []Info {
	return slices.Clone(builtins[:])
}

// Parse reads the identifier of a built-in or custom category.
func Parse(text string) (ID, error) {
	for index := range builtins {
		if builtins[index].ID.value == text {
			return builtins[index].ID, nil
		}
	}
	if raw, isCustom := strings.CutPrefix(text, customPrefix); isCustom {
		if id, err := uuid.Parse(raw); err == nil {
			return Custom(id), nil
		}
	}
	return ID{}, fmt.Errorf("%w: %.60q", ErrUnknownCategory, text)
}

// Custom returns the identifier of a category created by a person.
func Custom(id uuid.UUID) ID {
	return ID{value: customPrefix + id.String()}
}

// CustomID returns the key of a custom category; false means it is built in.
func (i ID) CustomID() (uuid.UUID, bool) {
	raw, isCustom := strings.CutPrefix(i.value, customPrefix)
	if !isCustom {
		return uuid.Nil, false
	}
	id, err := uuid.Parse(raw)
	return id, err == nil
}

// String returns the stored identifier.
func (i ID) String() string { return i.value }

// MarshalText writes the stored identifier.
func (i ID) MarshalText() ([]byte, error) {
	if i.value == "" {
		return nil, ErrUnknownCategory
	}
	return []byte(i.value), nil
}

// UnmarshalText reads the stored identifier.
func (i *ID) UnmarshalText(text []byte) error {
	parsed, err := Parse(string(text))
	if err != nil {
		return err
	}
	*i = parsed
	return nil
}
