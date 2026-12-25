package category_test

import (
	"encoding/json"
	"strings"
	"testing"

	"github.com/google/uuid"
	"github.com/stretchr/testify/require"

	"github.com/AF2B/fintrack-domain/category"
)

func TestEveryBuiltinRoundTrips(t *testing.T) {
	builtins := category.Builtins()
	labels := make(map[string]bool, len(builtins))

	for _, info := range builtins {
		require.False(t, labels[strings.ToLower(info.Label)], "%s is there twice", info.Label)
		labels[strings.ToLower(info.Label)] = true
		require.NotEmpty(t, info.Icon)
		parsed, err := category.Parse(info.ID.String())
		require.NoError(t, err)
		require.Equal(t, info.ID, parsed)
		require.NotEmpty(t, info.Label)
		_, isCustom := parsed.CustomID()
		require.False(t, isCustom)
	}
}

// What is already stored, in databases and backups, must keep its meaning.
func TestStoredIdentifiersStay(t *testing.T) {
	for _, stored := range []string{
		"moradia", "alimentacao", "transporte", "saude", "educacao", "lazer", "assinatura", "outro",
	} {
		_, err := category.Parse(stored)
		require.NoError(t, err, stored)
	}
}

func TestIncomeCategories(t *testing.T) {
	var income []string
	for _, info := range category.Builtins() {
		if info.Income {
			income = append(income, info.Label)
		}
	}
	require.Equal(t, []string{"Salário", "Renda extra"}, income)
}

func TestBuiltinsCannotBeChanged(t *testing.T) {
	category.Builtins()[0].Label = "changed"
	require.Equal(t, "Moradia", category.Builtins()[0].Label)
}

func TestCustomRoundTrips(t *testing.T) {
	key := uuid.MustParse("01a2a7c3-347e-7a42-9fc8-8a14e124e088")
	want := category.Custom(key)

	encoded, err := json.Marshal(want)
	require.NoError(t, err)
	var got category.ID
	require.NoError(t, json.Unmarshal(encoded, &got))
	require.Equal(t, want, got)

	gotKey, isCustom := got.CustomID()
	require.True(t, isCustom)
	require.Equal(t, key, gotKey)
}

func TestParseRefuses(t *testing.T) {
	for _, text := range []string{"", "Moradia", "custom-", "custom-1"} {
		_, err := category.Parse(text)
		require.ErrorIs(t, err, category.ErrUnknownCategory, text)
	}
	_, err := json.Marshal(category.ID{})
	require.ErrorIs(t, err, category.ErrUnknownCategory)
}
