package category_test

import (
	"encoding/json"
	"testing"

	"github.com/google/uuid"
	"github.com/stretchr/testify/require"

	"github.com/AF2B/fintrack-domain/category"
)

func TestEveryBuiltinRoundTrips(t *testing.T) {
	builtins := category.Builtins()
	require.Len(t, builtins, 8)

	for _, info := range builtins {
		parsed, err := category.Parse(info.ID.String())
		require.NoError(t, err)
		require.Equal(t, info.ID, parsed)
		require.NotEmpty(t, info.Label)
		_, isCustom := parsed.CustomID()
		require.False(t, isCustom)
	}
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
