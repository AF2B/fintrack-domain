package flow_test

import (
	"encoding/json"
	"testing"

	"github.com/stretchr/testify/require"

	"github.com/AF2B/fintrack-domain/flow"
)

func TestEveryDirectionRoundTrips(t *testing.T) {
	for _, direction := range []flow.Direction{flow.Income, flow.Expense} {
		byCode, err := flow.Parse(direction.String())
		require.NoError(t, err)
		require.Equal(t, direction, byCode)

		byLabel, err := flow.ParseLabel(direction.Label())
		require.NoError(t, err)
		require.Equal(t, direction, byLabel)

		encoded, err := json.Marshal(direction)
		require.NoError(t, err)
		var decoded flow.Direction
		require.NoError(t, json.Unmarshal(encoded, &decoded))
		require.Equal(t, direction, decoded)
	}
}

func TestInvalidDirections(t *testing.T) {
	_, err := flow.Parse("Entrada")
	require.ErrorIs(t, err, flow.ErrUnknownDirection)
	_, err = flow.ParseLabel("entrada")
	require.ErrorIs(t, err, flow.ErrUnknownDirection)
	_, err = json.Marshal(flow.Direction(0))
	require.ErrorIs(t, err, flow.ErrUnknownDirection)

	var direction flow.Direction
	require.Error(t, json.Unmarshal([]byte(`"x"`), &direction))
	require.Equal(t, "invalid", direction.String())
	require.Equal(t, "invalid", direction.Label())
}
