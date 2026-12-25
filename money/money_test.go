package money_test

import (
	"math"
	"testing"

	"github.com/stretchr/testify/require"

	"github.com/AF2B/fintrack-domain/money"
)

func TestSplitGivesTheDifferenceToTheLastPart(t *testing.T) {
	tests := []struct {
		name  string
		total money.Cents
		parts int
		want  []money.Cents
	}{
		{"even", 30000, 3, []money.Cents{10000, 10000, 10000}},
		{"uneven", 10000, 3, []money.Cents{3333, 3333, 3334}},
		{"single", 1, 1, []money.Cents{1}},
	}
	for _, test := range tests {
		t.Run(test.name, func(t *testing.T) {
			split, err := test.total.Split(test.parts)

			require.NoError(t, err)
			require.Equal(t, test.want, split)
		})
	}
}

func TestSplitRefusesEmptyParts(t *testing.T) {
	for _, parts := range []int{-1, 0, 3} {
		_, err := money.Cents(2).Split(parts)
		require.ErrorIs(t, err, money.ErrInvalidSplit)
	}
}

func TestAddReportsOverflow(t *testing.T) {
	sum, err := money.Cents(150).Add(-50)
	require.NoError(t, err)
	require.Equal(t, money.Cents(100), sum)

	_, err = money.Cents(math.MaxInt64).Add(1)
	require.ErrorIs(t, err, money.ErrOverflow)
	_, err = money.Cents(math.MinInt64).Add(-1)
	require.ErrorIs(t, err, money.ErrOverflow)
}

func TestString(t *testing.T) {
	tests := []struct {
		amount money.Cents
		want   string
	}{
		{0, "R$ 0,00"},
		{5, "R$ 0,05"},
		{123456, "R$ 1.234,56"},
		{-100000000, "-R$ 1.000.000,00"},
		{math.MinInt64, "-R$ 92.233.720.368.547.758,08"},
	}
	for _, test := range tests {
		require.Equal(t, test.want, test.amount.String())
	}
}

func TestParseDecimal(t *testing.T) {
	tests := map[string]money.Cents{
		"1500.0":             150000,
		"33.333333333333336": 3333,
		"0.005":              1,
		"-0.005":             -1,
		"1.5e3":              150000,
		"0e999999999":        0,
		"1000000000":         money.MaxAmount,
	}
	for text, want := range tests {
		t.Run(text, func(t *testing.T) {
			amount, err := money.ParseDecimal(text)

			require.NoError(t, err)
			require.Equal(t, want, amount)
		})
	}
}

func TestParseDecimalRefuses(t *testing.T) {
	tests := map[string]error{
		"":              money.ErrInvalidDecimal,
		"abc":           money.ErrInvalidDecimal,
		"1,50":          money.ErrInvalidDecimal,
		"NaN":           money.ErrInvalidDecimal,
		"Inf":           money.ErrInvalidDecimal,
		"0x10":          money.ErrInvalidDecimal,
		"1/3":           money.ErrInvalidDecimal,
		"1000000000.01": money.ErrOverflow,
		"1e999999999":   money.ErrOverflow,
	}
	for text, want := range tests {
		t.Run(text, func(t *testing.T) {
			_, err := money.ParseDecimal(text)
			require.ErrorIs(t, err, want)
		})
	}
}

func TestShare(t *testing.T) {
	require.Equal(t, money.BasisPoints(3333), money.Share(1, 3))
	require.Equal(t, money.BasisPoints(6667), money.Share(2, 3))
	require.Equal(t, money.BasisPoints(11000), money.Share(550, 500))
	require.Equal(t, money.Whole, money.Share(math.MaxInt64, math.MaxInt64))
	require.Zero(t, money.Share(10, 0))
	require.Zero(t, money.Share(-10, 5))
}

func FuzzSplitKeepsTheTotal(f *testing.F) {
	f.Add(int64(10000), 3)
	f.Add(int64(1), 1)
	f.Fuzz(func(t *testing.T, total int64, parts int) {
		if parts > 1000 {
			t.Skip("larger than any installment plan")
		}
		split, err := money.Cents(total).Split(parts)
		if err != nil {
			return
		}
		var sum money.Cents
		for _, part := range split {
			require.Positive(t, part)
			sum += part
		}
		require.Equal(t, money.Cents(total), sum)
		require.Less(t, split[parts-1]-split[0], money.Cents(parts))
	})
}

func FuzzParseDecimal(f *testing.F) {
	for _, seed := range []string{"1500.0", "33.333333333333336", "-0.005", "1e999999999", "x"} {
		f.Add(seed)
	}
	f.Fuzz(func(t *testing.T, text string) {
		amount, err := money.ParseDecimal(text)
		if err != nil {
			return
		}
		require.LessOrEqual(t, amount, money.MaxAmount)
		require.GreaterOrEqual(t, amount, -money.MaxAmount)
	})
}
