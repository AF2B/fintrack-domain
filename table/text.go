package table

import (
	"bufio"
	"bytes"
	"encoding/binary"
	"encoding/csv"
	"errors"
	"fmt"
	"io"
	"strings"
	"unicode/utf16"
	"unicode/utf8"

	"golang.org/x/text/encoding/charmap"
)

const (
	// separatorHint is the first line that Excel understands and some programs
	// write: "sep=;".
	separatorHint = "sep="
	// sampledLines is enough to pass the lines that a bank puts before the table.
	sampledLines = 50
	quote        = '"'
	utf16Bytes   = 2
)

// separators are the ones people use, the most likely in Brazil first.
var separators = [...]rune{';', ',', '\t', '|'}

// How a text tells its encoding.
var (
	markUTF8    = []byte{0xEF, 0xBB, 0xBF}
	markUTF16LE = []byte{0xFF, 0xFE}
	markUTF16BE = []byte{0xFE, 0xFF}
)

func readText(content []byte) ([]Sheet, error) {
	text, err := decodeText(content)
	if err != nil {
		return nil, err
	}
	if strings.ContainsRune(text, 0) {
		return nil, fmt.Errorf("%w: binary content", ErrUnreadable)
	}
	if isStatement(text) {
		return readStatement(text)
	}
	if strings.HasPrefix(strings.TrimSpace(text), "<") {
		return readPage(text)
	}
	return readSeparated(text)
}

// decodeText returns the text of a file. One that does not say its encoding, and
// is not UTF-8, comes from Windows.
func decodeText(content []byte) (string, error) {
	switch {
	case bytes.HasPrefix(content, markUTF8):
		content = content[len(markUTF8):]
	case bytes.HasPrefix(content, markUTF16LE):
		return decodeUTF16(content[len(markUTF16LE):], binary.LittleEndian), nil
	case bytes.HasPrefix(content, markUTF16BE):
		return decodeUTF16(content[len(markUTF16BE):], binary.BigEndian), nil
	}
	if utf8.Valid(content) {
		return string(content), nil
	}
	decoded, err := charmap.Windows1252.NewDecoder().Bytes(content)
	if err != nil {
		return "", fmt.Errorf("%w: %w", ErrUnreadable, err)
	}
	return string(decoded), nil
}

func decodeUTF16(content []byte, order binary.ByteOrder) string {
	units := make([]uint16, len(content)/utf16Bytes)
	for index := range units {
		units[index] = order.Uint16(content[index*utf16Bytes:])
	}
	return string(utf16.Decode(units))
}

func readSeparated(text string) ([]Sheet, error) {
	if !strings.Contains(text, "\n") {
		text = strings.ReplaceAll(text, "\r", "\n") // how the old Mac ends a line
	}
	separator, text, skipped := findSeparator(text)
	reader := csv.NewReader(strings.NewReader(closeQuotes(text, separator)))
	reader.Comma = separator
	reader.LazyQuotes = true
	reader.TrimLeadingSpace = separator != '\t' // it would take a blank cell for a space
	reader.FieldsPerRecord = -1
	reader.ReuseRecord = true

	var built builder
	built.open("", false)
	for {
		fields, err := reader.Read()
		if errors.Is(err, io.EOF) {
			return built.sheets, nil
		}
		if err != nil {
			return nil, fmt.Errorf("%w: %w", ErrUnreadable, err)
		}
		line, _ := reader.FieldPos(0)
		cells := make([]Cell, 0, min(len(fields), maxColumns))
		for _, field := range fields[:min(len(fields), maxColumns)] {
			cells = append(cells, textCell(field))
		}
		if err := built.add(line+skipped, cells); err != nil {
			return nil, err
		}
	}
}

// findSeparator returns the separator of a text, the text without the line that
// only names it, and how many lines were taken out.
func findSeparator(text string) (separator rune, rest string, skipped int) {
	first, rest, _ := strings.Cut(text, "\n")
	if named, found := strings.CutPrefix(strings.ToLower(strings.TrimRight(first, "\r")), separatorHint); found {
		for _, candidate := range separators {
			if named == string(candidate) {
				return candidate, rest, 1
			}
		}
	}

	separator = separators[0]
	bestLines, bestCount := 0, 0
	for _, candidate := range separators {
		// The one that divides the most lines in the same way. A comma of cents is
		// in many lines too, but never as many times as the real separator.
		lines, count := regularity(text, candidate)
		if lines > bestLines || (lines == bestLines && count > bestCount) {
			separator, bestLines, bestCount = candidate, lines, count
		}
	}
	return separator, text, 0
}

// regularity returns how many of the first lines have the most common number of
// separators, and that number.
func regularity(text string, separator rune) (lines, count int) {
	frequency := make(map[int]int, sampledLines)
	scanner := bufio.NewScanner(strings.NewReader(text))
	for sampled := 0; sampled < sampledLines && scanner.Scan(); sampled++ {
		if found := countSeparators(scanner.Text(), separator); found > 0 {
			frequency[found]++
		}
	}
	// A line too long for the scanner ends the sample: what was read is enough.
	for candidate, times := range frequency {
		if times > lines || (times == lines && candidate > count) {
			lines, count = times, candidate
		}
	}
	return lines, count
}

func countSeparators(line string, separator rune) int {
	count, isQuoted := 0, false
	for _, letter := range line {
		switch {
		case letter == quote:
			isQuoted = !isQuoted
		case letter == separator && !isQuoted:
			count++
		}
	}
	return count
}
