package table

import "strings"

const (
	quoteMark    = `"`
	escapedQuote = `""`
	// maxQuotedBytes is above what Excel holds in one cell.
	maxQuotedBytes = 64 << 10
	// maxLooseQuotes is far above what a person writes in one cell. Both limits stop a
	// broken file that would make every quote look ahead until the end.
	maxLooseQuotes = 64
)

// closeQuotes returns a text where every quoted cell ends. A cell that opens a
// quote and never closes it would take the next lines as its own text: there, the
// quote becomes a letter, and the cell ends where it would without it.
//
// Parameters:
//   - text: lines of cells
//   - separator: what divides the cells
func closeQuotes(text string, separator rune) string {
	if !strings.Contains(text, quoteMark) {
		return text
	}
	ends := string(separator) + "\n"
	var closed strings.Builder
	closed.Grow(len(text))
	for text != "" {
		size, isClosed := quotedSize(text, separator)
		if size == 0 {
			size = cellSize(text, ends)
		}
		cell := text[:size]
		if !isClosed {
			content := strings.TrimRight(cell, "\r")
			closed.WriteString(quoteMark + strings.ReplaceAll(content, quoteMark, escapedQuote) + quoteMark)
			cell = cell[len(content):]
		}
		closed.WriteString(cell)
		text = text[size:]
		if text != "" { // the separator or the end of the line
			closed.WriteByte(text[0])
			text = text[1:]
		}
	}
	return closed.String()
}

// cellSize returns where a cell without quotes ends.
func cellSize(text, ends string) int {
	if end := strings.IndexAny(text, ends); end >= 0 {
		return end
	}
	return len(text)
}

// quotedSize returns the size of a cell that starts with a quote, with both of
// them. The size is zero when the cell has no quotes, or never closes them; false
// tells the second case.
//
// A quote inside the cell that is not doubled is a mistake that many programs make.
// It is accepted in one line only: past the end of the line, it is the sign that the
// first quote is not closed.
func quotedSize(text string, separator rune) (size int, isClosed bool) {
	start := len(text) - len(strings.TrimLeft(text, " "))
	if !strings.HasPrefix(text[start:], quoteMark) {
		return 0, true
	}
	limit := min(len(text), maxQuotedBytes)
	looseQuotes, hasLineBreak := 0, false
	for position := start + 1; position < limit && looseQuotes < maxLooseQuotes; {
		found := strings.Index(text[position:limit], quoteMark)
		if found < 0 {
			return 0, false
		}
		hasLineBreak = hasLineBreak || strings.Contains(text[position:position+found], "\n")
		if looseQuotes > 0 && hasLineBreak {
			return 0, false
		}
		position += found + 1
		rest := text[position:]
		switch {
		case strings.HasPrefix(rest, quoteMark):
			position++
			looseQuotes += min(looseQuotes, 1) // after a loose one, these are in doubt too
		case endsCell(rest, separator):
			return position, true
		default:
			looseQuotes++
		}
	}
	return 0, false
}

func endsCell(rest string, separator rune) bool {
	return rest == "" || rest[0] == '\n' || strings.HasPrefix(rest, "\r\n") ||
		strings.HasPrefix(rest, string(separator))
}
