/****************************************************************************
 * Copyright 2026 Thomas E. Dickey                                          *
 *                                                                          *
 * Permission is hereby granted, free of charge, to any person obtaining a  *
 * copy of this software and associated documentation files (the            *
 * "Software"), to deal in the Software without restriction, including      *
 * without limitation the rights to use, copy, modify, merge, publish,      *
 * distribute, distribute with modifications, sublicense, and/or sell       *
 * copies of the Software, and to permit persons to whom the Software is    *
 * furnished to do so, subject to the following conditions:                 *
 *                                                                          *
 * The above copyright notice and this permission notice shall be included  *
 * in all copies or substantial portions of the Software.                   *
 *                                                                          *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS  *
 * OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF               *
 * MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT.   *
 * IN NO EVENT SHALL THE ABOVE COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM,   *
 * DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR    *
 * OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR    *
 * THE USE OR OTHER DEALINGS IN THE SOFTWARE.                               *
 *                                                                          *
 * Except as contained in this notice, the name(s) of the above copyright   *
 * holders shall not be used in advertising or otherwise to promote the     *
 * sale, use or other dealings in this Software without prior written       *
 * authorization.                                                           *
 ****************************************************************************/
/*
 * $Id: overwide.c,v 1.4 2026/12/26 19:48:47 tom Exp $
 */

#include <test.priv.h>

#if USE_WIDEC_SUPPORT

static bool use_box = FALSE;
static bool use_color = FALSE;
static bool use_wider = FALSE;

static WINDOW *boxwin = NULL;
static int row_limit = -1;
static int col_limit = -1;

static void
set_pair(WINDOW *win, int pair)
{
    if (use_color)
	wattrset(win, COLOR_PAIR(pair));
}

static void
make_fullwidth_digit(cchar_t *target, int digit)
{
    wchar_t source[2];

    source[0] = (wchar_t) (digit + 0xff10);
    source[1] = 0;
    setcchar(target, source, A_NORMAL, 0, NULL);
}

static void
make_fullwidth_letter(cchar_t *target, int letter)
{
    wchar_t source[2];

    source[0] = (wchar_t) (letter + 0xff20);
    source[1] = 0;
    setcchar(target, source, A_NORMAL, 0, NULL);
}

static void
paint_wide_nums(void)
{
    int digit;
    cchar_t temp[10];

    move(0, 0);
    for (digit = 0; digit < 10; ++digit)
	make_fullwidth_digit(&temp[digit], digit);

    do {
	int y, x;
	getyx(stdscr, y, x);
	digit = (y + x / 2) % 10;
	addch('.');
    } while (add_wch(&temp[digit]) != ERR);
}

static void
paint_wide_text(WINDOW *win)
{
    int letter;
    cchar_t temp[10];

    move(0, 0);
    for (letter = 0; letter < 10; ++letter)
	make_fullwidth_letter(&temp[letter], letter);

    do {
	int y, x;
	getyx(win, y, x);
	letter = (y + x / 2) % 10;
	addch('.');
    } while (wadd_wch(win, &temp[letter]) != ERR);
}

/* create a box with upper-left corner at row,col */
static void
create_boxwin(int row, int col)
{
    int high = LINES / 2;
    int wide = COLS / 2;
    attr_t attrs = A_REVERSE;

    boxwin = newwin(high, wide, row, col);
    keypad(boxwin, TRUE);
    scrollok(boxwin, FALSE);

    set_pair(boxwin, 3);
    paint_wide_text(boxwin);

    if (use_color)
	attrs |= COLOR_PAIR(2);

    if (use_wider) {
	wchar_t wch[2] =
	{'X', 0};
	cchar_t dft;
	setcchar(&dft, wch, attrs, 0, NULL);
	wborder_set(boxwin, &dft, &dft, &dft, &dft, &dft, &dft, &dft, &dft);
    } else {
	chtype dft = 'X' | attrs;
	wborder(boxwin, dft, dft, dft, dft, dft, dft, dft, dft);
    }
}

static void
paint_marker(int row, int col)
{
    int y;

    if (use_box) {
	mvwin(boxwin, row, col);
	touchwin(stdscr);
	touchwin(boxwin);
	move(row, col);
    } else {
	if (use_wider) {
	    cchar_t wch;
	    wchar_t wc = '|';
	    setcchar(&wch, &wc, A_REVERSE, 2, NULL);
	    move(0, col);
	    vline_set(&wch, LINES / 2);
	    for (y = LINES / 2; y < LINES; ++y) {
		mvadd_wch(y, col, &wch);
	    }
	} else {
	    chtype ch = '|' + A_REVERSE;
	    if (use_color)
		ch |= COLOR_PAIR(2);
	    move(0, col);
	    vline(ch, LINES / 2);
	    for (y = LINES / 2; y < LINES; ++y) {
		mvaddch(y, col, ch);
	    }
	}
	move(row, col);
    }
}

static int
get_command(void)
{
    int ch;
    if (use_box) {
	touchwin(stdscr);
	wnoutrefresh(stdscr);
	ch = wgetch(boxwin);
    } else {
	ch = getch();
    }
    return ch;
}

static void
test_overwide(int row, int col)
{
    int ch;

    while ((ch = get_command()) != ERR && !isQUIT(ch)) {
	switch (ch) {
	case KEY_UP:
	    if (row > 0) {
		paint_wide_nums();
		paint_marker(--row, col);
	    } else {
		beep();
	    }
	    break;
	case KEY_DOWN:
	    if (row < row_limit) {
		paint_wide_nums();
		paint_marker(++row, col);
	    } else {
		beep();
	    }
	    break;
	case KEY_LEFT:
	    if (col > 0) {
		paint_wide_nums();
		paint_marker(row, --col);
	    } else {
		beep();
	    }
	    break;
	case KEY_RIGHT:
	    if (col < col_limit) {
		paint_wide_nums();
		paint_marker(row, ++col);
	    } else {
		beep();
	    }
	    break;
	case CTRL('L'):
	    clear();
	    if (use_box)
		touchwin(boxwin);
	    touchwin(stdscr);
	    paint_wide_nums();
	    paint_marker(row, col);
	    break;
	}
    }
}

static void
usage(int ok)
{
    static const char *const tbl[] =
    {
	"Usage: overwide [options]"
	,""
	,USAGE_COMMON
	," -b       draw a box instead of vertical marker"
	," -C       use colors"
	," -k COL   set initial marker on column COL"
	," -w       use wide-character curses api for drawing marker/box"
    };
    size_t n;
    for (n = 0; n < SIZEOF(tbl); n++)
	fprintf(stderr, "%s\n", tbl[n]);
    ExitProgram(ok ? EXIT_SUCCESS : EXIT_FAILURE);
}
/* *INDENT-OFF* */
VERSION_COMMON()
/* *INDENT-ON* */

int
main(int argc, char *argv[])
{
    int ch;
    int row = 0;
    int col = 0;

    setlocale(LC_ALL, "");

    while ((ch = getopt(argc, argv, OPTS_COMMON "bCk:w")) != -1) {
	switch (ch) {
	case 'b':
	    use_box = TRUE;
	    break;
	case 'C':
	    use_color = TRUE;
	    break;
	case 'k':
	    if ((col = atoi(optarg) - 1) < 0)
		col = 0;
	    break;
	case 'w':
	    use_wider = TRUE;
	    break;
	default:
	    CASE_COMMON;
	    /* NOTREACHED */
	}
    }

    initscr();
    cbreak();
    noecho();
    keypad(stdscr, TRUE);
    scrollok(stdscr, FALSE);

    if (use_color && has_colors()) {
	start_color();
	init_pair(1, COLOR_WHITE, COLOR_BLUE);
	init_pair(2, COLOR_CYAN, COLOR_BLUE);
	init_pair(3, COLOR_RED, COLOR_WHITE);
	set_pair(stdscr, 1);
    } else {
	use_color = FALSE;
	use_wider = FALSE;
    }

    paint_wide_nums();
    if (use_box) {
	create_boxwin(row, col);
	row_limit = LINES / 2;
	col_limit = COLS / 2;
    } else {
	row_limit = LINES - 1;
	col_limit = COLS - 1;
    }
    paint_marker(row, col);

    test_overwide(row, col);
    endwin();

    ExitProgram(EXIT_SUCCESS);
}
#else
int
main(void)
{
    printf("This program requires the wide-ncurses library\n");
    ExitProgram(EXIT_FAILURE);
}
#endif
