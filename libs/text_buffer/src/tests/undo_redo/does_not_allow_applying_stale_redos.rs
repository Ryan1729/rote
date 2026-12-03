use super::{*, assert_eq, dbg};

fn on<TestEdits: Borrow<[TestEdit]>>(
    edits: TestEdits,
    index: usize,
) {
    let edits = edits.borrow();

    let initial_buffer: TextBuffer = d!();
    let mut buffer: TextBuffer = deep_clone(&initial_buffer);

    let len = edits.len();

    for edit in edits.iter() {
        TestEdit::apply(&mut buffer, (*edit).clone());
    }

    for _ in (index..len).rev() {
        buffer.undo(None);
    }

    TestEdit::apply(&mut buffer, TestEdit::Insert('6'));

    let final_buffer = deep_clone(&buffer);

    for _ in index..(len + 2) {
        buffer.redo(None);
        assert_text_buffer_eq_ignoring_history!(buffer, final_buffer);
    }

    if len != 0 {
        for _ in 0..len {
            dbg!();
            dbg!(&mut buffer).undo(None);
        }

        assert_text_buffer_eq_ignoring_history!(buffer, initial_buffer);
    }
}

proptest! {
    #[ignore] // TODO re-enable, and fix
    #[test]
    fn does_not_allow_applying_stale_redos((edits, index) in arb::test_edits_and_index(SOME_AMOUNT, TestEditSpec::All)) {
        on(edits, index);
    }
}

#[test]
fn in_this_generated_case() {
    use TestEdit::*;
    let edits = [
        InsertString("+\r\u{3e7ae}/�I\u{b}".to_string()),
        SetCursor(pos!{l 0 o 16}, ReplaceOrAdd::Add),
        StripTrailingWhitespace
    ];
    on(edits, 0);
}

#[test]
fn in_this_reduced_generated_case() {
    use TestEdit::*;
    let edits = [
        InsertString("+\r\u{3e7ae}/�I\u{b}".to_string()),
        SetCursor(pos!{l 0 o 1}, ReplaceOrAdd::Add),
        StripTrailingWhitespace
    ];
    on(edits, 0);
}

#[test]
fn in_this_reduced_generated_case_reduction() {
    use TestEdit::*;
    use ReplaceOrAdd::*;

    let initial_buffer: TextBuffer = d!();
    let mut buffer: TextBuffer = deep_clone(&initial_buffer);

    TestEdit::apply(&mut buffer, InsertString("+\r\u{3e7ae}/�I\u{b}".to_string()));
    {
        let mut expected = t_b!("+\r\u{3e7ae}/�I\u{b}");
        TestEdit::apply(&mut expected, SetCursor(pos!{l 2 o 0}, Replace));
        assert_text_buffer_eq_ignoring_history!(buffer, expected);
    }

    TestEdit::apply(&mut buffer, SetCursor(pos!{l 0 o 1}, ReplaceOrAdd::Add));
    TestEdit::apply(&mut buffer, StripTrailingWhitespace);
    {
        let mut expected = t_b!("+\r\u{3e7ae}/�I\u{b}");
        TestEdit::apply(&mut expected, SetCursor(pos!{l 2 o 0}, Replace));
        TestEdit::apply(&mut expected, SetCursor(pos!{l 0 o 1}, ReplaceOrAdd::Add));
        assert_text_buffer_eq_ignoring_history!(buffer, expected);
    }

    buffer.undo(None);
    buffer.undo(None);
    buffer.undo(None);

    assert_text_buffer_eq_ignoring_history!(buffer, initial_buffer);
}

#[test]
fn on_this_basic_auto_indent_case() {
    use TestEdit::*;
    let edits = [
        Insert('a'),
        AutoIndentSelection,
    ];
    on(edits, 1);
}

#[ignore] // TODO re-enable, and fix
#[test]
fn in_this_generated_tab_case() {
    use TestEdit::*;
    use Move::*;
    let edits =  [
        TabIn,
        MoveCursors(
            0,
            ToLineStart,
        ),
        Insert(
            '\u{b}',
        ),
        AutoIndentSelection,
        ToggleCase,
        StripTrailingWhitespace,
    ];
    on(edits, 0);
}

#[ignore] // TODO re-enable, and fix
#[test]
fn in_this_reduced_generated_tab_case() {
    use TestEdit::*;
    use Move::*;
    let edits =  [
        TabIn,
        MoveCursors(
            0,
            ToLineStart,
        ),
        Insert(
            '\n',
        ),
        AutoIndentSelection,
    ];
    on(edits, 0);
}

#[ignore] // TODO re-enable, and fix
#[test]
fn in_this_reduced_generated_tab_case_different_index() {
    use TestEdit::*;
    use Move::*;
    let edits =  [
        TabIn,
        MoveCursors(
            0,
            ToLineStart,
        ),
        Insert(
            '\n',
        ),
        AutoIndentSelection,
    ];
    on(edits, 2);
}

#[ignore] // TODO re-enable, and fix
#[test]
fn in_this_reduced_generated_tab_case_reduction() {
    use TestEdit::*;
    use Move::*;

    let initial_buffer: TextBuffer = d!();
    let mut buffer: TextBuffer = deep_clone(&initial_buffer);

    let index = 0;
    let len = 5;

    TestEdit::apply(&mut buffer, TabIn);
    TestEdit::apply(
        &mut buffer,
        MoveCursors(
            0,
            ToLineStart,
        )
    );
    TestEdit::apply(&mut buffer, Insert('\n'));
    TestEdit::apply(&mut buffer, AutoIndentSelection);

    for _ in (0..len + 2).rev() {
        buffer.undo(None);
    }
    /*
    // This test is failing in a way that involves edits like this:
    // Does it make sense to just filter those out? Would that fix it?
    RangeEdit {
        chars: "",
        range: AbsoluteCharOffsetRange {
            min: AbsoluteCharOffset(
                1,
            ),
            max: AbsoluteCharOffset(
                1,
            ),
        },
    }
    */

    assert_text_buffer_eq_ignoring_history!(buffer, initial_buffer);
}

#[test]
fn in_this_basic_tab_case() {
    use TestEdit::*;
    let edits = [
        TabIn,
    ];
    on(edits, 0);
}

#[test]
fn in_this_tab_case() {
    use TestEdit::*;
    use Move::*;
    let edits =  [
        TabIn,
        MoveCursors(
            0,
            ToLineStart,
        ),
        AutoIndentSelection,
    ];
    on(edits, 0);
}