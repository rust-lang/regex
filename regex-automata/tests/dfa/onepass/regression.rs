// Regression test for zero-repetition capture groups,
// which caused a panic when the Vec passed into search_slots
// contained space for the capture group which would never
// have any results.
//
// See: https://github.com/rust-lang/regex/issues/1327
#[test]
fn zero_repetition_capture_group() {
    use regex_automata::{
        dfa::onepass::DFA, util::primitives::NonMaxUsize, Anchored, Input,
    };

    let expr = DFA::new(r"(abc)(ABC){0}").unwrap();
    let s = "abcABC";
    let input = Input::new(s).span(0..s.len()).anchored(Anchored::Yes);

    // Test with 4 slots, so the whole match plus the first capture group.
    let mut cache = expr.create_cache();
    let mut slots: Vec<Option<NonMaxUsize>> = vec![None; 4];
    let pid = expr.try_search_slots(&mut cache, &input, &mut slots).unwrap();
    assert_eq!(pid, Some(regex_automata::PatternID::must(0)));
    assert_eq!(slots[0], Some(NonMaxUsize::new(0).unwrap()));
    assert_eq!(slots[1], Some(NonMaxUsize::new(3).unwrap()));
    assert_eq!(slots[2], Some(NonMaxUsize::new(0).unwrap()));
    assert_eq!(slots[3], Some(NonMaxUsize::new(3).unwrap()));

    // Test with larger slot array, which would fit the
    // zero-repetition capture group.
    slots.resize(6, None);
    let pid = expr.try_search_slots(&mut cache, &input, &mut slots).unwrap();
    assert_eq!(pid, Some(regex_automata::PatternID::must(0)));
    // First capture group should match
    assert_eq!(slots[2], Some(NonMaxUsize::new(0).unwrap()));
    assert_eq!(slots[3], Some(NonMaxUsize::new(3).unwrap()));
    // Second capture group with {0} should be None.
    assert_eq!(slots[4], None);
    assert_eq!(slots[5], None);
}

// Another regression test for the same case as
// `zero_repetition_capture_group`, but uses a simpler pattern. That
// is, a zero-repetition capture group is a red herring. The actual bug
// is simpler: it happens whenever too many slots are provided by the
// caller.
#[test]
fn too_many_slots_normal_pattern() {
    use regex_automata::{
        dfa::onepass::DFA, util::primitives::NonMaxUsize, Anchored, Input,
    };

    let expr = DFA::new(r"abc").unwrap();
    let s = "abc";
    let input = Input::new(s).span(0..s.len()).anchored(Anchored::Yes);

    let mut cache = expr.create_cache();
    let mut slots: Vec<Option<NonMaxUsize>> = vec![None; 4];
    let pid = expr.try_search_slots(&mut cache, &input, &mut slots).unwrap();
    assert_eq!(pid, Some(regex_automata::PatternID::must(0)));
    assert_eq!(slots[0], Some(NonMaxUsize::new(0).unwrap()));
    assert_eq!(slots[1], Some(NonMaxUsize::new(3).unwrap()));
}

// Regression tests for skipping in-loop Look::End checks and empty transition
// epsilons in `onepass::DFA::search_imp`: Look::End must match only at
// haystack end (not before or at an interior sub-span end), Look::EndLF /
// Look::EndCRLF must still match mid-haystack, and transitions with looks or
// slots must still be applied.
#[test]
fn search_loop_look_end_and_epsilons() {
    use regex_automata::{dfa::onepass::DFA, Anchored, Input, Match};

    // Look::End matches at haystack end, not before it, and not at a sub-span
    // end before haystack end.
    let dfa = DFA::new(r"^(a+)\z").unwrap();
    let mut cache = dfa.create_cache();
    let mut caps = dfa.create_captures();
    dfa.captures(
        &mut cache,
        Input::new("aaa").anchored(Anchored::Yes),
        &mut caps,
    );
    assert_eq!(Some(Match::must(0, 0..3)), caps.get_match());
    assert_eq!(Some((0, 3)), caps.get_group(1).map(|s| (s.start, s.end)));
    dfa.captures(
        &mut cache,
        Input::new("aaab").span(0..3).anchored(Anchored::Yes),
        &mut caps,
    );
    assert_eq!(None, caps.get_match());

    // Look::EndLF and Look::EndCRLF can match before input.end() and must NOT
    // be skipped inside the loop.
    for (pat, hay) in
        [(r"(?m)^(a+)$", "aaa\nbbb"), (r"(?Rm)^(a+)$", "aaa\r\nbbb")]
    {
        let dfa = DFA::new(pat).unwrap();
        let mut cache = dfa.create_cache();
        let mut caps = dfa.create_captures();
        dfa.captures(
            &mut cache,
            Input::new(hay).anchored(Anchored::Yes),
            &mut caps,
        );
        assert_eq!(Some(Match::must(0, 0..3)), caps.get_match(), "{pat}");
        assert_eq!(
            Some((0, 3)),
            caps.get_group(1).map(|s| (s.start, s.end)),
            "{pat}",
        );
    }

    // Transition with a look assertion that fails must still terminate.
    let dfa = DFA::new(r"(?-u)^(a+)(?:\b(b+))?").unwrap();
    let mut cache = dfa.create_cache();
    let mut caps = dfa.create_captures();
    dfa.captures(
        &mut cache,
        Input::new("aaab").anchored(Anchored::Yes),
        &mut caps,
    );
    assert_eq!(Some(Match::must(0, 0..3)), caps.get_match());
    assert_eq!(Some((0, 3)), caps.get_group(1).map(|s| (s.start, s.end)));
    assert_eq!(None, caps.get_group(2));
}
