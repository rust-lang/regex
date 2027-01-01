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

// Regression tests for RE2-style skip-match in `onepass::DFA::search_imp`,
// exercising earliest mode, leftmost-first match_wins, multi-pattern DFAs
// (both self-loop skipping and cross-pattern non-skipping), optional capture
// chains, and WhichCaptures::None.
#[test]
fn skip_match_re2_guards() {
    use regex_automata::{
        dfa::onepass::DFA, nfa::thompson::WhichCaptures,
        util::primitives::NonMaxUsize, Anchored, Input, Match, MatchKind,
        PatternID,
    };

    // earliest search must stop at the first match.
    let dfa = DFA::new(r"^(a+)").unwrap();
    let mut cache = dfa.create_cache();
    let mut caps = dfa.create_captures();
    dfa.captures(
        &mut cache,
        Input::new("aaaa").anchored(Anchored::Yes).earliest(true),
        &mut caps,
    );
    assert_eq!(Some(Match::must(0, 0..1)), caps.get_match());
    assert_eq!(Some((0, 1)), caps.get_group(1).map(|s| (s.start, s.end)));

    // leftmost-first match_wins must not skip to a longer match on a
    // non-greedy quantifier, while MatchKind::All continues to the end.
    let dfa = DFA::new(r"^(a+?)").unwrap();
    let mut cache = dfa.create_cache();
    let mut caps = dfa.create_captures();
    dfa.captures(
        &mut cache,
        Input::new("aaaa").anchored(Anchored::Yes),
        &mut caps,
    );
    assert_eq!(Some(Match::must(0, 0..1)), caps.get_match());
    assert_eq!(Some((0, 1)), caps.get_group(1).map(|s| (s.start, s.end)));

    let dfa = DFA::builder()
        .configure(DFA::config().match_kind(MatchKind::All))
        .build(r"^(a+?)")
        .unwrap();
    let mut cache = dfa.create_cache();
    let mut caps = dfa.create_captures();
    dfa.captures(
        &mut cache,
        Input::new("aaaa").anchored(Anchored::Yes),
        &mut caps,
    );
    assert_eq!(Some(Match::must(0, 0..4)), caps.get_match());
    assert_eq!(Some((0, 4)), caps.get_group(1).map(|s| (s.start, s.end)));

    // Multi-pattern DFA under MatchKind::All must not skip cross-pattern
    // transitions (pattern 1 matches empty at 0, then pattern 0 matches at 1).
    let dfa = DFA::builder()
        .configure(DFA::config().match_kind(MatchKind::All))
        .build_many(&[r"[^/]", r"(\A)"])
        .unwrap();
    let mut cache = dfa.create_cache();
    let mut slots = vec![None; dfa.get_nfa().group_info().slot_len()];
    let pid = dfa
        .try_search_slots(
            &mut cache,
            &Input::new("a").anchored(Anchored::Yes),
            &mut slots,
        )
        .unwrap();
    assert_eq!(Some(PatternID::must(0)), pid);
    assert_eq!(NonMaxUsize::new(1), slots[1]);
    assert_eq!(NonMaxUsize::new(0), slots[3]);
    assert_eq!(None, slots[4]);
    assert_eq!(None, slots[5]);

    // Multi-pattern DFA self-looping match state skips safely.
    let dfa = DFA::new_many(&[r"^a+", r"^/([^/]+)"]).unwrap();
    let mut cache = dfa.create_cache();
    let mut caps = dfa.create_captures();
    dfa.captures(
        &mut cache,
        Input::new("/hello/world").anchored(Anchored::Yes),
        &mut caps,
    );
    assert_eq!(Some(Match::must(1, 0..6)), caps.get_match());
    assert_eq!(Some((1, 6)), caps.get_group(1).map(|s| (s.start, s.end)));

    // Chain of distinct look-free match states in a single-pattern DFA.
    let dfa = DFA::new(r"^(a)?(b)?(c)?(d)?(e)?(f)?").unwrap();
    let mut cache = dfa.create_cache();
    let mut caps = dfa.create_captures();
    dfa.captures(
        &mut cache,
        Input::new("abcdef").anchored(Anchored::Yes),
        &mut caps,
    );
    assert_eq!(Some(Match::must(0, 0..6)), caps.get_match());
    for g in 1..=6 {
        assert_eq!(
            Some((g - 1, g)),
            caps.get_group(g).map(|s| (s.start, s.end)),
        );
    }

    // WhichCaptures::None (no capture slots; only pattern ID is recorded).
    let dfa = DFA::builder()
        .thompson(
            regex_automata::nfa::thompson::Config::new()
                .which_captures(WhichCaptures::None),
        )
        .build(r"^/([^/]+)")
        .unwrap();
    let mut cache = dfa.create_cache();
    let mut caps = dfa.create_captures();
    dfa.captures(
        &mut cache,
        Input::new("/hello/world").anchored(Anchored::Yes),
        &mut caps,
    );
    assert!(caps.is_match());
    assert_eq!(Some(PatternID::must(0)), caps.pattern());
}
