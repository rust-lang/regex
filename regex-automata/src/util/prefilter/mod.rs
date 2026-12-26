/*!
Defines a prefilter for accelerating regex searches.

A prefilter can be created by building a [`Prefilter`] value.

A prefilter represents one of the most important optimizations available for
accelerating regex searches. The idea of a prefilter is to very quickly find
candidate locations in a haystack where a regex _could_ match. Once a candidate
is found, it is then intended for the regex engine to run at that position to
determine whether the candidate is a match or a false positive.

In the aforementioned description of the prefilter optimization also lay its
demise. Namely, if a prefilter has a high false positive rate and it produces
lots of candidates, then a prefilter can overall make a regex search slower.
It can run more slowly because more time is spent ping-ponging between the
prefilter search and the regex engine attempting to confirm each candidate as
a match. This ping-ponging has overhead that adds up, and is exacerbated by
a high false positive rate.

Nevertheless, the optimization is still generally worth performing in most
cases. Particularly given just how much throughput can be improved. (It is not
uncommon for prefilter optimizations to improve throughput by one or two orders
of magnitude.)

Typically a prefilter is used to find occurrences of literal prefixes from a
regex pattern, but this isn't required. A prefilter can be used to look for
suffixes or even inner literals.

Note that as of now, prefilters throw away information about which pattern
each literal comes from. In other words, when a prefilter finds a match,
there's no way to know which pattern (or patterns) it came from. Therefore,
in order to confirm a match, you'll have to check all of the patterns by
running the full regex engine.
*/

mod aho_corasick;
mod byteset;
mod memchr;
mod memmem;
mod teddy;

use core::{
    borrow::Borrow,
    fmt::Debug,
    panic::{RefUnwindSafe, UnwindSafe},
};

#[cfg(feature = "alloc")]
use alloc::sync::Arc;

#[cfg(feature = "syntax")]
use regex_syntax::hir::{literal, Hir};

use crate::util::search::{MatchKind, Span};

pub(crate) use crate::util::prefilter::{
    aho_corasick::AhoCorasick,
    byteset::ByteSet,
    memchr::{Memchr, Memchr2, Memchr3},
    memmem::Memmem,
    teddy::Teddy,
};

/// A prefilter for accelerating regex searches.
///
/// If you already have your literals that you want to search with,
/// then the vanilla [`Prefilter::new`] constructor is for you. But
/// if you have an [`Hir`] value from the `regex-syntax` crate, then
/// [`Prefilter::from_hir_prefix`] might be more convenient. Namely, it uses
/// the [`regex-syntax::hir::literal`](regex_syntax::hir::literal) module to
/// extract literal prefixes for you, optimize them and then select and build a
/// prefilter matcher.
///
/// A prefilter must have **zero false negatives**. However, by its very
/// nature, it may produce false positives. That is, a prefilter will never
/// skip over a position in the haystack that corresponds to a match of the
/// original regex pattern, but it *may* produce a match for a position
/// in the haystack that does *not* correspond to a match of the original
/// regex pattern. If you use either the [`Prefilter::from_hir_prefix`] or
/// [`Prefilter::from_hirs_prefix`] constructors, then this guarantee is
/// upheld for you automatically. This guarantee is not preserved if you use
/// [`Prefilter::new`] though, since it is up to the caller to provide correct
/// literal strings with respect to the original regex pattern.
///
/// # Cloning
///
/// It is an API guarantee that cloning a prefilter is cheap. That is, cloning
/// it will not duplicate whatever heap memory is used to represent the
/// underlying matcher.
///
/// # Example
///
/// This example shows how to attach a `Prefilter` to the
/// [`PikeVM`](crate::nfa::thompson::pikevm::PikeVM) in order to accelerate
/// searches.
///
/// ```
/// use regex_automata::{
///     nfa::thompson::pikevm::PikeVM,
///     util::prefilter::Prefilter,
///     Match, MatchKind,
/// };
///
/// let pre = Prefilter::new(MatchKind::LeftmostFirst, &["Bruce "])
///     .expect("a prefilter");
/// let re = PikeVM::builder()
///     .configure(PikeVM::config().prefilter(Some(pre)))
///     .build(r"Bruce \w+")?;
/// let mut cache = re.create_cache();
/// assert_eq!(
///     Some(Match::must(0, 6..23)),
///     re.find(&mut cache, "Hello Bruce Springsteen!"),
/// );
/// # Ok::<(), Box<dyn std::error::Error>>(())
/// ```
///
/// But note that if you get your prefilter incorrect, it could lead to an
/// incorrect result!
///
/// ```
/// use regex_automata::{
///     nfa::thompson::pikevm::PikeVM,
///     util::prefilter::Prefilter,
///     Match, MatchKind,
/// };
///
/// // This prefilter is wrong!
/// let pre = Prefilter::new(MatchKind::LeftmostFirst, &["Patti "])
///     .expect("a prefilter");
/// let re = PikeVM::builder()
///     .configure(PikeVM::config().prefilter(Some(pre)))
///     .build(r"Bruce \w+")?;
/// let mut cache = re.create_cache();
/// // We find no match even though the regex does match.
/// assert_eq!(
///     None,
///     re.find(&mut cache, "Hello Bruce Springsteen!"),
/// );
/// # Ok::<(), Box<dyn std::error::Error>>(())
/// ```
#[derive(Clone, Debug)]
pub struct Prefilter {
    #[cfg(not(feature = "alloc"))]
    _unused: (),
    #[cfg(feature = "alloc")]
    pre: Arc<dyn PrefilterI>,
    #[cfg(feature = "alloc")]
    is_fast: bool,
    #[cfg(feature = "alloc")]
    max_needle_len: usize,
}

impl Prefilter {
    /// Create a new prefilter from a sequence of needles and a corresponding
    /// match semantics.
    ///
    /// This may return `None` for a variety of reasons, for example, if
    /// a suitable prefilter could not be constructed. That might occur
    /// if they are unavailable (e.g., the `perf-literal-substring` and
    /// `perf-literal-multisubstring` features aren't enabled), or it might
    /// occur because of heuristics or other artifacts of how the prefilter
    /// works.
    ///
    /// Note that if you have an [`Hir`] expression, it may be more convenient
    /// to use [`Prefilter::from_hir_prefix`]. It will automatically handle the
    /// task of extracting prefix literals for you.
    ///
    /// # Example
    ///
    /// This example shows how match semantics can impact the matching
    /// algorithm used by the prefilter. For this reason, it is important to
    /// ensure that the match semantics given here are consistent with the
    /// match semantics intended for the regular expression that the literals
    /// were extracted from.
    ///
    /// ```
    /// use regex_automata::{
    ///     util::{prefilter::Prefilter, syntax},
    ///     MatchKind, Span,
    /// };
    ///
    /// let hay = "Hello samwise";
    ///
    /// // With leftmost-first, we find 'samwise' here because it comes
    /// // before 'sam' in the sequence we give it..
    /// let pre = Prefilter::new(MatchKind::LeftmostFirst, &["samwise", "sam"])
    ///     .expect("a prefilter");
    /// assert_eq!(
    ///     Some(Span::from(6..13)),
    ///     pre.find(hay.as_bytes(), Span::from(0..hay.len())),
    /// );
    /// // Still with leftmost-first but with the literals reverse, now 'sam'
    /// // will match instead!
    /// let pre = Prefilter::new(MatchKind::LeftmostFirst, &["sam", "samwise"])
    ///     .expect("a prefilter");
    /// assert_eq!(
    ///     Some(Span::from(6..9)),
    ///     pre.find(hay.as_bytes(), Span::from(0..hay.len())),
    /// );
    ///
    /// # Ok::<(), Box<dyn std::error::Error>>(())
    /// ```
    pub fn new<B: AsRef<[u8]>>(
        kind: MatchKind,
        needles: &[B],
    ) -> Option<Prefilter> {
        Choice::new(kind, needles).and_then(|choice| {
            let max_needle_len =
                needles.iter().map(|b| b.as_ref().len()).max().unwrap_or(0);
            Prefilter::from_choice(choice, max_needle_len)
        })
    }

    /// This turns a prefilter selection into a `Prefilter`. That is, in turns
    /// the enum given into a trait object.
    fn from_choice(
        choice: Choice,
        max_needle_len: usize,
    ) -> Option<Prefilter> {
        #[cfg(not(feature = "alloc"))]
        {
            None
        }
        #[cfg(feature = "alloc")]
        {
            let pre: Arc<dyn PrefilterI> = match choice {
                Choice::Memchr(p) => Arc::new(p),
                Choice::Memchr2(p) => Arc::new(p),
                Choice::Memchr3(p) => Arc::new(p),
                Choice::Memmem(p) => Arc::new(p),
                Choice::Teddy(p) => Arc::new(p),
                Choice::ByteSet(p) => Arc::new(p),
                Choice::AhoCorasick(p) => Arc::new(p),
            };
            let is_fast = pre.is_fast();
            Some(Prefilter { pre, is_fast, max_needle_len })
        }
    }

    /// This attempts to extract prefixes from the given `Hir` expression for
    /// the given match semantics, and if possible, builds a prefilter for
    /// them.
    ///
    /// # Example
    ///
    /// This example shows how to build a prefilter directly from an [`Hir`]
    /// expression, and use to find an occurrence of a prefix from the regex
    /// pattern.
    ///
    /// ```
    /// use regex_automata::{
    ///     util::{prefilter::Prefilter, syntax},
    ///     MatchKind, Span,
    /// };
    ///
    /// let hir = syntax::parse(r"(Bruce|Patti) \w+")?;
    /// let pre = Prefilter::from_hir_prefix(MatchKind::LeftmostFirst, &hir)
    ///     .expect("a prefilter");
    /// let hay = "Hello Patti Scialfa!";
    /// assert_eq!(
    ///     Some(Span::from(6..12)),
    ///     pre.find(hay.as_bytes(), Span::from(0..hay.len())),
    /// );
    ///
    /// # Ok::<(), Box<dyn std::error::Error>>(())
    /// ```
    #[cfg(feature = "syntax")]
    pub fn from_hir_prefix(kind: MatchKind, hir: &Hir) -> Option<Prefilter> {
        Prefilter::from_hirs_prefix(kind, &[hir])
    }

    /// This attempts to extract prefixes from the given `Hir` expressions for
    /// the given match semantics, and if possible, builds a prefilter for
    /// them.
    ///
    /// Note that as of now, prefilters throw away information about which
    /// pattern each literal comes from. In other words, when a prefilter finds
    /// a match, there's no way to know which pattern (or patterns) it came
    /// from. Therefore, in order to confirm a match, you'll have to check all
    /// of the patterns by running the full regex engine.
    ///
    /// # Example
    ///
    /// This example shows how to build a prefilter directly from multiple
    /// `Hir` expressions expression, and use it to find an occurrence of a
    /// prefix from the regex patterns.
    ///
    /// ```
    /// use regex_automata::{
    ///     util::{prefilter::Prefilter, syntax},
    ///     MatchKind, Span,
    /// };
    ///
    /// let hirs = syntax::parse_many(&[
    ///     r"(Bruce|Patti) \w+",
    ///     r"Mrs?\. Doubtfire",
    /// ])?;
    /// let pre = Prefilter::from_hirs_prefix(MatchKind::LeftmostFirst, &hirs)
    ///     .expect("a prefilter");
    /// let hay = "Hello Mrs. Doubtfire";
    /// assert_eq!(
    ///     Some(Span::from(6..20)),
    ///     pre.find(hay.as_bytes(), Span::from(0..hay.len())),
    /// );
    ///
    /// # Ok::<(), Box<dyn std::error::Error>>(())
    /// ```
    #[cfg(feature = "syntax")]
    pub fn from_hirs_prefix<H: Borrow<Hir>>(
        kind: MatchKind,
        hirs: &[H],
    ) -> Option<Prefilter> {
        prefixes(kind, hirs)
            .literals()
            .and_then(|lits| Prefilter::new(kind, lits))
    }

    /// Run this prefilter on `haystack[span.start..end]` and return a matching
    /// span if one exists.
    ///
    /// The span returned is guaranteed to have a start position greater than
    /// or equal to the one given, and an end position less than or equal to
    /// the one given.
    ///
    /// # Example
    ///
    /// This example shows how to build a prefilter directly from an [`Hir`]
    /// expression, and use it to find an occurrence of a prefix from the regex
    /// pattern.
    ///
    /// ```
    /// use regex_automata::{
    ///     util::{prefilter::Prefilter, syntax},
    ///     MatchKind, Span,
    /// };
    ///
    /// let hir = syntax::parse(r"Bruce \w+")?;
    /// let pre = Prefilter::from_hir_prefix(MatchKind::LeftmostFirst, &hir)
    ///     .expect("a prefilter");
    /// let hay = "Hello Bruce Springsteen!";
    /// assert_eq!(
    ///     Some(Span::from(6..12)),
    ///     pre.find(hay.as_bytes(), Span::from(0..hay.len())),
    /// );
    ///
    /// # Ok::<(), Box<dyn std::error::Error>>(())
    /// ```
    #[inline]
    pub fn find(&self, haystack: &[u8], span: Span) -> Option<Span> {
        #[cfg(not(feature = "alloc"))]
        {
            unreachable!()
        }
        #[cfg(feature = "alloc")]
        {
            self.pre.find(haystack, span)
        }
    }

    /// Returns the span of a prefix of `haystack[span.start..span.end]` if
    /// the prefilter matches.
    ///
    /// The span returned is guaranteed to have a start position equivalent to
    /// the one given, and an end position less than or equal to the one given.
    ///
    /// # Example
    ///
    /// This example shows how to build a prefilter directly from an [`Hir`]
    /// expression, and use it to find an occurrence of a prefix from the regex
    /// pattern that begins at the start of a haystack only.
    ///
    /// ```
    /// use regex_automata::{
    ///     util::{prefilter::Prefilter, syntax},
    ///     MatchKind, Span,
    /// };
    ///
    /// let hir = syntax::parse(r"Bruce \w+")?;
    /// let pre = Prefilter::from_hir_prefix(MatchKind::LeftmostFirst, &hir)
    ///     .expect("a prefilter");
    /// let hay = "Hello Bruce Springsteen!";
    /// // Nothing is found here because 'Bruce' does
    /// // not occur at the beginning of our search.
    /// assert_eq!(
    ///     None,
    ///     pre.prefix(hay.as_bytes(), Span::from(0..hay.len())),
    /// );
    /// // But if we change where we start the search
    /// // to begin where 'Bruce ' begins, then a
    /// // match will be found.
    /// assert_eq!(
    ///     Some(Span::from(6..12)),
    ///     pre.prefix(hay.as_bytes(), Span::from(6..hay.len())),
    /// );
    ///
    /// # Ok::<(), Box<dyn std::error::Error>>(())
    /// ```
    #[inline]
    pub fn prefix(&self, haystack: &[u8], span: Span) -> Option<Span> {
        #[cfg(not(feature = "alloc"))]
        {
            unreachable!()
        }
        #[cfg(feature = "alloc")]
        {
            self.pre.prefix(haystack, span)
        }
    }

    /// Returns the heap memory, in bytes, used by the underlying prefilter.
    #[inline]
    pub fn memory_usage(&self) -> usize {
        #[cfg(not(feature = "alloc"))]
        {
            unreachable!()
        }
        #[cfg(feature = "alloc")]
        {
            self.pre.memory_usage()
        }
    }

    /// Return the length of the longest needle
    /// in this Prefilter
    #[inline]
    pub fn max_needle_len(&self) -> usize {
        #[cfg(not(feature = "alloc"))]
        {
            unreachable!()
        }
        #[cfg(feature = "alloc")]
        {
            self.max_needle_len
        }
    }

    /// Implementations might return true here if they believe themselves to
    /// be "fast." The concept of "fast" is deliberately left vague, but in
    /// practice this usually corresponds to whether it's believed that SIMD
    /// will be used.
    ///
    /// Why do we care about this? Well, some prefilter tricks tend to come
    /// with their own bits of overhead, and so might only make sense if we
    /// know that a scan will be *much* faster than the regex engine itself.
    /// Otherwise, the trick may not be worth doing. Whether something is
    /// "much" faster than the regex engine generally boils down to whether
    /// SIMD is used. (But not always. Even a SIMD matcher with a high false
    /// positive rate can become quite slow.)
    ///
    /// Even if this returns true, it is still possible for the prefilter to
    /// be "slow." Remember, prefilters are just heuristics. We can't really
    /// *know* a prefilter will be fast without actually trying the prefilter.
    /// (Which of course we cannot afford to do.)
    #[inline]
    pub fn is_fast(&self) -> bool {
        #[cfg(not(feature = "alloc"))]
        {
            unreachable!()
        }
        #[cfg(feature = "alloc")]
        {
            self.is_fast
        }
    }
}

/// A trait for abstracting over prefilters. Basically, a prefilter is
/// something that do an unanchored *and* an anchored search in a haystack
/// within a given span.
///
/// This exists pretty much only so that we can use prefilters as a trait
/// object (which is what `Prefilter` is). If we ever move off of trait objects
/// and to an enum, then it's likely this trait could be removed.
pub(crate) trait PrefilterI:
    Debug + Send + Sync + RefUnwindSafe + UnwindSafe + 'static
{
    /// Return the name of this prefilter.
    fn name(&self) -> &'static str;

    /// Run this prefilter on `haystack[span.start..end]` and return a matching
    /// span if one exists.
    ///
    /// The span returned is guaranteed to have a start position greater than
    /// or equal to the one given, and an end position less than or equal to
    /// the one given.
    fn find(&self, haystack: &[u8], span: Span) -> Option<Span>;

    /// Returns the span of a prefix of `haystack[span.start..span.end]` if
    /// the prefilter matches.
    ///
    /// The span returned is guaranteed to have a start position equivalent to
    /// the one given, and an end position less than or equal to the one given.
    fn prefix(&self, haystack: &[u8], span: Span) -> Option<Span>;

    /// Returns the heap memory, in bytes, used by the underlying prefilter.
    fn memory_usage(&self) -> usize;

    /// Implementations might return true here if they believe themselves to
    /// be "fast." See [`Prefilter::is_fast`] for more details.
    fn is_fast(&self) -> bool;
}

#[cfg(feature = "alloc")]
impl<P: PrefilterI + ?Sized> PrefilterI for Arc<P> {
    fn name(&self) -> &'static str {
        (**self).name()
    }

    #[cfg_attr(feature = "perf-inline", inline(always))]
    fn find(&self, haystack: &[u8], span: Span) -> Option<Span> {
        (**self).find(haystack, span)
    }

    #[cfg_attr(feature = "perf-inline", inline(always))]
    fn prefix(&self, haystack: &[u8], span: Span) -> Option<Span> {
        (**self).prefix(haystack, span)
    }

    #[cfg_attr(feature = "perf-inline", inline(always))]
    fn memory_usage(&self) -> usize {
        (**self).memory_usage()
    }

    #[cfg_attr(feature = "perf-inline", inline(always))]
    fn is_fast(&self) -> bool {
        (&**self).is_fast()
    }
}

/// A type that encapsulates the selection of a prefilter algorithm from a
/// sequence of needles.
///
/// The existence of this type is a little tricky, because we don't (currently)
/// use it for performing a search. Instead, we really only consume it by
/// converting the underlying prefilter into a trait object, whether that be
/// `dyn PrefilterI` or `dyn Strategy` (for the meta regex engine). In order
/// to avoid re-copying the prefilter selection logic, we isolate it here, and
/// then force anything downstream that wants to convert it to a trait object
/// to do trivial case analysis on it.
///
/// One wonders whether we *should* use an enum instead of a trait object.
/// At time of writing, I chose trait objects based on instinct because 1) I
/// knew I wasn't going to inline anything and 2) there would potentially be
/// many different choices. However, as of time of writing, I haven't actually
/// compared the trait object approach to the enum approach. That probably
/// should be litigated, but I ran out of steam.
///
/// Note that if the `alloc` feature is disabled, then values of this type
/// are (and should) never be constructed. Also, in practice, for any of the
/// prefilters to be selected, you'll need at least one of the `perf-literal-*`
/// features enabled.
#[derive(Clone, Debug)]
pub(crate) enum Choice {
    Memchr(Memchr),
    Memchr2(Memchr2),
    Memchr3(Memchr3),
    Memmem(Memmem),
    Teddy(Teddy),
    ByteSet(ByteSet),
    AhoCorasick(AhoCorasick),
}

impl Choice {
    /// Select what is believed to be the best prefilter algorithm for the
    /// match semantics and sequence of needles given.
    ///
    /// This selection algorithm uses the needles as given without any
    /// modification. For example, if `[bar]` is given, then this doesn't
    /// try to select `memchr` for `b`. Instead, it would select `memmem`
    /// for `bar`. If callers would want `memchr` selected for `[bar]`, then
    /// callers should massages the literals themselves. That is, callers are
    /// responsible for heuristics surrounding which sequence of literals is
    /// best.
    ///
    /// What this selection algorithm does is attempt to use the fastest
    /// prefilter that works for the literals given. So if `[a, b]`, is given,
    /// then `memchr2` is selected.
    ///
    /// Of course, which prefilter is selected is also subject to what
    /// is available. For example, if `alloc` isn't enabled, then
    /// that limits which prefilters can be selected. Similarly, if
    /// `perf-literal-substring` isn't enabled, then nothing from the `memchr`
    /// crate can be returned.
    pub(crate) fn new<B: AsRef<[u8]>>(
        kind: MatchKind,
        needles: &[B],
    ) -> Option<Choice> {
        // An empty set means the regex matches nothing, so no sense in
        // building a prefilter.
        if needles.len() == 0 {
            debug!("prefilter building failed: found empty set of literals");
            return None;
        }
        // If the regex can match the empty string, then the prefilter
        // will by definition match at every position. This is obviously
        // completely ineffective.
        if needles.iter().any(|n| n.as_ref().is_empty()) {
            debug!("prefilter building failed: literals match empty string");
            return None;
        }
        // BREADCRUMBS: Perhaps the literal optimizer should special case
        // sequences of length two or three if the leading bytes of each are
        // "rare"? Or perhaps, if there are two or three total possible leading
        // bytes, regardless of the number of literals, and all are rare...
        // Then well, perhaps we should use memchr2 or memchr3 in those cases?
        if let Some(pre) = Memchr::new(kind, needles) {
            debug!("prefilter built: memchr");
            return Some(Choice::Memchr(pre));
        }
        if let Some(pre) = Memchr2::new(kind, needles) {
            debug!("prefilter built: memchr2");
            return Some(Choice::Memchr2(pre));
        }
        if let Some(pre) = Memchr3::new(kind, needles) {
            debug!("prefilter built: memchr3");
            return Some(Choice::Memchr3(pre));
        }
        if let Some(pre) = Memmem::new(kind, needles) {
            debug!("prefilter built: memmem");
            return Some(Choice::Memmem(pre));
        }
        if let Some(pre) = Teddy::new(kind, needles) {
            debug!("prefilter built: teddy");
            return Some(Choice::Teddy(pre));
        }
        if let Some(pre) = ByteSet::new(kind, needles) {
            debug!("prefilter built: byteset");
            return Some(Choice::ByteSet(pre));
        }
        if let Some(pre) = AhoCorasick::new(kind, needles) {
            debug!("prefilter built: aho-corasick");
            return Some(Choice::AhoCorasick(pre));
        }
        debug!("prefilter building failed: no strategy could be found");
        None
    }
}

/// Extracts all of the prefix literals from the given HIR expressions into a
/// single `Seq`. The literals in the sequence are ordered with respect to the
/// order of the given HIR expressions and consistent with the match semantics
/// given.
///
/// The sequence returned is "optimized." That is, they may be shrunk or even
/// truncated according to heuristics with the intent of making them more
/// useful as a prefilter. (Which translates to both using faster algorithms
/// and minimizing the false positive rate.)
///
/// Note that this erases any connection between the literals and which pattern
/// (or patterns) they came from.
///
/// The match kind given must correspond to the match semantics of the regex
/// that is represented by the HIRs given. The match semantics may change the
/// literal sequence returned.
#[cfg(feature = "syntax")]
pub(crate) fn prefixes<H>(kind: MatchKind, hirs: &[H]) -> literal::Seq
where
    H: core::borrow::Borrow<Hir>,
{
    let mut prefixes = extract(true, kind, hirs);
    debug!(
        "prefixes (len={:?}, exact={:?}) extracted before optimization: {:?}",
        prefixes.len(),
        prefixes.is_exact(),
        prefixes
    );
    match kind {
        MatchKind::All => {
            optimize_all_prefixes(&mut prefixes);
        }
        MatchKind::LeftmostFirst => {
            prefixes.optimize_for_prefix_by_preference();
        }
    }
    debug!(
        "prefixes (len={:?}, exact={:?}) extracted after optimization: {:?}",
        prefixes.len(),
        prefixes.is_exact(),
        prefixes
    );
    prefixes
}

/// Like `prefixes`, but for all suffixes of all matches for the given HIRs.
#[cfg(feature = "syntax")]
pub(crate) fn suffixes<H>(kind: MatchKind, hirs: &[H]) -> literal::Seq
where
    H: core::borrow::Borrow<Hir>,
{
    let mut suffixes = extract(false, kind, hirs);
    debug!(
        "suffixes (len={:?}, exact={:?}) extracted before optimization: {:?}",
        suffixes.len(),
        suffixes.is_exact(),
        suffixes
    );
    optimize_suffixes(&mut suffixes);
    debug!(
        "suffixes (len={:?}, exact={:?}) extracted after optimization: {:?}",
        suffixes.len(),
        suffixes.is_exact(),
        suffixes
    );
    suffixes
}

/// Optimizes a prefix sequence under `MatchKind::All` semantics.
///
/// Sorting can move a shorter exact literal ahead of a longer literal that can
/// still match. If the sequence is already inexact, mark all literals inexact
/// first so pruning cannot flip `is_exact` to true and bypass the poison
/// check. If an all-exact sequence shrinks during optimization, mark the
/// remaining literals inexact afterwards so exact-sequence rescue still works
/// while preserving `Seq::is_exact`'s contract on return.
#[cfg(feature = "syntax")]
fn optimize_all_prefixes(prefixes: &mut literal::Seq) {
    if !prefixes.is_exact() {
        prefixes.make_inexact();
    }
    prefixes.sort();
    prefixes.dedup();
    let orig_len = prefixes.len();
    prefixes.optimize_for_prefix_by_preference();
    if let (Some(orig), Some(new)) = (orig_len, prefixes.len()) {
        if new < orig {
            prefixes.make_inexact();
        }
    }
}

/// Optimizes a suffix sequence by reversing its literals and reusing prefix
/// optimization so truncation steps deduplicate and minimize instead of
/// leaving duplicate trimmed suffixes.
#[cfg(feature = "syntax")]
fn optimize_suffixes(suffixes: &mut literal::Seq) {
    if !suffixes.is_exact() {
        suffixes.make_inexact();
    }
    // `optimize_for_prefix_by_preference` shrinks a 2..=3 byte common prefix
    // to its leading byte when that byte is rare. On reversed suffixes that
    // would reduce a 2..=3 byte common suffix to its last byte, which can stop
    // `ReverseSuffix` from proving no earlier match exists. Handle 2..=3 byte
    // common suffixes directly instead.
    if let Some(lcs_len) =
        suffixes.longest_common_suffix().map(|lcs| lcs.len())
    {
        if lcs_len == 2 || lcs_len == 3 {
            suffixes.sort();
            suffixes.dedup();
            if !suffixes.is_exact()
                || suffixes.len().map_or(false, |len| len > 10)
            {
                suffixes.keep_last_bytes(lcs_len);
                suffixes.dedup();
            }
            return;
        }
    }
    suffixes.reverse_literals();
    optimize_all_prefixes(suffixes);
    suffixes.reverse_literals();
    suffixes.sort();
}

/// Extracts prefix or suffix literals across multiple HIRs while bounding
/// combinatorial expansion (such as case-insensitive patterns) across the set.
#[cfg(feature = "syntax")]
fn extract<H>(prefix: bool, kind: MatchKind, hirs: &[H]) -> literal::Seq
where
    H: core::borrow::Borrow<Hir>,
{
    // Matches `literal::Extractor`'s default `limit_total` and the 4-byte trim
    // length used by `Extractor::union` (Teddy's maximum fingerprint length).
    const LIMIT_TOTAL: usize = 250;
    const COMPACT_LIMIT: usize = 2 * LIMIT_TOTAL;
    const TRIM_LEN: usize = 4;

    if hirs.is_empty() {
        return literal::Seq::empty();
    }
    let mut extractor = literal::Extractor::new();
    extractor.kind(if prefix {
        literal::ExtractKind::Prefix
    } else {
        literal::ExtractKind::Suffix
    });
    if hirs.len() == 1 {
        return extractor.extract(hirs[0].borrow());
    }

    let compact = |seq: &mut literal::Seq| {
        if prefix {
            if let MatchKind::All = kind {
                seq.sort();
            }
            seq.minimize_by_preference();
        } else {
            seq.sort();
            seq.dedup();
        }
    };

    let mut seq = literal::Seq::empty();
    // Only patterns that expand into more than one literal count toward the
    // cross-pattern expansion budget so large sets of plain fixed literals
    // still produce an exact sequence for Aho-Corasick.
    let mut expanded = 0usize;
    let mut trimmed = false;

    for hir in hirs {
        let mut extracted = extractor.extract(hir.borrow());
        let extracted_len = match extracted.len() {
            None => {
                seq.make_infinite();
                break;
            }
            Some(len) => len,
        };
        if extracted.min_literal_len() == Some(0) {
            seq.make_infinite();
            break;
        }
        if trimmed {
            extracted.dedup();
        } else if extracted_len > 1 {
            expanded = expanded.saturating_add(extracted_len);
        }
        if seq.len().map_or(false, |len| len <= LIMIT_TOTAL) {
            seq.union(&mut extracted);
        } else if let Some(lits) = extracted.literals() {
            for lit in lits {
                seq.push(lit.clone());
            }
        }
        let should_trim = !trimmed && expanded > LIMIT_TOTAL;
        let should_compact =
            trimmed && seq.len().map_or(false, |len| len > COMPACT_LIMIT);
        if should_trim || should_compact {
            if should_trim {
                if prefix {
                    seq.keep_first_bytes(TRIM_LEN);
                } else {
                    seq.keep_last_bytes(TRIM_LEN);
                }
                extractor.limit_literal_len(TRIM_LEN);
                trimmed = true;
            }
            compact(&mut seq);
            if seq.len().map_or(false, |len| len > LIMIT_TOTAL) {
                seq.make_infinite();
                break;
            }
        }
    }
    if trimmed && seq.len().map_or(false, |len| len > LIMIT_TOTAL) {
        compact(&mut seq);
        if seq.len().map_or(false, |len| len > LIMIT_TOTAL) {
            seq.make_infinite();
        }
    }
    if !prefix && trimmed {
        seq.sort();
    }
    seq.dedup();
    seq
}

#[cfg(all(test, feature = "syntax"))]
mod tests {
    use alloc::{collections::BTreeSet, format, string::String, vec::Vec};

    use crate::util::syntax;

    use super::*;

    fn parse_many<S: AsRef<str>>(
        patterns: &[S],
        case_insensitive: bool,
    ) -> Vec<Hir> {
        let config = syntax::Config::new()
            .utf8(false)
            .unicode(false)
            .case_insensitive(case_insensitive);
        patterns
            .iter()
            .map(|p| syntax::parse_with(p.as_ref(), &config).unwrap())
            .collect()
    }

    fn assert_unique(seq: &literal::Seq) {
        let lits = seq.literals().expect("expected finite literal seq");
        let unique: BTreeSet<&[u8]> =
            lits.iter().map(|l| l.as_bytes()).collect();
        assert_eq!(
            lits.len(),
            unique.len(),
            "expected no duplicate literals in {seq:?}",
        );
    }

    fn distinct_name(mut n: usize) -> String {
        let mut s = String::with_capacity(6);
        for _ in 0..6 {
            s.push((b'a' + (n % 26) as u8) as char);
            n /= 26;
        }
        s
    }

    // Regression test for https://github.com/rust-lang/regex/issues/1310.
    // A set of case-insensitive patterns sharing a prefix used to expand each
    // pattern independently up to Extractor's limit_total and union them
    // without bound (e.g. 128 * N literals for N patterns).
    #[test]
    fn prefixes_case_insensitive_shared_prefix_bounded() {
        let pats: Vec<String> =
            (0..50).map(|i| format!(r"domain{}\.com$", i)).collect();
        let hirs = parse_many(&pats, true);

        for kind in [MatchKind::All, MatchKind::LeftmostFirst] {
            let seq = prefixes(kind, &hirs);
            let len = seq.len().expect("shared 4-byte prefix stays finite");
            assert!(
                len <= 64,
                "expected bounded prefixes for {kind:?}, got {len}"
            );
            assert!(seq.literals().unwrap().iter().all(|l| l.len() == 4));
        }
    }

    #[test]
    fn prefixes_case_insensitive_distinct_gives_up() {
        let pats: Vec<String> = (0..50)
            .map(|i| format!(r"{}\.com$", distinct_name(i * 997)))
            .collect();
        let hirs = parse_many(&pats, true);

        for kind in [MatchKind::All, MatchKind::LeftmostFirst] {
            let seq = prefixes(kind, &hirs);
            assert!(
                !seq.is_finite(),
                "expected infinite seq for distinct CI set ({kind:?}), got {:?}",
                seq.len()
            );
        }
    }

    #[test]
    fn prefixes_case_insensitive_short_exact_bounded() {
        // Each pattern yields 2^6 = 64 *exact* literals on its own.
        let shared: Vec<String> =
            (0..50).map(|i| format!(r"abcdef{}$", i)).collect();
        let hirs = parse_many(&shared, true);
        for kind in [MatchKind::All, MatchKind::LeftmostFirst] {
            let seq = prefixes(kind, &hirs);
            let len = seq.len().expect("shared 4-byte prefix stays finite");
            assert!(
                len <= 64,
                "expected bounded prefixes for short exact CI ({kind:?}), got {len}"
            );
        }

        let distinct: Vec<String> =
            (0..50).map(|i| format!(r"{}$", distinct_name(i * 997))).collect();
        let hirs = parse_many(&distinct, true);
        for kind in [MatchKind::All, MatchKind::LeftmostFirst] {
            let seq = prefixes(kind, &hirs);
            assert!(
                !seq.is_finite(),
                "expected infinite seq for distinct short exact CI ({kind:?}), got {:?}",
                seq.len()
            );
        }
    }

    #[test]
    fn suffixes_case_insensitive_bounded() {
        let shared: Vec<String> =
            (0..50).map(|i| format!(r".*domain{}\.com", i)).collect();
        let hirs = parse_many(&shared, true);
        for kind in [MatchKind::All, MatchKind::LeftmostFirst] {
            let seq = suffixes(kind, &hirs);
            assert!(
                seq.len().map_or(true, |len| len <= 64),
                "expected bounded suffixes for {kind:?}, got {:?}",
                seq.len()
            );
        }

        let distinct: Vec<String> = (0..50)
            .map(|i| format!(r".*{}", distinct_name(i * 997)))
            .collect();
        let hirs = parse_many(&distinct, true);
        for kind in [MatchKind::All, MatchKind::LeftmostFirst] {
            let seq = suffixes(kind, &hirs);
            assert!(
                !seq.is_finite(),
                "expected infinite suffixes for distinct CI ({kind:?}), got {:?}",
                seq.len()
            );
        }
    }

    #[test]
    fn prefixes_case_sensitive_large_exact_preserved() {
        let pats: Vec<String> = (0..500)
            .map(|i| format!(r"{}\.com", distinct_name(i * 997)))
            .collect();
        let hirs = parse_many(&pats, false);
        let seq = prefixes(MatchKind::All, &hirs);
        assert_eq!(Some(500), seq.len());
        assert!(seq.is_exact());
    }

    #[test]
    fn prefixes_case_insensitive_small_alternation_kept() {
        let pats: Vec<String> = [
            "Sherlock", "Holmes", "Watson", "Irene", "Adler", "John", "Baker",
        ]
        .iter()
        .map(|s| String::from(*s))
        .collect();
        let hirs = parse_many(&pats, true);
        for kind in [MatchKind::All, MatchKind::LeftmostFirst] {
            let seq = prefixes(kind, &hirs);
            let len = seq.len().expect("small CI set should stay finite");
            assert!(len > 0 && len <= 64, "unexpected len {len} for {kind:?}");
        }
    }

    #[test]
    fn prefixes_case_insensitive_single_pattern_all_optimized() {
        let hirs = parse_many(&[String::from(r"domain0\.com$")], true);
        let seq = prefixes(MatchKind::All, &hirs);
        assert_eq!(Some(16), seq.len());
    }

    #[test]
    fn prefixes_case_sensitive_shared_prefix_optimized() {
        let pats: Vec<String> =
            (0..100).map(|i| format!(r"domain{}\.com", i)).collect();
        let hirs = parse_many(&pats, false);
        let seq = prefixes(MatchKind::All, &hirs);
        assert_eq!(Some(1), seq.len());
        assert_eq!(b"domain", seq.literals().unwrap()[0].as_bytes());
    }

    #[test]
    fn prefixes_short_circuit_on_infinite() {
        let mut pats = Vec::with_capacity(51);
        pats.push(String::from(".*"));
        for i in 0..50 {
            pats.push(format!(r"domain{}\.com", i));
        }
        let hirs = parse_many(&pats, true);
        assert!(!prefixes(MatchKind::All, &hirs).is_finite());
        assert!(!prefixes(MatchKind::LeftmostFirst, &hirs).is_finite());
    }

    #[cfg(feature = "unicode-case")]
    #[test]
    fn prefixes_unicode_case_insensitive_bounded() {
        let config = syntax::Config::new().case_insensitive(true);
        let hirs: Vec<Hir> = (0..50)
            .map(|i| {
                syntax::parse_with(&format!(r"straße{}\.de$", i), &config)
                    .unwrap()
            })
            .collect();
        for kind in [MatchKind::All, MatchKind::LeftmostFirst] {
            let seq = prefixes(kind, &hirs);
            let len = seq.len().expect("shared Unicode prefix stays finite");
            assert!(
                len <= 64,
                "expected bounded Unicode CI prefixes ({kind:?}), got {len}"
            );
        }
    }

    #[test]
    fn prefixes_all_no_poison_bypass_or_false_exact() {
        for pats in
            [&[r" foo.*", r" $"][..], &[r"ex.*", r"e$"][..], &[r"ex.*|e$"][..]]
        {
            let hirs = parse_many(pats, false);
            let seq = prefixes(MatchKind::All, &hirs);
            assert!(
                !seq.is_finite(),
                "expected poison check to reject {pats:?}, got {seq:?}",
            );
        }

        for pats in [&[r"foobar.*", r"foo"][..], &[r"samwise", r"sam"][..]] {
            let hirs = parse_many(pats, false);
            let seq = prefixes(MatchKind::All, &hirs);
            assert!(seq.is_finite(), "expected finite seq for {pats:?}");
            assert!(
                !seq.is_exact(),
                "expected inexact seq for {pats:?}, got {seq:?}",
            );
        }

        // Large all-exact sets with overlapping prefixes (like "car" and
        // "carpet") must retain their finite prefilter while marking the
        // pruned sequence inexact.
        let mut pats: Vec<String> = (0..498)
            .map(|i| format!(r"{}\.com", distinct_name(i * 997)))
            .collect();
        pats.push(String::from("car"));
        pats.push(String::from("carpet"));
        let hirs = parse_many(&pats, false);
        let seq = prefixes(MatchKind::All, &hirs);
        assert_eq!(Some(499), seq.len());
        assert!(!seq.is_exact());
    }

    #[test]
    fn suffixes_all_deduplicated_and_bounded() {
        // Basic duplicate suffix deduplication across patterns.
        let dup_hirs =
            parse_many(&["a.*foo", "b.*bar", "c.*foo", "d.*bar"], false);
        let dup_seq = suffixes(MatchKind::All, &dup_hirs);
        assert_eq!(Some(2), dup_seq.len());
        assert_unique(&dup_seq);

        // Single CI pattern should not collapse to 128 duplicate 1-byte
        // literals.
        let single_ci = parse_many(&[r".*domain0\.com"], true);
        for kind in [MatchKind::All, MatchKind::LeftmostFirst] {
            let seq = suffixes(kind, &single_ci);
            let len = seq.len().expect("single CI suffix stays finite");
            assert!(len <= 64, "expected <= 64 for {kind:?}, got {len}");
            assert_unique(&seq);
            assert!(
                seq.min_literal_len().map_or(false, |min| min >= 4),
                "expected >= 4-byte suffixes for {kind:?}, got {seq:?}",
            );
        }

        // 4 CI patterns (expanded = 128 <= 250) must stay bounded with no
        // duplicates.
        let four_ci = parse_many(
            &[r".*ab0\.com", r".*cd1\.com", r".*ef2\.com", r".*gh3\.com"],
            true,
        );
        for kind in [MatchKind::All, MatchKind::LeftmostFirst] {
            let seq = suffixes(kind, &four_ci);
            assert_eq!(Some(8), seq.len());
            assert_unique(&seq);
            assert_eq!(Some(4), seq.min_literal_len());
        }

        // 12 case-sensitive patterns sharing two 4-byte suffixes.
        let mut twelve = Vec::with_capacity(12);
        for i in 1..=6 {
            twelve.push(format!("a.*0{i}_com"));
        }
        for i in 1..=6 {
            twelve.push(format!("b.*0{i}_org"));
        }
        let twelve_hirs = parse_many(&twelve, false);
        for kind in [MatchKind::All, MatchKind::LeftmostFirst] {
            let seq = suffixes(kind, &twelve_hirs);
            assert_eq!(Some(2), seq.len());
            assert_unique(&seq);
            let bytes: Vec<&[u8]> =
                seq.literals().unwrap().iter().map(|l| l.as_bytes()).collect();
            assert_eq!(alloc::vec![&b"_com"[..], &b"_org"[..]], bytes);
        }

        // 70 patterns sharing two suffixes must not crush to 70 1-byte
        // duplicates.
        let mut seventy = Vec::with_capacity(70);
        for i in 0..35 {
            seventy.push(format!("a.*{i:02}_com"));
            seventy.push(format!("b.*{i:02}_org"));
        }
        let seventy_hirs = parse_many(&seventy, false);
        for kind in [MatchKind::All, MatchKind::LeftmostFirst] {
            let seq = suffixes(kind, &seventy_hirs);
            assert_eq!(Some(2), seq.len());
            assert_unique(&seq);
            let bytes: Vec<&[u8]> =
                seq.literals().unwrap().iter().map(|l| l.as_bytes()).collect();
            assert_eq!(alloc::vec![&b"_com"[..], &b"_org"[..]], bytes);
        }

        // 9 CI TLDs (72 distinct 4-byte suffixes): never duplicate 1-byte
        // literals, and poisonous last bytes (like 't' in .net) go infinite.
        let nine_poison = parse_many(
            &[
                r".*\.com", r".*\.org", r".*\.net", r".*\.edu", r".*\.gov",
                r".*\.mil", r".*\.biz", r".*\.int", r".*\.dev",
            ],
            true,
        );
        assert!(!suffixes(MatchKind::All, &nine_poison).is_finite());

        let nine_clean = parse_many(
            &[
                r".*\.com", r".*\.org", r".*\.edu", r".*\.gov", r".*\.mil",
                r".*\.biz", r".*\.dev", r".*\.app", r".*\.xyz",
            ],
            true,
        );
        let seq = suffixes(MatchKind::All, &nine_clean);
        assert!(seq.len().map_or(true, |len| len <= 64));
        if seq.is_finite() {
            assert_unique(&seq);
        }

        // Poison check and exactness contract for suffixes too.
        let poison_hirs = parse_many(&[r".*foo ", r"^ $"], false);
        assert!(!suffixes(MatchKind::All, &poison_hirs).is_finite());

        let overlap_hirs = parse_many(&["samwise", "wise"], false);
        let overlap_seq = suffixes(MatchKind::All, &overlap_hirs);
        assert!(overlap_seq.is_finite());
        assert!(!overlap_seq.is_exact());

        // A 2..=3 byte common suffix ending in a rare byte must not be shrunk
        // to its single trailing byte (which would weaken `ReverseSuffix`).
        let rare_lcs = parse_many(&[r"[a-zZ]+(?:foo|bar)XYZ"], false);
        let seq = suffixes(MatchKind::LeftmostFirst, &rare_lcs);
        assert_eq!(Some(&b"XYZ"[..]), seq.longest_common_suffix());
    }

    #[test]
    fn extract_short_circuits_on_empty_match() {
        for empty in [r"", r"^", r"$", r"a*", r"a?"] {
            let mut pats = Vec::with_capacity(65);
            pats.push(String::from(empty));
            for i in 0..64 {
                pats.push(format!(r"domain{i}\.com"));
            }
            let hirs = parse_many(&pats, true);
            for kind in [MatchKind::All, MatchKind::LeftmostFirst] {
                assert!(!prefixes(kind, &hirs).is_finite());
                assert!(!suffixes(kind, &hirs).is_finite());
            }
        }
    }

    #[test]
    fn prefixes_amortized_compaction_near_limit() {
        // 15 distinct 4-byte CI prefixes yield 15 * 16 = 240 unique trimmed
        // literals (just below LIMIT_TOTAL = 250). Repeating them many times
        // must stay finite in `extract` without per-iteration compaction
        // thrashing.
        let mut pats = Vec::with_capacity(300);
        for rep in 0..20 {
            for p in 0..15 {
                pats.push(format!(r"{}{}\.com$", distinct_name(p * 997), rep));
            }
        }
        let hirs = parse_many(&pats, true);
        for kind in [MatchKind::All, MatchKind::LeftmostFirst] {
            let seq = extract(true, kind, &hirs);
            assert_eq!(Some(240), seq.len());
            assert_unique(&seq);
        }

        // Adding a 16th distinct 4-byte CI prefix yields 256 unique trimmed
        // literals (> LIMIT_TOTAL = 250, <= COMPACT_LIMIT = 500), so post-loop
        // compaction must still turn the sequence infinite.
        let over: Vec<String> = (0..16)
            .map(|p| format!(r"{}\.com$", distinct_name(p * 997)))
            .collect();
        let over_hirs = parse_many(&over, true);
        for kind in [MatchKind::All, MatchKind::LeftmostFirst] {
            assert!(!extract(true, kind, &over_hirs).is_finite());
        }
    }

    #[cfg(all(feature = "meta", not(miri)))]
    #[test]
    fn meta_case_insensitive_set_matches_correctly() {
        use crate::{meta, Input, PatternID, PatternSet};

        let pats: Vec<String> =
            (0..50).map(|i| format!(r"domain{}\.com$", i)).collect();
        let re = meta::Builder::new()
            .configure(meta::Config::new().match_kind(MatchKind::All))
            .syntax(
                syntax::Config::new().unicode(false).case_insensitive(true),
            )
            .build_many(&pats)
            .unwrap();
        let mut patset = PatternSet::new(re.pattern_len());
        re.which_overlapping_matches(
            &Input::new("sub.DoMaIn42.CoM"),
            &mut patset,
        );
        assert!(patset.contains(PatternID::must(42)));
        assert_eq!(1, patset.len());
        assert!(!re.is_match("sub.DoMaIn42.CoM/extra"));

        let unanchored: Vec<String> =
            (0..50).map(|i| format!(r"domain{}\.com", i)).collect();
        let re = meta::Builder::new()
            .configure(meta::Config::new().match_kind(MatchKind::All))
            .syntax(
                syntax::Config::new().unicode(false).case_insensitive(true),
            )
            .build_many(&unanchored)
            .unwrap();
        let mut patset = PatternSet::new(re.pattern_len());
        re.which_overlapping_matches(
            &Input::new("xx DOMAIN7.com yy"),
            &mut patset,
        );
        assert!(patset.contains(PatternID::must(7)));
        assert_eq!(1, patset.len());
        assert!(!re.is_match("xx DOMAIN999.com yy"));

        let overlap = meta::Builder::new()
            .configure(meta::Config::new().match_kind(MatchKind::All))
            .build_many(&["samwise", "sam"])
            .unwrap();
        let mut patset = PatternSet::new(overlap.pattern_len());
        overlap.which_overlapping_matches(
            &Input::new("hello samwise"),
            &mut patset,
        );
        assert!(patset.contains(PatternID::must(0)));
        assert!(patset.contains(PatternID::must(1)));
    }
}
