# MODULE REGISTRATION DESIGN — DRAFT

**Status:** Oct-27-2026 Design discussion draft. NO CODE CHANGES YET.

**Altitude:** strong guidance for a human+AI pairing, deliberately *not* a
full detailed design — enough to steer, leaving most design decisions to the
implementer.

**Scope:** How GPSBabel discovers, registers, describes, and lifecycle-manages
formats (`Vecs`) and filters (`FilterVecs`). Not the data model itself.

**Provenance:** Captured conversation between Robert Lipe and an AI pair,
late in the Qt → real-C++23 migration, while `vecs.cc` was identified as
the file that most prominently displays our C heritage.

---

## 1. Background: where we are

The core has shed QtCore (`QString`, `QDateTime`, `QJson` → `std::string_view`,
`std::chrono`, `gb::string`/`gbtypes.h`). Formats and filters are already
classes deriving from `Format` / `Filter` with virtual methods — the old
table-of-function-pointers (`ff_vecs_t` era) is gone. What remains is the
*registration* system, and it still wears its C/UNIX `cdevsw`/`bdevsw`
cigar smoke proudly: parallel arrays, function pointers chosen by absence,
slot-zero conventions, and a pimpl that exists mostly to hold a mirror list
of instances.

We began a migration of the original formats onto the `fmtfactory<FooFormat>`
scheme years ago; it was slug work with no huge payoff, so it was abandoned
half-finished (~12 of ~55 formats are "dynamic", the rest are legacy
singletons).

## 2. Inventory: what's weird today (no changes made, just the tour)

Reference: `vecs.h` (161 lines), `vecs.cc` (1174), `filter_vecs.h` (108),
`filter_vecs.cc` (437), consumers in `main.cc`.

1. **Dual-mode entries encoded by absence.** Each `vecs_t` row is either a
   pre-built singleton (`Format* vec`) *or* a factory (`FormatFactory`);
   `nullptr` in the first slot means "read the sixth slot". Every consumer
   branches: `(vec.factory != nullptr) ? vec.factory("") : vec.vec`
   (×6 in `vecs.cc`, ×6 in `filter_vecs.cc`), plus seven `isDynamic()`
   sites in `main.cc` where `run_reader`/`run_writer` each carry an
   if/else with near-identical arms (create+init+run+exit+delete vs.
   just run), repeated a third time in the realtime path.

2. **`Impl` is a mirror database.** ~42 member instances
   (`vecs.cc:101-141`) hand-duplicating table rows, with a comment
   (`vecs.cc:94-100`) confessing it exists to dodge static-initialization
   order fiasco. Adding a format = edit two parallel structures, plus
   another `#include` of a format header into `vecs.cc` (~45 today, purely
   to instantiate).

3. **Positional rows with sentinel `nullptr`s.**
   `{ &gpx_fmt, "gpx", "GPX XML", "gpx", nullptr }`
    — no field names, nothing stops a desc/extensions swap from compiling.

4. **Index-0 magic: the xcsv snowflake.** "XCSV must be the first entry."
   `vec_list.at(0)` is dereferenced in `find_vec` (`vecs.cc:727`) and three
   times in `sort_and_unify_vecs` (825/827/871), guarded by asserts that
   re-verify the name *and* that
   `get_args()->at(0).helpstring == "Full path to XCSV style file"`.
   The style list is a side channel that
   borrows entry 0's factory. Cause: xcsv styles historically appeared from
   files on disk; now from `kBuiltinStyles[]` (`vecs.cc:758`). We synthesize
   `vecs` entries for them so they appear in `-h`, help, and CLI arguments,
   and the combined list is made to *look* sorted. Filters have no dynamic
   scheme like this.

5. **Class metadata requires building an instance.** `sort_and_unify_vecs`
   calls `factory("")` just to read `get_type()`/`get_cap()`/`get_args()`,
   then `delete`s it (twice for xcsv). Verified across every format header:
   `get_type()` and `get_cap()` are compile-time constants per class
   (`ff_type_file`, `FF_CAP_RW_ALL`, …). They are per-class metadata
   masquerading as per-instance queries.

6. **`FilterVecs` is a photocopy.** Same `info_t` wrapper with its own
   `isDynamic()`, same ternaries, same init/exit/validate/disp shapes. Its
   `Impl` exists to hold exactly one legacy singleton (`stack`), so an
   entire pimpl+singleton architecture exists for one filter.

7. **Why the singletons exist.** `arglist_t.argval` points at *instance
   member* `Option` objects (e.g. `gpx.cc:501-509`), so option state lives
   on instances: `init_vecs` resets at startup, `exit_vecs` walks only the
   legacy ones. The lifecycle difference ("born at startup" vs "born per
   run") is the only real difference between the two modes — and its most
   visible scar is the comment *"reinitialize xcsv in case two formats that
   use xcsv were given."*

## 3. Design directions considered

- **(A) Self-registration.** Each `fooformat.cc` self-describes and
  registers itself; `vecs.cc` shrinks to lookup/validate/disp. Presence or
  absence of a format sits right next to its code → patching and special
  builds get easier. **This is the direction we're drawn to.**
- **(B) Finish the factory migration.** Make every row
  `fmtfactory<FooFormat>()`, one uniform data table, no legacy singletons.
  Honest work, modest payoff — essentially "complete the abandoned
  migration", and it keeps `vecs.cc` as a central list that every format
  addition must touch.
- **(C) Hybrid** — B's static metadata + a shared
  `ModuleRegistry<T>`-style mechanism that both `Vecs` and `FilterVecs`
  view. Largely subsumed by A + the filter scope decision below.

Build check relevant to (A): `${SOURCES}` goes directly into
`target_sources(gpsbabel PRIVATE ...)` — formats are *not* archive members —
so the classic "linker drops unreferenced object files and silently loses
registrations" trap does not apply to us as currently built. That must
remain a stated invariant (or be handled with explicit registration anchors)
if the build ever moves formats into a static library.

## 4. Sketch of the target (as discussed; not implemented)

### 4.1 Registration, per file
Each format/filter source file owns its registration — one line/macro near
the code, declaring name, description, extensions/parent (formats),
capability and option metadata, and a creator:

```cpp
// gpx.cc — hypothetical spelling, to be bikeshed
REGISTER_FORMAT(GpxFormat, {
  .name        = "gpx",
  .desc        = "GPX XML",
  .extensions  = "gpx",
});
```

CMake already lists each format's sources, so per-format presence/absence
(including `#if SHAPELIB_ENABLED`, `#if FILTERS_ENABLED`,
`MINIMAL_FILTERS`-style variation) is controlled in the file that owns the
format. The registry and `vecs.cc` lose the 45 includes and the `Impl`
mirror list entirely.

### 4.2 The registry
- A single registry for **both** formats and filters (they look similar
  because of shared DNA; they stay *distinct types* — formats read/write
  GPS data via file or protocol, filters make a pass over the dataset and
  hand it to the next stage). One shared mechanism, two typed views; do not
  unify the semantics.
- Hash-map lookup by name (`std::unordered_map` or sorted `std::vector` +
  `std::lower_bound` — essentially free now that we're post-C) replaces
  linear scans and, critically, **replaces the slot-zero convention**:
  xcsv is found by *name*, not by being `vec_list[0]`. That takes the
  sharp edges off (A): no ordering invariant to defend, no asserts about
  arg-position-0 helpstrings.
- **SIOF decree:** every module's registration runs during static
  init; the registry container is a function-local static (or otherwise
  constructed before first use), and a single explicit
  `registry.lock()`/`init` phase is called once at startup — before any
  real work — which also runs each module's `FooInit()`-equivalent exactly
  once. Nothing twinkles in or out at runtime. Formats are constructed on
  demand after that point only.

### 4.3 xcsv styles
Styles remain dynamically-created xcsv instances (from `kBuiltinStyles[]`;
on-disk discovery is gone but may return someday), but they register as
first-class *entries* — name, `parent = "xcsv"`, style file — rather than
borrowing entry 0's factory. `find_vec`, `sort_and_unify_vecs`, and the
asserts at 825/832 collapse: styles are just rows whose creator returns an
`XcsvFormat` preconfigured with `xcsv_setup_internal_style(...)`.

### 4.4 Metadata without instances
`name`, `desc`, `extensions`, `parent`, `type`, `cap` become static
(per-class or per-registration constants). `-h`, `-i?`/`-o?`, `disp_*`,
`validate_*`, and the docs generation stop constructing throwaway
instances; `arginfo_t` already strips `argval`, confirming display
metadata doesn't need live `Option` bindings.

### 4.5 One lifecycle path in `main.cc`
An RAII session object (the thing `fmtinfo_t`/`fltinfo_t` want to be):
constructor = create + `init_vec` + `prepare_format`; destructor =
`exit_vec` + destroy. The seven `isDynamic()` branches and the duplicated
arms of `run_reader`/`run_writer`/realtime/filter-run collapse to one
path each. Filters get the identical treatment, killing `FilterVecs`'s
singleton-pimpl and its photocopy methods.

### 4.6 The premise, stated plainly

Reverse the existing Meyers singleton: today `Vecs::Instance()` hands out a
*descriptive* table, pre-populated from instances that the singleton itself
constructs. Under registration the same function-local-static trick is
turned inside out, and the modules become **instructive** rather than merely
descriptive — each `foo.cc` gets a file-scope static registrant whose
constructor calls into `registry()` and announces itself. By `main()`, the
table is fully populated and, importantly, *nothing else has happened yet*.

- **The accessor is a function-local static, never a namespace-scope
  `std::vector`.** Cross-TU static-init order is unspecified; a global
  container can be constructed *after* a registrant in another TU fires.
  `registry()` returning a Meyers function-local static is guaranteed
  constructed on first use. (This is not even a new idiom here —
  `Vecs::Instance()` already does it.)
- **What is registered is a descriptor, not a live instance.** Name, desc,
  extensions, parent, type, caps, and one generated creator. The descriptor
  is pure, trivially-initializable, largely `constexpr`-able data, so the
  only code running during static init is a `push_back` of a constant.
  Instances, `Option` bindings, and real constructors stay after `main()`.
  Consequence: the old SIOF hazard (format ctors touching a static vec) was
  about *instances running code pre-main*; with no pre-main instances, the
  hazard largely evaporates on its own.
- **Registration order is link order, therefore order must not matter.**
  This is precisely why xcsv is found *by name* and not by slot: name
  lookup is what makes the static-registrant premise safe.
- **Seal it.** After the one-time startup init, flip a flag; any late
  registration or duplicate name → `gbFatal`. That makes the table
  const-in-spirit *and* mechanically enforced. We are few devs left and
  gentlemen's agreements mostly suffice, but accidents happen, and this is
  a cheap net.

**What we are and aren't fixing.** The enemy is not function pointers; each
descriptor still carries one (the creator). The enemy is hand-initialized
parallel structs — text arrays living apart from the code they describe, and
positional function-pointer slots where "is that null in the 11th field or
the 9th? lemme count…" is the reader's burden. We're deleting the *table*,
not type erasure.

### 4.7 Options: descriptive static, binding per-instance

`arglist_t` is already almost const (`defs.h:861`): six of its seven fields
are `const char*` — string literals in practice — and exactly one is
dynamic:

```cpp
struct arglist_t {
  const char* argstring;  const char* helpstring;  const char* defaultvalue;
  uint32_t    argtype;    const char* minvalue;    const char* maxvalue;
  Option*     argval;     // ← the only per-instance member
};
```

So the option table splits along a seam that already exists:

- **Descriptive half (everything but argval)** is constant data and moves
  into the descriptor, constexpr-able alongside name/desc/extensions.
  This is the payoff: arginfo_t and its copy loops
  (sort_and_unify_vecs:810-815,859-868, validate_vec) disappear, and
  -h, -i?/-o?, disp_v3, and the docs generator read pure data with
  no throwaway instance.
- **Binding half (argval)** is inherently per-instance and stays on the
  instance.

Bind by name, never by position. The descriptor names each spec
("snlen"); the instance supplies the live `Option` for that name
(`["snlen"] -> snlen`, via a per-instance map built from the spec list). If
the binding instead walked two parallel arrays in lockstep, we would have
reinstated the positional telephone game one level down — "is that the 9th
Option or the 11th?". With name keys, reordering the spec table is
harmless. (C++26 reflection can later erase even the manual bind.)

**Why not make the Option objects static too, so the whole table is
const?** Because the _same format class is legitimately instantiated more
than once per process, with different option values_ — not threaded, not
reentrant, but plainly not const across invocations:

gpsbabel -i csv -f in.csv -O gpx,gpxver=1.1 -F file1 -O gpx,gpxver=1.0 -F file2

Two `GpxFormat` instances, two `gpxver` values, one process. Hoisting
options to statics would either forbid this or quietly cross-talk the two
invocations. The const/instance split is precisely what lets the spec table
be shared while each invocation keeps private option state.

**On `std::variant` for `argval`.** Attractive: the `Option*` hierarchy
forces `assign_option`/`validate_args` into `dynamic_cast` ladders
(OptionInt/OptionDouble/OptionBool/OptionString) that mostly re-derive what
`argtype` already states. A variant of the bound values — or simply
dispatching on `argtype` — would delete that ladder. Caveats: the binding
must reference the instance's storage (so a variant of references, or a
`variant<OptionInt*, OptionDouble*, …>`, is still per-instance), and the
`Option` classes currently carry the defaulted/isSet state the CLI
depends on, which any variant scheme must also carry. Recommended for now:
keep Option (smallest diff) but let argtype drive dispatch instead of
RTTI; treat a variant-based binding as a follow-on once the registry lands.

**Two special cases to give a home:**

**1.** xcsv style entries deliberately drop the first argument ("Full path to
   XCSV style file") from help (`sort_and_unify_vecs:861-867`). With a
   shared spec table that becomes a flag/marker on the spec, not a
   positional drop.

**2.** 'validate_args' type-vs-binding consistency check legitimately wants a
   live instance; it survives as an assertion at bind time rather than a
   re-derivation.

## 5. Guardrails (from AGENTS.md and the discussion)

- **Golden files are sacred.** `testo.d/serialization.test` runs every
  `--help`-like/`-i?`/`-o?` output that walks these tables and diffs
  against golden copies — output must stay **byte-identical**. This is our
  primary safety net for this refactor, and we feel good about it.
- Zero warnings (`-Wall -Wextra -Werror`); no Qt in core/CLI; no trailing
  whitespace; designated initializers for `arglist_t` (it stays a strict
  aggregate).
- `./testo` full suite (~1m22s) after each step; `ctest -R test_gbtypes`
  for core types; `./vtesto` for the long torture pass before landing.
- `reference/` untouched, obviously.

## 6. Risks / open questions

1. **Hidden per-process static state in "legacy" formats.** The audit
   candidates flagged in discussion: `garmin` (jeeps has piles of
   file-scope state), `lowranceusr.cc`, filters `kalman.cc` /
   `resample.cc` (both have file-scope statics). Making *every* module
   per-run-instantiated is the prerequisite for deleting the mode branch
   for good; the test suite should pop exceptions quickly if a format
   secretly assumes an immortal singleton. Garmin/jeeps may need to stay
   process-lifetime by decree rather than by accident.
2. **Special builds.** `#if SHAPELIB_ENABLED` entries, `FILTERS_ENABLED`,
   `MINIMAL_FILTERS`: registration must respect the same conditionals so
   absence is decided in one place (the format's file + its CMake entry).
3. **xmldoc.** Format presence/absence will sit with the code, but
   documentation entries (`xmldoc/`) remain a second place to touch —
   accepted cost, noted for later tooling (a consistency check script
   would be cheap).
4. **Ordering.** `disp_formats` sorts alphabetically for display already,
   so registration order should stop mattering once xcsv is found by name.
   Verify nothing else depends on table order (GUI consumers included).
5. **Self-registration link hygiene.** If formats ever move into a static
   lib, self-registration silently loses members. Either keep
   `target_sources(...)` direct, or give each file an anchor symbol the
   registry references. Document whichever we choose.
6. **Scope discipline.** We explicitly agreed *not* to spawn a giant
   mechanical migration tree in one shot. Small steps, golden tests green
   after each.

## 7. Suggested phasing (for human+AI pairing on this doc)

1. **Lift metadata to static/registration-time constants** — no behavior
   change; `sort_and_unify_vecs`/`disp_*` stop constructing throwaways.
   Golden tests prove it.
2. **Name-lookup for xcsv + first-class style entries** — deletes the
   slot-zero asserts and the `at(0)` sites.
3. **Introduce the registry (formats only), dual-run against the old
   table** — old table stays authoritative until `diff` of all
   `serialization.test` outputs is empty; then delete `Impl`'s mirror list.
4. **RAII session in `main.cc`** — collapse the `isDynamic` branches.
5. **Bring filters onto the same registry/mechanism** — delete
   `FilterVecs`'s photocopy machinery and its one-member `Impl`.
6. **Audit & convert remaining legacy singletons** (jeeps/state checks
   first) — or decree them process-lifetime and encode that in the
   registration.

Each step independently shippable; `./testo` + `testo.d/serialization.test`
green between steps.

## 8. Deliberately out of scope

- The waypoint/route/track data model (see theory-of-ops elsewhere).
- Redesigning the Option classes themselves. The descriptive half of
arglist_t — the const spec table of §4.7 — is pulled into scope here;
only the mutable binding machinery stays a separate project.
- Restoring on-disk xcsv style discovery. That's sailed as part of the Qt migration

(This section was revised in-place when §4.7 pulled the descriptive half
of arglist_t into scope. If this list and §4 ever disagree again, trust §4
and fix this list.)
