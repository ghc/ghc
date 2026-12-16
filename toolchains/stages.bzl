load("@prelude//transitions:utils.bzl", "transition_utils")

# Bootstrapping stages. A target is built by the GHC of its stage, which
# is the `ghc_stage` constraint of its configuration (see BUCK).

# stage0 is the bootstrap GHC: the one `cabal buck2` was run with. The GHC
# of stage N (N > 0) is the GHC built at stage N-1.
STAGES = ["stage0", "stage1", "stage2"]

# The build mode of a stage's targets, as `[ghc] <stage>` in .buckconfig says
# (or -c ghc.<stage>=...), else as here: a comma-separated list of dev or opt,
# optionally static or shared (else the build mode's default linking), and
# optionally prof. It is that of the targets that are built for the stage by
# a transition to it (a compiler of the next stage, say), and of those of a
# package of the stage alone. What is built at stage0 by being named on the
# command line has the command line's modes (-m).
#
# prof and shared together link profiled programs dynamically, which needs
# the Haskell toolchain's profiled_shared. Only the toolchains of stage1 and
# later have that (see BUCK), so stage0 can't have both modes.
_DEFAULT_STAGE_MODES = {
    "stage0": "opt, static",
    "stage1": "opt, shared",
    "stage2": "dev, shared",
}

_MODES = {
    "dev": "root//buck2/constraints:dev",
    "opt": "root//buck2/constraints:opt",
    "prof": "root//buck2/constraints:prof",
    "shared": "root//buck2/constraints:shared",
    "static": "root//buck2/constraints:static",
}

def stage_modes(stage):
    """The constraints of the build mode of `stage`'s targets."""
    config = read_root_config("ghc", stage, _DEFAULT_STAGE_MODES[stage])
    modes = [m.strip() for m in config.split(",") if m.strip()]
    unknown = [m for m in modes if m not in _MODES]
    optimisation = [m for m in modes if m in ("dev", "opt")]
    linking = [m for m in modes if m in ("static", "shared")]
    if unknown or len(optimisation) != 1 or len(linking) > 1:
        fail("ghc.{} = {}: expected dev or opt, optionally static or shared, and optionally prof".format(stage, config))
    if stage == STAGES[0] and "prof" in modes and "shared" in modes:
        fail("ghc.{} = {}: prof with shared needs profiled shared libraries, which stage0 doesn't build".format(stage, config))
    return [_MODES[m] for m in modes]

# The optimisation of the GHCs that the later stages build (the ghc library
# and the ghc program, at stage1 the stage2 GHC's), as `[ghc] stage2_compiler`
# says, else -O0 (dev), whatever the stage's build mode: as Hadrian's quick
# flavour builds the stage2 GHC, with optimised libraries.
_COMPILER_OPTIMISATION = {
    "dev": ["-O0"],
    "opt": ["-O"],
}

def stage2_compiler_flags():
    """The Haskell flags of the ghc library and program at the later stages,
    after their stage's build mode's."""
    config = read_root_config("ghc", "stage2_compiler", "dev").strip()
    if config not in _COMPILER_OPTIMISATION:
        fail("ghc.stage2_compiler = {}: expected dev or opt".format(config))
    return select(dict(
        {"toolchains//:" + stage: _COMPILER_OPTIMISATION[config] for stage in STAGES[1:]},
        DEFAULT = [],
    ))

def stage_links_shared(stage):
    """Whether `stage`'s build mode links programs shared, as
    _BUILD_MODE_LINK_STYLE in buck2/haskell.bzl decides: the GHC of the next
    stage, say. An explicit static or shared decides. Otherwise prof and opt
    link statically, and dev links shared."""
    modes = stage_modes(stage)
    if _MODES["shared"] in modes:
        return True
    if _MODES["static"] in modes or _MODES["prof"] in modes:
        return False
    return _MODES["dev"] in modes

# The stage whose libraries are installed in the libdir of the next stage's
# GHC: the stage1 libraries, in the stage2 GHC's libdir. The libdir has
# both their static and their shared libraries, so the stage's libraries
# are always built both ways (all_ways), whatever the stage's linking. Then
# each library is compiled once, with -dynamic-too, and everything that
# uses the stage1 libraries (the stage2 GHC and its installation, say)
# shares the same configuration of them.
_INSTALLED_STAGE = "stage1"

def stage_transition(name, stage, **kwargs):
    """A transition to `stage`, with its build mode (stage_modes())."""
    modes = stage_modes(stage)
    if stage == _INSTALLED_STAGE:
        modes = modes + ["root//buck2/constraints:all_ways"]
    transition_utils.modify_constraints_transition(
        name = name,
        add = ([] if stage == "stage0" else ["toolchains//:" + stage]) + modes,
        # stage0 is the absence of a stage (see BUCK).
        remove = (["toolchains//:stage0"] if stage == "stage0" else []) + ([] if _MODES["prof"] in modes else [_MODES["prof"]]),
        **kwargs
    )

def _stage_alias_impl(ctx: AnalysisContext) -> list[Provider]:
    return ctx.attrs.actual.providers

_stage_alias = rule(
    impl = _stage_alias_impl,
    attrs = {"actual": attrs.dep()},
    supports_incoming_transition = True,
)

def stage_alias(name, actual, stage, **kwargs):
    """`actual`, built at `stage`."""
    if stage not in STAGES:
        fail("stage_alias {}: unknown stage {}, expected one of {}".format(name, repr(stage), STAGES))
    _stage_alias(
        name = name,
        actual = actual,
        incoming_transition = "toolchains//:to-" + stage,
        **kwargs
    )

def stage_tool(tool, stage0):
    """Selects `tool` of the configuration's stage: `stage0` at stage0, else
    toolchains//:<stage>-<tool>."""
    arms = {"toolchains//:" + stage: "toolchains//:" + stage + "-" + tool for stage in STAGES[1:]}
    arms["DEFAULT"] = stage0
    return select(arms)

def stage_number(as_string = False):
    """Selects the number of the configuration's stage: 0 for stage0."""
    number = str if as_string else (lambda n: n)
    arms = {"toolchains//:" + stage: number(n) for n, stage in enumerate(STAGES) if n > 0}
    arms["DEFAULT"] = number(0)
    return select(arms)
