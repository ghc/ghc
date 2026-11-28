#import "preamble.typ": *

// Fix smallcaps in math mode.
// See: https://github.com/typst/typst/issues/3138
#show smallcaps: set text(font: "Libertinus Serif")

// Declare shorthand for Haskell's double colon.
#import "@preview/quick-maths:0.2.1": shorthands
#show: shorthands.with(($::$, sym.colon.double))

= Dependent Core

Questions:

- Adam has a separate world for coercion evidence, written $phaseC$ in this paper.
  However, his coercions live in type $star$.

  In GHC 10, coercions live in type Coercion, which is distinct from type Type.

  These seem like two mechanisms that both work to accomplish the same goal: to separate values and coercions.
  Are these two strategies equivalent?
  Are both necessary?

  If not, it seems the better option would be to go with the distinction between Type and Coercion that is already used in GHC, and have all coercion evidence be accessible in the type-checking phase $phaseT$, rather than in their own separate phase.

- For TypeCase with run-time representations for function types, #smallcaps[T-Fun] should permit the construction of function types at a phase other than $phaseT$. Moreover, to match the current implementation, where non-dependent function types $s -> t$ have Typeable instances, we should _at least_ permit the construction of the non-dependent function type at the shared phase $phaseS$.

- To support higher-rank kinds, we should permit the construction of function types whose arguments do not have type Type. Moreover, to support the coercion arrow $funCoe(s, t)$, we should support function types whose arguments live in Coercion.

- The syntactic sugar for the coercion arrow $funCoe(s, t)$ elaborates to $fun(x, phaseC, s, t)$, which is a pleasant side-effect of the coercion phase $phaseC$. However, this does not match the semantics of $funCoe(s, t)$, as its argument is implicit rather than explicit. To properly elaborate this arrow, we'd have to tackle both implicit and explicit arguments.

== Terms and Types

// Syntax
#figure(
  box(stroke: black, inset: 1em, align(left, [
    === Phases

    $w ::= phaseR | phaseS | phaseT | phaseC
    quad quad
    #[with preorder $(~>)$ satisfying]
    quad quad
    phaseS ~> phaseR, phaseS ~> phaseT$

    === Coercion Evidence

    $q ::= ...$

    === Terms and Types

    $
      c, e, f, s, t
      ::= & x                                             & quad & #[Variables] \
        | & C | K | S | T                                 &      & #[Constructors] \
        | & fun(x, w, s, t) | lam(x, w, t, e) | app(f, e) &      & #[Functions] \
        | & q | s ~ t | cast(e, c)                        &      & #[Coercions] \
        | & letIn(x, w, t, e_1, e_2)                      &      & #[Local Variables] \
        | & case(e, {p_1 -> f_1; ...; p_n -> f_n})        &      & #[Pattern Matches] \
    $

    === Patterns

    $p ::= x | satapp(K, n, p)$

    === Syntactic Sugar

    $
      funArr(s, t) & := & fun(x, phaseR, s, t) & quad quad &  funPi(x, s, t) & := & fun(x, phaseS, s, t) \
      funCoe(s, t) & := & fun(x, phaseC, s, t) &           & funAll(x, s, t) & := & fun(x, phaseT, s, t) \
    $

    === Environments

    $Gamma, Delta ::= emptyctx | Gamma, x ::^w t$
  ])),
  caption: [Syntax of System #FP],
)

// Typing Rules
#figure(
  box(stroke: black, inset: 1em, align(left, [
    // Well-Formed Signatures
    // === #rect[$wfSig(Gamma)$]

    // Well-Formed Contexts
    === #rect[$wfCtx(Gamma)$]
    #align(center, rule-set(
      // Ctx-Done
      prooftree(rule(
        $wfCtx(emptyctx)$,
      )),
      // Ctx-Snoc
      prooftree(rule(
        $fresh(x, Gamma)$,
        $wfCtx(Gamma)$,
        $types(Gamma, t, phaseT, "Type")$,
        $wfCtx(Gamma\, x ::^w t)$,
      )),
    ))

    // Well-Typed Terms
    === #rect[$types(Gamma, e, w, t)$]
    #align(center, rule-set(
      prooftree(
        rule(
          name: smallcaps[T-Var],
          $wfCtx(Gamma)$,
          $x ::^w t in Gamma$,
          $w ~> w'$,
          $types(Gamma, x, w', t)$,
        ),
        vertical-spacing: 2pt,
      ),
      prooftree(
        rule(
          name: smallcaps[T-TyCon],
          $...$,
        ),
        vertical-spacing: 2pt,
      ),
      prooftree(
        rule(
          name: smallcaps[T-Con],
          $...$,
        ),
        vertical-spacing: 2pt,
      ),
      // Functions
      prooftree(
        rule(
          name: smallcaps[T-Fun],
          $$,
          $types(Gamma, fun(x, w, s, t), phaseT, "Type")$,
        ),
        vertical-spacing: 2pt,
      ),
      prooftree(
        rule(
          name: smallcaps[T-Abs],
          $types(Gamma, e, w', s)$,
          $types(Gamma, lam(x, w, s, e), w', fun(x, w, s, t))$,
        ),
        vertical-spacing: 2pt,
      ),
      prooftree(
        rule(
          name: smallcaps[T-App],
          $types(Gamma, f, w', fun(x, w, s, t))$,
          $types(Gamma, e, phaseFor(w, w'), s)$,
          $types(Gamma, app(f, e), w', sub(x, e, t))$,
        ),
        vertical-spacing: 2pt,
      ),
      // Coercions
      prooftree(
        rule(
          name: smallcaps[T-Coe],
          $types(Gamma, s, phaseT, "Type")$,
          $types(Gamma, t, phaseT, "Type")$,
          $types(Gamma, s ~ t, phaseT, "Coercion")$,
        ),
        vertical-spacing: 2pt,
      ),
      prooftree(
        rule(
          name: smallcaps[T-CoeWit],
          $...$,
          $types(Gamma, q, phaseC, s ~ t)$,
        ),
        vertical-spacing: 2pt,
      ),
      prooftree(
        rule(
          name: smallcaps[T-Cast],
          $types(Gamma, e, w, s)$,
          $types(Gamma, c, phaseC, s ~ t)$,
          $types(Gamma, cast(e, c), w, t)$,
        ),
        vertical-spacing: 2pt,
      ),
      // Local Variables
      prooftree(
        rule(
          name: smallcaps[T-Let],
          $types(Gamma\, x ::^w' s, e_2, w, t)$,
          $types(Gamma, e_1, w', s)$,
          $types(Gamma, letIn(x, w', s, e_1, e_2), w, t)$,
        ),
        vertical-spacing: 2pt,
      ),
      // Pattern Matches
      prooftree(
        rule(
          name: smallcaps[T-Case],
          $types(Gamma, e, w, s)$,
          $produces(p_0, e, w, s, Delta_0)   #h(0.32em)...#h(0.32em) produces(p_n, e, w, s, Delta_n)$,
          $types(Gamma\, Delta_0, f_0, w, t) #h(0.32em)...#h(0.32em) types(Gamma\, Delta_n, f_n, w, t)$,
          $types(Gamma, case(e, {p_1 -> f_1; ...; p_n -> f_n}), w, t)$,
        ),
        vertical-spacing: 4pt,
        min-premise-spacing: 1em,
      ),
    ))

    // Well-Typed Patterns
    === #rect[$produces(p, e, w, t, Delta)$]
  ])),
  caption: [Typing Rules for System #FP],
)

= TypeCase

// Syntax
#figure(
  box(stroke: black, inset: 1em, align(left, [
    === Patterns

    $p ::= ... | satapp(T, n, p)$

  ])),
  caption: [Syntax for System #FP with TypeCase],
)
