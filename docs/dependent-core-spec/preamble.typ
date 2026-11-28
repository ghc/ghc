#import "@preview/curryst:0.6.0": *

// System name.
#let FP = [$"F"Pi$]

// Phases
#let phaseR = circle(radius: 0.2em, stroke: (paint: black, thickness: 0.075em), fill: black)
#let phaseS = circle(radius: 0.2em, stroke: (paint: black, thickness: 0.075em), fill: gradient.linear(black, white).sharp(2))
#let phaseT = circle(radius: 0.2em, stroke: (paint: black, thickness: 0.075em), fill: white)
#let phaseC = square(width: 0.35em, stroke: (paint: black, thickness: 0.075em), fill: white)
#let phaseFor = (pha1, pha2) => $pha1 slash.double pha2$

// Terms and Types
#let app = (exp1, exp2) => $exp1 space exp2$
#let satapp = (exp, nargs, args) => $app(exp_nargs, overline(args)^nargs)$
#let fun = (var1, pha1, typ1, typ2) => $(var1 ::^pha1 typ1) -> typ2$
#let funArr = (typ1, typ2) => $typ1 -> typ2$
#let funCoe = (typ1, typ2) => $typ1 => typ2$
#let funAll = (var1, typ1, typ2) => $forall (var1 :: typ1) -> typ2$
#let funPi  = (var1, typ1, typ2) => $Pi (var1 :: typ1) -> typ2$
#let lam = (var1, pha1, typ1, exp2) => $lambda var1 ::^pha1 typ1 -> exp2$
#let letIn = (var1, pha1, typ1, exp1, exp2) => $bold("let") var1 ::^pha1 typ1 "=" exp1 bold("in") exp2$
#let case = (exp, brs) => $bold("case") exp bold("of") brs$
#let cast = (exp, coe) => $exp #move(dy: 0.12em, sym.triangle.filled.small.r) coe$
#let sub = (var1, exp1, exp2) => $exp2 [ var1 := exp1 ]$

// Environments
#let emptyctx = $emptyset$

// Coercion Evidence
#let coeRefl = typ => $bold("refl") typ$
#let coeSym = coe => $bold("sym") coe$
#let coeTrans = (coe1, coe2) => $coe1 circle.stroked.tiny coe2$
#let coeInst = (coe, typ) => $coe @ typ$
#let coeLeft = coe => $op("left") coe$
#let coeRight = coe => $op("right") coe$
#let coeCast = (coe1, coe2) => $coe1 #move(dy: 0.12em, sym.triangle.stroked.small.r) coe2$

// Judgements
#let fresh = (var, sig) => $var \# sig$
#let wfSig = sig => $sig tack.r bold("sig")$
#let wfCtx = ctx => $ctx tack.r bold("ctx")$
#let types = (ctx, exp, pha, typ) => $ctx tack.r exp ::^pha typ$
#let produces = (pat1, exp1, pha1, typ1, ctx) => $pat1 approx exp1 ::^pha1 typ1 tack.l ctx$
