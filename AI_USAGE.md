# AI Usage

## Tools used
- Carson Schick: Claude (Anthropic) — chat link: TODO
Claude was used to first give me a step by step guide
on what to do to complete the project. It helped me 
understand requirements and validate my work. It helped 
draft and validate the original SPIDER code, Check my 
Simulation and give me ideas, Help with package setup,
review wring/code and ensure that everything was completed.
- Nickolas Derminjein:

## AI-generated content and how we validated it

R/spider.R: Drafted by Claude. We ran it, checked all of the spec's
invariants, and fixed the issues found in an independent review (see
Example 1).

vignettes/sections/simulation.Rmd (code): The study
settings were chosen together before any results were seen, and a
figure was replaced after review. Claude generated the code for the 
20 samples and helped structure my ideas for the simulation.

## Examples where we tested, corrected, or rejected AI output
1. An independent review caught bugs the first AI missed. The
first version of spider() passed all of our tests. Then we found
put Two bugs: a duplicated column produced a fake two-predictor model 
with the same AIC as the one-predictor model (180.72 vs 180.72), 
and an Inf value in y made every fit fail silently. We fixed both and 
added tests. This became our bug report.

2. After fixing that we went back to AI to review what was done.
We rejected part of that review. The AI suggested
adding extra counts (n_evaluated and n_retained) to meta. We decided
not to, because those can be computed from the existing object and
would duplicate information

3.  The AI's simulation prediction was wrong. Claude predicted
that the Rashomon set would contain many interchangeable
three-predictor models. The results showed that the best models had 5
to 6 predictors, because averaging two noisy copies of a signal works
better than using one. We wrote the interpretation from the actual
results rather than the prediction, and we did not change any
simulation settings after seeing the results.

## How we validated AI output

Every function was run on test data before it was committed. We have
170 automated tests that check the spec's invariants, edge cases, and
the bugs we found. devtools::check() passes with 0 errors and 0
warnings, and the one remaining NOTE is explained in the report.
Claims from AI reviews were confirmed by running the code, not
accepted on trust
