# AI Usage

## Tools used
- Carson Schick: Claude (Anthropic) — chat link: https://claude.ai/chat/b43b967f-417f-42c8-8d18-9f0259a1656f
Claude was used to first give me a step by step guide
on what to do to complete the project. It helped me 
understand requirements and validate my work. It helped 
draft and validate the original SPIDER code, Check my 
Simulation and give me ideas, help make a test for the variant, 
Help with package setup,review writing/code and ensure that everything was completed.

- Nicholas Dermenjian: ChatGPT (Open AI)- chat link:https://chatgpt.com/share/6b1311f4-27b0-83ea-9242-a9ed891509a3
  ChatGPT was used to review my explanation of SPIDER, get feedback on R code,
  and troubleshoot errors in the College analysis, CV-SPIDER scoring, and
  package checks. See chat link for full details and error report.
  
## AI-generated content and how we validated it

R/spider.R: Drafted by Claude. We ran it, checked all of the spec's
invariants, and fixed the issues found in an independent review (see
Example 1).

vignettes/sections/simulation.Rmd (code): The study
settings were chosen together before any results were seen, and a
figure was replaced after review. Claude generated the code for the 
20 samples and helped structure my ideas for the simulation.

vignettes/spider.Rmd (College analysis and CV-SPIDER): ChatGPT helped
draft code for the train/test split, the Rashomon analysis, and the
five-fold CV scoring function. I ran the code in RStudio and checked
the model counts, predictor sets, and test RMSE before writing the
results from my own output.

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

4. While testing CV-SPIDER, I found that all 17 one-predictor candidates
   received NA scores and no models were retained. The fold-fitting
   call used formula syntax with lm.fit(), which expects a predictor
   matrix as x and a response vector as y. I corrected the call and
   reran the comparison. CV-SPIDER then evaluated 31 models and retained 11.

5. ChatGPT helped me interpret a package check note about
   vignettes/.RData. I moved the saved workspace file out of
   vignettes/ and reran devtools::check(vignettes = TRUE).
   The vignette still built, and the check finished with no notes.

## How we validated AI output

Every function was run on test data before it was committed. We have
170 automated tests that check the spec's invariants, edge cases, and
the bugs we found. devtools::check() passes with 0 errors and 0
warnings.
Claims from AI reviews were confirmed by running the code, not
accepted on trust
