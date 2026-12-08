# GI Reserving: Chain Ladder on the Taylor & Ashe Triangle

A general insurance reserving project in R. I build the chain ladder method from first principles using the Taylor & Ashe (1983) claims triangle data. I reconcile the result with the `ChainLadder` package, and compare volume-weighted and simple-average development factors.

**Key results**
- Total reserve (volume-weighted chain ladder): 18,680,856, reconciling exactly with `MackChainLadder`
- Simple-average factors give a reserve about 1% higher (+202,000)
- This difference is small compared with the Mack standard error of about 2.44 million

**Full write-up:** [Chain-Ladder.md](Chain-Ladder.md)

**Files**
- `Chain-Ladder.Rmd`: R Markdown source
- `Chain-Ladder.md`: knitted report
