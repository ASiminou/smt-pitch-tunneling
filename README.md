
# Bringing a Gun to a Swordfight: Pitch Tunneling

A pitch tunneling model built from 3D ball-tracking data for the SMT Data Challenge, with Evan Delcamp.

## The question
How well do pitchers hide one pitch behind another, and what does "good" tunneling look like?

## Approach
- Identified strikeouts from game-state changes in the lineup data
- Interpolated each pitch's position at fixed distances from the plate
- Estimated each hitter's commit point, 175 ms before the pitch arrives
- Scored pitch pairs on how close they stay before the commit point and how far they separate after it
- Weighted pairs by how recently the pitches were thrown, and scaled scores to a Tunnel+ stat

## Files
- `SMT_Data_Challenge_Final_Code.R`: the full analysis
- `pitch_tunneling_paper.pdf`: our paper

## Data
SMT Data Challenge data, not included in this repo.
