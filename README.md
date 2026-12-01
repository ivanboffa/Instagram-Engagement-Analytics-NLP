# Instagram Engagement Analysis

What drives likes and comments on Instagram posts by travel creators, analysed with text mining, topic modelling and regression. Group project for the course Digital Marketing Intelligence (MSc Marketing Analytics & Data Science, University of Groningen, 2026).

## Problem

The client case was ROAM, a solid perfume brand aimed at travellers and digital nomads that wanted to work with travel influencers. We analysed 250 posts from five travel influencers to find out which features of a post are linked to higher engagement, and turned the results into posting guidelines.

## Method

- Data collection: posts and captions were collected with a Python script (Selenium).
- Text processing: tokenisation and cleaning with tidytext, and sentiment scores from three lexicons (AFINN, Bing, NRC).
- Topic modelling: LDA grouped the captions into five themes, such as digital nomad lifestyle, van life and outdoor hiking.
- Image features: brightness, saturation and whether a person appears in the picture, taken from pre-extracted image data.
- Regression: linear regressions on log-transformed likes and comments, including tests for non-linear and interaction effects.

## Results

- Brighter (β = 1.17) and more saturated (β = 0.79) images receive more likes, and posts with a person in the frame get about 2.8 times as many likes.
- Each additional hashtag lowers the number of comments (β = -0.163).
- Posts in the digital nomad topic get more likes (β = 5.58) than pure outdoor content.
- Very positive captions and captions with questions are associated with lower engagement.

## Recommendations

- Use bright, saturated images with the influencer in the frame.
- Avoid question-style captions and limit posts to at most two hashtags.
- Shift content toward the work-and-travel lifestyle theme.

## Repository

```
code/instagram_scraper.py     collection of posts and captions
code/engagement_analysis.R    text processing, sentiment, LDA and regression models
docs/report.pdf               presentation
```

R packages: tidyverse, tidytext, topicmodels, SnowballC, ggplot2, janitor.
