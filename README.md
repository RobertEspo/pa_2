README
================
Robert Esposito
2025-10-16

# Load libraries

``` r
library(tidyverse)
```

    ## ── Attaching core tidyverse packages ──────────────────────── tidyverse 2.0.0 ──
    ## ✔ dplyr     1.1.4     ✔ readr     2.1.5
    ## ✔ forcats   1.0.0     ✔ stringr   1.5.1
    ## ✔ ggplot2   3.5.2     ✔ tibble    3.2.1
    ## ✔ lubridate 1.9.4     ✔ tidyr     1.3.1
    ## ✔ purrr     1.0.4     
    ## ── Conflicts ────────────────────────────────────────── tidyverse_conflicts() ──
    ## ✖ dplyr::filter() masks stats::filter()
    ## ✖ dplyr::lag()    masks stats::lag()
    ## ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors

``` r
library(ggplot2)
library(here)
```

    ## here() starts at C:/Users/rober/Desktop/pa_2

# Load and tidy data

``` r
# load data
dat <- read_csv(here("data","data.csv"))
```

    ## Rows: 10 Columns: 4
    ## ── Column specification ────────────────────────────────────────────────────────
    ## Delimiter: ","
    ## chr (1): info
    ## dbl (3): durationV, f0, int
    ## 
    ## ℹ Use `spec()` to retrieve the full column specification for this data.
    ## ℹ Specify the column types or set `show_col_types = FALSE` to quiet this message.

``` r
# tidy data
dat_tidy <- dat %>%
  separate(info, into = c("item","stress"),sep="_",remove=TRUE) %>%
  mutate(stress = if_else(stress==1,1,0))

dat_long <- dat_tidy %>%
  pivot_longer(cols = -c(item,stress),
               names_to = "measure",
               values_to = "value") %>%
  mutate(stress = factor(stress,
                         levels = c(0,1),
                         labels = c('unstressed','stressed')),
         measure = factor(measure,
                          levels = c('durationV','f0','int'),
                          labels = c('duration (seconds)','F0 (Hz)','intensity (dB)')))
```

# Get average values

``` r
average_vals <- dat_tidy %>%
  group_by(stress) %>%
  summarize(
    durationV_mean = mean(durationV),
    f0_mean = mean(f0),
    int_mean = mean(int))
```

# Plot descriptive statistics

``` r
dat_long %>%
  ggplot(aes(x=stress,y=value)) +
  facet_wrap(~ measure, scales = "free") +
  geom_boxplot(outlier.shape = 1) +
  labs(
    title = "Acoustic Correlates of Lexical Stress"
  )
```

![](README_files/figure-gfm/unnamed-chunk-4-1.png)<!-- -->

# ChatGPT suggestions for plotting data

I gave ChatGPT the following prompt:

    item  stress     measure             value
       <chr> <fct>      <fct>               <dbl>
     1 capo  stressed   duration (seconds)   0.14
     2 capo  stressed   F0 (Hz)            130.  
     3 capo  stressed   intensity (dB)      80.2 
     4 capo  unstressed duration (seconds)   0.14
     5 capo  unstressed F0 (Hz)            102.  
     6 capo  unstressed intensity (dB)      75.8 
     7 pinto stressed   duration (seconds)   0.12
     8 pinto stressed   F0 (Hz)            136.  
     9 pinto stressed   intensity (dB)      78.9 
    10 pinto unstressed duration (seconds)   0.09

    I have data that looks like this. what would be a cool way to represent it to show the impact of each measure on stress?

The first suggestion it gave me was a boxplot/violin plot, which I
ignored because I’ve already created a boxplot. I reproduce the other
three suggestions it provided me below.

## Radar (spider) plot

This plot emphasizes the relative impact of stress across measures. I
think that the visualization *is* cool, but I’m not sure that it’s
particularly informative. For example, the difference in means for
duration of stressed vs unstressed syllable is .2 seconds, which seems
very short, and the smallness of the difference doesn’t seem reflected
here.

``` r
library(scales)
```

    ## 
    ## Attaching package: 'scales'

    ## The following object is masked from 'package:purrr':
    ## 
    ##     discard

    ## The following object is masked from 'package:readr':
    ## 
    ##     col_factor

``` r
library(fmsb)
```

    ## Warning: package 'fmsb' was built under R version 4.5.1

``` r
dat_z <- dat_long %>%
  group_by(measure) %>%
  mutate(z = scale(value)) %>%
  ungroup() %>%
  group_by(stress, measure) %>%
  summarize(mean_z = mean(z), .groups = "drop") %>%
  tidyr::pivot_wider(names_from = measure, values_from = mean_z)

radarchart(rbind(rep(2, 3), rep(-2, 3), dat_z[dat_z$stress=="stressed",-1], dat_z[dat_z$stress=="unstressed",-1]),
           seg = 4, pcol = c("red", "blue"), plwd = 2, plty = 1,
           axislabcol = "gray", cglcol = "gray", cglty = 1, cglwd = 0.8)
legend("topright", legend=c("stressed","unstressed"), col=c("red","blue"), lty=1, bty="n")
```

![](README_files/figure-gfm/unnamed-chunk-5-1.png)<!-- -->

## Dumbbell Plot

This plot highlights the difference between stressed and unstressed for
each measure and item. With only 5 items from one participant, the data
is manageable to look at, but I can only imagine what it would look like
for 20 items for 20 participants. However, I think it would be useful
for identifying outliers.

``` r
library(ggalt)
```

    ## Registered S3 methods overwritten by 'ggalt':
    ##   method                  from   
    ##   grid.draw.absoluteGrob  ggplot2
    ##   grobHeight.absoluteGrob ggplot2
    ##   grobWidth.absoluteGrob  ggplot2
    ##   grobX.absoluteGrob      ggplot2
    ##   grobY.absoluteGrob      ggplot2

``` r
dat_diff <- dat_long %>%
  select(item, stress, measure, value) %>%
  tidyr::pivot_wider(names_from = stress, values_from = value)

ggplot(dat_diff, aes(x = unstressed, xend = stressed, y = item)) +
  geom_dumbbell(size=2, color = "gray", 
                colour_x = "blue", colour_xend = "red") +
  facet_wrap(~ measure, scales = "free_x") +
  labs(x = "Value", y = "Item", 
       title = "Stressed vs Unstressed values by measure") +
  theme_minimal(base_size = 14)
```

    ## Warning: Using the `size` aesthetic with geom_segment was deprecated in ggplot2 3.4.0.
    ## ℹ Please use the `linewidth` aesthetic instead.
    ## This warning is displayed once every 8 hours.
    ## Call `lifecycle::last_lifecycle_warnings()` to see where this warning was
    ## generated.

![](README_files/figure-gfm/unnamed-chunk-6-1.png)<!-- -->

## Effect size summary bar chart

This plot shows the relative impact of each measure. It’s just mean
differences, so a quick and dirty look at the impact of each measure.

``` r
dat_summary <- dat_long %>%
  group_by(measure, stress) %>%
  summarize(mean_value = mean(value), .groups="drop") %>%
  tidyr::pivot_wider(names_from = stress, values_from = mean_value) %>%
  mutate(diff = stressed - unstressed)

ggplot(dat_summary, aes(x = measure, y = diff, fill = measure)) +
  geom_col() +
  geom_text(aes(label = round(diff, 2)), vjust = -0.5) +
  labs(y = "Mean difference (stressed - unstressed)", 
       x = "Measure", 
       title = "Impact of stress on acoustic measures") +
  theme_minimal(base_size = 14) +
  theme(legend.position = "none")
```

![](README_files/figure-gfm/unnamed-chunk-7-1.png)<!-- -->
