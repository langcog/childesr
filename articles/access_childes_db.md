# Accessing childes-db

## Overview

The `childesr` package allows you to access data in the childes-db from
R. This removes the need to write complex SQL queries in order to get
the information you want from the database. This vignette shows some
examples of how to use the data loading functions and what the resulting
data look like.

There are several different `get_` functions that you can use to extract
different types of data from the childes-db:

- [`get_transcripts()`](https://langcog.github.io/childesr/reference/get_transcripts.md)
- [`get_participants()`](https://langcog.github.io/childesr/reference/get_participants.md)
- [`get_tokens()`](https://langcog.github.io/childesr/reference/get_tokens.md)
- [`get_types()`](https://langcog.github.io/childesr/reference/get_types.md)
- [`get_utterances()`](https://langcog.github.io/childesr/reference/get_utterances.md)
- [`get_speaker_statistics()`](https://langcog.github.io/childesr/reference/get_speaker_statistics.md)
- [`get_sql_query()`](https://langcog.github.io/childesr/reference/get_sql_query.md)

**Technical note 1**: As of childesr 0.3, data are retrieved from the
versioned [childes-db dataset on
Redivis](https://redivis.com/datapages/datasets/childes_db) (using the
[`redivis`](https://apidocs.redivis.com/client-libraries/redivis-r) R
package) rather than from a MySQL server, so no database connection is
needed. Install the redivis client with
`install.packages("redivis", repos = "https://langcog.r-universe.dev")`.
(A bug in redivis macOS binaries built before 2026-07-31 broke OAuth
token caching, causing repeated browser authentication prompts; current
r-universe binaries are fine — if you see repeated auth prompts, update
the redivis package.) The dataset is public, so no Redivis account is
required; for headless or scripted use you can authenticate with an API
token — created under your workspace settings at redivis.com and set via
`Sys.setenv(REDIVIS_API_TOKEN = "...")` — which bypasses the OAuth cache
entirely. The `connection` argument of the `get_` functions and the
[`connect_to_childes()`](https://langcog.github.io/childesr/reference/connect_to_childes.md)
/
[`clear_connections()`](https://langcog.github.io/childesr/reference/clear_connections.md)
functions are deprecated and retained only for backwards compatibility.

**Technical note 2**: We have tried to optimize the time it takes to get
data from the database. But if you try to query and get all of the
tokens, it will take a long time.

## Data license and citation

The data returned by `childesr` come from [CHILDES and
PhonBank](https://talkbank.org/childes/) and are licensed [CC BY-NC-SA
4.0](https://creativecommons.org/licenses/by-nc-sa/4.0/) under the
[TalkBank ground rules](https://talkbank.org/0share/rules.html):
non-commercial use, share-alike, attribution required. If you use them,
note the database version and cite the corpora you used, CHILDES
(MacWhinney, 2000), and the childes-db paper (Sanchez, Meylan, et al.,
2019), following the [TalkBank citation
rules](https://talkbank.org/0share/citation.html).

## Identifiers and reproducibility

Numeric ids in these tables (`transcript_id`, `utterance_id`, token
`id`, and so on) are internal to a given database release: they are not
stable across versions of childes-db, and never will be. For
reproducible analyses, always pin the database version with the
`db_version` argument (e.g. `get_transcripts(db_version = "2021.1")`).
To link transcripts across database versions — or to the wider set of
TalkBank tools — use the TalkBank persistent identifier in the `pid`
column returned by
[`get_transcripts()`](https://langcog.github.io/childesr/reference/get_transcripts.md).

``` r

# load the library
library(childesr)
library(dplyr)
```

## Get transcripts

The `get_transcripts` function returns high-level information about the
transcripts that are available in the database. You can filter your
query to get the transcripts for a specific collection, corpus, or
child.

For example, you can run `get_transcripts` without any arguments to
return all of the transcripts in the database.

``` r

d_transcripts <- get_transcripts()
head(d_transcripts)
```

    ## # A tibble: 6 × 13
    ##   transcript_id corpus_name language date       filename       target_child_name
    ##         <int64> <chr>       <chr>    <chr>      <chr>          <chr>            
    ## 1    1000000004 Amsterdam   fra nld  2000-06-12 Biling/Amster… Annick           
    ## 2    1000000002 Amsterdam   fra nld  1999-11-01 Biling/Amster… Annick           
    ## 3    1000000007 Amsterdam   fra nld  2000-12-22 Biling/Amster… Annick           
    ## 4    1000000009 Amsterdam   fra nld  2001-02-05 Biling/Amster… Annick           
    ## 5    1000000001 Amsterdam   fra nld  1999-09-27 Biling/Amster… Annick           
    ## 6    1000000014 Amsterdam   nld fra  2000-12-22 Biling/Amster… Annick           
    ## # ℹ 7 more variables: target_child_age <dbl>, target_child_sex <chr>,
    ## #   collection_name <chr>, pid <chr>, collection_id <int>, corpus_id <int>,
    ## #   target_child_id <int64>

If you only want information about a specific collection, such as the
English-American transcripts, then you can specify this in the
collection argument.

``` r

d_eng_na <- get_transcripts(collection = "Eng-NA")
head(d_eng_na)
```

    ## # A tibble: 6 × 13
    ##   transcript_id corpus_name language date  filename            target_child_name
    ##         <int64> <chr>       <chr>    <chr> <chr>               <chr>            
    ## 1  127000000001 Bates       eng      NA    Eng-NA/Bates/Free2… Bates_3155       
    ## 2  127000000077 Bates       eng      NA    Eng-NA/Bates/Story… Betty            
    ## 3  127000000055 Bates       eng      NA    Eng-NA/Bates/Snack… Betty            
    ## 4  127000000002 Bates       eng      NA    Eng-NA/Bates/Free2… Betty            
    ## 5  127000000030 Bates       eng      NA    Eng-NA/Bates/Free2… Betty            
    ## 6  127000000003 Bates       eng      NA    Eng-NA/Bates/Free2… Chuck            
    ## # ℹ 7 more variables: target_child_age <dbl>, target_child_sex <chr>,
    ## #   collection_name <chr>, pid <chr>, collection_id <int>, corpus_id <int>,
    ## #   target_child_id <int64>

If you know the corpus that you want to analyze, then you can specify
this in the corpus argument. The following function call will return
information about all of the transcripts in the Brown corpus.

``` r

# returns all transcripts in the brown corpus
d_brown_transcripts <- get_transcripts(corpus = "Brown")
# print the number of rows
nrow(d_brown_transcripts)
```

    ## [1] 214

If you want more than one corpus, then you can pass a multiple corpus
names. You can also pass more than one name to the collections and child
arguments.

``` r

d_many_corpora <- get_transcripts(corpus = c("Brown", "Clark"))
# print the number of rows
nrow(d_many_corpora)
```

    ## [1] 261

If you want transcript information about a specific child from a corpus,
then you pass their name to the child argument. *Note* that the
following function call will not return any of the transcripts from the
Brown corpus because the child Shem is not present in that corpus.

``` r

d_shem <- get_transcripts(corpus = c("Brown", "Clark"),
                          target_child = "Shem")
# print the number of rows
nrow(d_shem)
```

    ## [1] 47

## Get participants

The `get_participants` function returns background information about the
speakers (both the children and the adults) in the database. This
includes information about:

- the speaker’s role in the conversation
- language
- sex
- SES
- youngest age of transcript
- oldest age of transcript

Again, if you run the function with no arguments, then you get all the
background information for all speakers in the database.

``` r

d_participants <- get_participants()
head(d_participants)
```

    ## # A tibble: 6 × 18
    ##      id code  name  role  corpus_name min_age max_age language group sex   ses  
    ##   <int> <chr> <chr> <chr> <chr>         <dbl>   <dbl> <chr>    <chr> <chr> <chr>
    ## 1  7e 9 CAR   NA    Care… CUHK             NA      NA eng      NA    NA    NA   
    ## 2  9e 9 SIB   NA    Sibl… DeHouwerBo…      NA      NA nld      NA    NA    NA   
    ## 3  1e10 HEL   NA    Care… EACMC            NA      NA eng yue… NA    fema… NA   
    ## 4  1e10 HOU   NA    Care… EACMC            NA      NA eng zho… NA    fema… Asian
    ## 5  1e10 CAR   NA    Care… EACMC            NA      NA yue eng… NA    fema… NA   
    ## 6  1e10 HOU   NA    Care… EACMC            NA      NA eng yue  NA    NA    NA   
    ## # ℹ 7 more variables: education <chr>, custom <chr>, collection_name <chr>,
    ## #   collection_id <int>, corpus_id <int>, target_child_id <int64>,
    ## #   target_child_name <chr>

The participants function introduces three new arguments: role, age, and
sex. The role argument allows you to get information about a specific
kind of speaker, such as the “target_child.”

``` r

d_target_child <- get_participants(role = "target_child")
head(d_target_child)
```

    ## # A tibble: 0 × 18
    ## # ℹ 18 variables: id <int64>, code <chr>, name <chr>, role <chr>,
    ## #   corpus_name <chr>, min_age <dbl>, max_age <dbl>, language <chr>,
    ## #   group <chr>, sex <chr>, ses <chr>, education <chr>, custom <chr>,
    ## #   collection_name <chr>, collection_id <int>, corpus_id <int>,
    ## #   target_child_id <int64>, target_child_name <chr>

The age argument takes a number indicating the age(s) of children (in
months) that you want to analyze. you can use this argument in two ways

1.  Pass a single number to information about all participants who have
    a transcript at that age.
2.  Pass a range of ages to get information about all participants who
    have transcript within a certain age range.

For example, you can get the participant information for all of the
children who had transcripts between the ages of 24 and 36 months.

``` r

d_age_range <- get_participants(age = c(24, 36))
head(d_age_range)
```

    ## # A tibble: 6 × 18
    ##      id code  name  role  corpus_name min_age max_age language group sex   ses  
    ##   <int> <chr> <chr> <chr> <chr>         <dbl>   <dbl> <chr>    <chr> <chr> <chr>
    ## 1  7e10 SIB   NA    Sibl… Conti1         31.2    31.2 eng      NA    fema… NA   
    ## 2  7e10 SIB   NA    Sibl… Conti1         25.1    25.1 eng      NA    male  NA   
    ## 3  7e10 SIB   NA    Sibl… Conti1         34.7    34.7 eng      NA    NA    NA   
    ## 4  7e10 SIB   NA    Sibl… Conti1         28.7    28.7 eng      NA    NA    NA   
    ## 5  7e10 SIB   NA    Sibl… Conti1         28.4    28.4 eng      NA    male  NA   
    ## 6  1e11 ERN   NA    Boy   Schlichtin…    26.1    26.1 nld      NA    male  NA   
    ## # ℹ 7 more variables: education <chr>, custom <chr>, collection_name <chr>,
    ## #   collection_id <int>, corpus_id <int>, target_child_id <int64>,
    ## #   target_child_name <chr>

## Get tokens

The `get_tokens` function returns a table with a row for each token
based on a set of filtering criteria. The token argument allows you to
pass a vector of one or more tokens that you want to analyze.

For example, if you wanted to get all of the production data for a
specific token(s), then you could run the following call to get all
instances of “dog” and “ball” for Adam in the Brown corpus.

``` r

d_adam_prod <- get_tokens(corpus = "Brown",
                          role = "target_child",
                          target_child = "Adam",
                          token = c("dog", "ball"))

# view the structure of the data
str(d_adam_prod)
```

    ##  NULL

``` r

# print the unique tokens
unique(d_adam_prod$gloss)
```

    ## NULL

## Get types

The
[`get_types()`](https://langcog.github.io/childesr/reference/get_types.md)
function works like the
[`get_tokens()`](https://langcog.github.io/childesr/reference/get_tokens.md)
function, returning a table with a row for each type based on set of
filtering criteria. The type argument allows you to pass a vector of one
or more types that you want to analyze. The main difference is that you
now have a single row for each type (i.e., a concept) and a variable
`count` that tracks the number of times that type appeared in a
particular transcript.

For example, if you wanted to get all of the production data for a
specific type(s), then you could run the following call to get counts of
“dog” and “ball” for all of Adam’s transcripts in the Brown corpus.

``` r

d_adam_types <- get_types(corpus = "Brown",
                          target_child = "Adam",
                          role = "target_child",
                          type = c("dog", "ball"))

# print the number of times ball appears in the first transcript
c(d_adam_types$gloss[1], d_adam_types$count[1])
```

    ## NULL

## Get utterances

The `get_utterances` function returns a table with a row for each
utterance based on user-defined filtering criteria. For example, the
following function will get you all of the utterances in the Brown
Corpus for the child Adam.

``` r

d_adam_utts <- get_utterances(corpus = "Brown",
                              target_child = "Adam")

# view the structure of the data
str(d_adam_utts)
```

    ##  NULL

``` r

# print the first five utterances
d_adam_utts$gloss[1:5]
```

    ## NULL

## Get speaker statistics

The
[`get_speaker_statistics()`](https://langcog.github.io/childesr/reference/get_speaker_statistics.md)
function returns a table with a row for each transcript and columns that
contain a set of summary statistics for that transcript. The summary
statistics include:

- number of utterances (`num_utterances`)
- number of types (`num_types`)
- number of tokens (`num_tokens`)
- number of morphemes (`num_morphemes`)
- mean length of utterances in words (`mlu_w`)
- mean length of utterances in morphemes (`mlu_m`)

For example, if we wanted to get the summary statistics for Adam’s
production data, we could run the following call.

``` r

d_adam_stats <- get_speaker_statistics(corpus = "Brown",
                                       target_child = "Adam",
                                       role = "target_child")

# get the average mlu across all Adam's transcripts
if (!is.null(d_adam_stats)) mean(d_adam_stats$mlu_w)
```

    ## [1] NaN

### Get SQL Query

The
[`get_sql_query()`](https://langcog.github.io/childesr/reference/get_sql_query.md)
function returns a table from a SQL query run on the specified database
version. As of childesr 0.3, queries run on Redivis’s query engine,
which uses [BigQuery Standard
SQL](https://cloud.google.com/bigquery/docs/reference/standard-sql/)
rather than MySQL’s dialect. For example, if you wanted to see the top
10 corpora in the `Eng-NA` collection with the highest count of token
for “dog”, you could run the following call.

``` r

d_na_dog <- get_sql_query("SELECT corpus_name, COUNT(id) AS count FROM token WHERE collection_name = 'Eng-NA' AND gloss = 'dog' GROUP BY corpus_name")

# (the getters return NULL, with a message, if the database is unreachable)
if (!is.null(d_na_dog)) dplyr::arrange(d_na_dog, desc(count))
```
