#' ---
#' title: "Quantitative Research Methods II, 2025"
#' subtitle: "Assignment 4"
#' author: "Shi Xiaoxin"
#' date: "Nov, 2025"
#' 
#' output:
#'   html_document
#' ---
#'
#'***************************************************************************
#'    **NOTE**: Did you already complete [**week4 exercise a & b**](https://moodle.helsinki.fi/course/view.php?id=60844#section-6)? GOOD!
#'    
#'    **NOTE 2**: This week we have just two Questions plus the Bonus Question.
#' 
#' ***************************************************************************
#'
#' ### Q1: Imagine getting access to any dataset in existence. Shortly describe it (source, variables, size)
#' Shortly describe what variables do you want to pool together for a factor analysis? Why?
#' What latent factors do you expect to find?
#'           
#' Your answer (feel free to add more lines):
#' 
#' I am interested in education, teacher identity, and responses to technological change. 
#' So if I could access any dataset, I would choose:
#' 
# Source: OECD TALIS (Teaching and Learning International Survey)
# Size: Responses from over 250,000 teachers across more than 40 countries 
# Variables: Information on teachers’ professional background, beliefs, instructional practices, and their perceptions of school leadership and technology integration.
#' 
#' For a factor analysis, I would pool together variables related to teachers’ 
#' sense of professional identity, autonomy, and attitudes toward technology.
#' For example, items about feeling valued as professionals, confidence in adapting 
#' to digital tools, and openness to pedagogical innovation. 
#' 
#' The reason is that these variables are interrelated and likely reflect underlying 
#' dimensions of how teachers position themselves in a changing educational landscape.
#' 
#' I would expect to find two or three latent factors, such as:
#' 
# 1.	Professionalism: teachers’ perceived control, autonomy, and confidence in their role.
# 2.	Technological adaptability: openness and willingness to integrate new technologies.
# 3.	Institutional support: perceived support from leadership and environment.
#'
#' Identifying these factors could help explain how teachers negotiate their identities 
#' amid technological and systemic change.
#' 
#' ### Q2: following Lakin & Wai, (2020), perform factor analysis for 25 items related to academic struggle. 
#' They reported how they did it in the last paragraph on page 1024. The resulting factor matrix
#' (with factors they named) is on the same page (Table 3).
#' **Your task**:
#' 
#'  - Read the code book and find these 25 items
#'       - _HINT: consider the items presented in Table 3. What are the variable names in PT60?_
#'  
#'  - Perform a factor analysis following the same approach as Lakin & Wai, and show the factor matrix 
#'    (as Table 3 in the paper). Show all your FA code and make sure it works.
#'    
#'    We have almost the same data as the authors! (We took a random sample of 3000 from the full data, 
#'    but if you did the bonus question for week1, you should also have the full data). 
#'    You can start your FA using our 3000 random sample data, and then if you want you can re-run it 
#'    on the full dataset (if you manage to get it yourself). 
#' 
#'     - _HINT: the authors did factor analysis using SPSS, which has some
#'      default settings different from R's `psych` package. Even with full data
#'      you may not easily replicate the exact same results. So don't worry about it!
#'      **We grade you based on your reported process and reasoning**.  However, 
#'      if you have the ambition to replicate Lakin & Wai, here is
#'      a useful clue:  SPSS normalizes factor loadings before rotating
#'      them, and denormalizes them after rotation. To approximate the
#'      results, we can call Kaiser normalization by `kaiser()` function in
#'      `psych` package. Read the R document and find out how_
#' 
#' Your answer (feel free to add more lines): 
#' 
#' First, I have found all the variables in Table 3:
# BY_SIB65 DIFFICULTY EXPRESSING SELF IN REPORTS EXAMS ASSIGNMENTS
# BY_SIB66 SPEED READING HELPS COMPLETE LESSONS QUICKLY
# BY_SIB67 GRADES ACCURATELY REFLECT ABILITY
# BY_SIB68 UNDERSTAND WHAT TO DO BEFORE STARTING ASSIGNMENTS
# BY_SIB69 LITTLE ACCOMPLISHMENT FOR TIME SPENT STUDYING
# BY_SIB70 LACK OF INTEREST INCREASES DISTRACTION
# BY_SIB71 ENJOY WRITING REPORTS AND COMPOSITIONS
# BY_SIB72 INATTENTION IN CLASS CAUSES LOWER MARKS
# BY_SIB73 DIFFICULT ASSIGNMENTS ARE CHALLENGES TO ABILITY
# BY_SIB74 TOO QUICK TO DO BEST WORK
# BY_SIB75 INATTENTION CAUSED MISSED ASSIGNMENTS AND ANNOUNCEMENTS
# BY_SIB76 TEACHERS CRITICAL OF SLOPPY ASSIGNMENTS
# BY_SIB77 DO JUST ENOUGH TO GET BY UNLESS REALLY LIKE COURSE
# BY_SIB78 DIFFICULTY WITH MECHANICS OF ENGLISH COMPOSITION
# BY_SIB79 ATTENTION STRAYS IN CLASS
# BY_SIB80 GET BEHIND IN ASSIGNMENTS
# BY_SIB81 CARELESS ERRORS LOWER GRADES
# BY_SIB82 SLOW READING HOLDS ME BACK
# BY_SIB83 PRONOUNCE WORDS TO SELF WHILE READING THEM
# BY_SIB84 COURSES NOT MUCH HELP TO OCCUPATION AFTER SCHOOL
# BY_SIB85 CAN PICK OUT IMPORTANT POINTS WHEN STUDYING FOR TEST
# BY_SIB86 EASILY DISTRACTED WHEN READING
# BY_SIB87 KEEP UP TO DATE AND DO WORK EVERY DAY
# BY_SIB88 TROUBLE REMEMBERING READING
# BY_SIB89 READ AND REREAD WITHOUT COMPREHENSION

packages <- c('tidyverse', 'here', 'GPArotation', 'psych', 'magick')
install.packages(setdiff(packages, rownames(installed.packages())))
lapply(packages, require, character.only = TRUE)

# Read the data
pt60_data <- read_csv(file.path(here(), "data", "pt60_sample.csv"))

# Select the 25 items BY_SIB65–BY_SIB89
pt60_fa <- pt60_data |>
  select(BY_SIB65:BY_SIB89)

# Make FA
fa_result <- fa(pt60_fa, nfactors = 3, rotate = "oblimin", fm = "ml",  scores = "regression")
fa_result$loadings

#' I will try the full data.

# Read the data
load(file.path(here(), "data", "33341-0001-Data.rda"))

pt60_full <- da33341.0001

# Select the 25 items BY_SIB65–BY_SIB89
pt60_fa_2 <- pt60_full |>
  select(BY_SIB65:BY_SIB89)|>
  mutate(across(everything(), as.numeric))

# Use "kaiser" to replicate
fa_result_3 <- fa(pt60_fa_2, 3, fm = "ml", rotate = "none", scores = "regression")
fa_result_3_k <- kaiser(fa_result_3, rotate = "oblimin")

fa_result_3_k$loadings

sum(fa_result_3$e.values[1:3])/sum(fa_result_3$e.values) # three factors accounting for 36% of the variance in article(p.1024)

#' ### BONUS Task: 
#' 
#' Read the PT60 code book, test_booklet and handbook. Find some items that are 
#' relevant to a potential topic, **do exploratory factor analysis for them by
#' going through all the phases** (*week4_exercise_b.R*). Some example item sets are below
#' (either use one of these or find your own):
#' 
#'   - *BY_SIB56:BY_SIB63* (corresponding to test booklet B1: page 12, item 57 to 64)
#' 
#'      - reading hobby
#'      
# Items 57-64. How many books or magazines have you read in each of the following groups (not including those required for school) in the past 12 months?     
# 
# BY_SIB56 WESTERNS, ADVENTURE, OR MYSTERIES
# BY_SIB57 SCIENCE FICTION
# BY_SIB58 SCIENCE NONFICTION
# BY_SIB59 PLAYS, POETRY , ESSAYS, LITERARY CRITICISM, OR CLASSICS
# BY_SIB60 POLITICS, WORLD AFFAIRS, BIOGRAPHIES, AUTOBIOGRAPHIES, HISTORICAL NOVELS
# BY_SIB61 RELIGIOUS BOOKS OR MAGAZINES
# BY_SIB62 COMIC BOOKS
# BY_SIB63 LOVE STORIES (THEY MEAN ROMANCES)

# Select the data BY_SIB56~BY_SIB63
pt60_fa_3 <- pt60_data |>
  select(BY_SIB56:BY_SIB63) |>
  filter(!if_any(everything(), is.na))

# Barplot some variables (Histogram is not used here because it will be showed unevenly.)
barplot(table(pt60_fa_3$BY_SIB56),
        main = "WESTERNS, ADVENTURE, OR MYSTERIES",
        xlab = "Numbers of Books",
        ylab = "Numbers of Answers",
        col = "red")

barplot(table(pt60_fa_3$BY_SIB57),
     main = "SCIENCE FICTION",
     xlab = "Numbers of Books",
     ylab = "Numbers of Answers",
     col = "blue")

barplot(table(pt60_fa_3$BY_SIB60),
     main = "POLITICS, WORLD AFFAIRS, BIOGRAPHIES, AUTOBIOGRAPHIES, HISTORICAL NOVELS",
     xlab = "Numbers of Books",
     ylab = "Numbers of Answers",
     col = "green")

barplot(table(pt60_fa_3$BY_SIB63),
     main = "LOVE STORIES (THEY MEAN ROMANCES)",
     xlab = "Numbers of Books",
     ylab = "Numbers of Answers",
     col = "grey")

# Check correlation coefficients
lowerCor(pt60_fa_3)

#' All correlation coefficients for BY_SIB62 & BY_SIB63 are <0.3. Remove BY_SIB62 & BY_SIB63.

pt60_fa_3_6items <- pt60_fa_3 |> dplyr::select(-c(BY_SIB62, BY_SIB63))

# Decide how many factors to retain
VSS.scree(pt60_fa_3_6items)

#' I decide to use 1 factor solution according to the number of factors with eigenvalues >1.

fa_result_3 <- fa(pt60_fa_3_6items, nfactors = 1, rotate = "oblimin", fm = "ml",  scores = "regression")
fa_result_3$loadings

#' Interpretation: The result shows that the six reading-genre questions 
#' are closely related and can be explained by one common theme. The first factor accounts for
#' 32% of the variance, and reflects that students who read one kind of book are 
#' also likely to read other kinds. They have a general interest in reading. I name it "reading attitude".
#'
#' However, the result cannot show the specific types of books that students prefer. 
#' It is just a overall phenomenon in reading as a regular activity.

# Merge back into dataset
fa_scores <- fa_result_3$scores

pt60_clean <- pt60_data |>
  filter(
    if_all(c(BY_SIB56, BY_SIB57, BY_SIB58, BY_SIB59,
             BY_SIB60, BY_SIB61, BY_SIB62, BY_SIB63),
           ~ !is.na(.))
  )

pt60_with_scores <- cbind(pt60_clean, fa_scores)

# To see the distribution shape of the factor(reading attitude)
hist(pt60_with_scores$ML1, main="Factor Scores")

# To see the factor(reading attitude) score distribution by Age
pt60_with_scores_cleanAge <- pt60_with_scores |>
  filter(BY_AGESR != 0)

plot(pt60_with_scores_cleanAge$BY_AGESR, pt60_with_scores_cleanAge$ML1,
     xlab="Age", ylab="Reading Attitude")

#' The plot displays reading attitude factor scores across ages 11–18, 
#' indicating a wide spread of reading attitudes at every age level. 
#' 
#' No visible trend shows that reading attitude increases or decreases with age. 
#' The correlation between age and reading attitude is very weak.

# To see the factor(reading attitude) score distribution by Math Scores
pt60_with_scores_cleanMath <- pt60_with_scores |>
  filter(BY_C004B != 999)

plot(pt60_with_scores_cleanMath$BY_C004B, pt60_with_scores_cleanMath$ML1,
     xlab="Math Scores", ylab="Reading Attitude")

#' Interpretation: The plot shows the relationship between math scores and students’ reading attitude 
#' factor scores. The distribution of points is diffuse and lacks any clear trend, 
#' indicating no strong linear relationship between "Reading Attitude" and "Math Scores". 
#' 
#' Students demonstrate a wide range of reading attitudes from negative to positive across all math score levels.
#'    
#'   - *BY_SIB13:BY_SIB32*(corresponding to test booklet B1: page 11, item 14 to 33)
#'     
#'      - hobbies
#'    
#'   - *BY_SI076:BY_SI085*(corresponding to test booklet B1: page 16, item 177 to 186)
#'     
#'      - magazines in family
#' 
#'   - *BY_SI005:BY_SI011*(corresponding to test booklet B1: page 14, item 106 to 112)
#'   
#'      - academic performance
#'      
#' **NOTE 1:** You could also try to combine variables across different measures.
#' With FA, the variables can have different scales (e.g you can combine
#' items having choices "none" to "very often" with items having choices
#' "strongly disagree" to "strongly agree", since FA only focuses on how
#' variables change with each other). But make sure they are relevant
#' somehow.
#'      
#' **NOTE 2:** Some of the variables have NAs. Factor analysis is sensitive to NAs.
#'          Remember to wrangle them first by either removing all the NAs, or 
#'          replacing NA with the mean or median value of the variable. 
#'          Some relevant functions are: 
#'           
#'  - `complete.cases()`,
#'             
#'  - `..|> mutate(across(everything(), ~replace(.,is.na(.), mean(., na.rm =T)))`
#'             
#' **NOTE 3:** To get the bonus points, you are expected to:
#'  
#' - clarify which items you find (e.g. on which page of the booklet or
#'   codebook)
#' 
#' - visualize the items (e.g. histogram of each item)
#' 
#' - show each phase required (for phase that doesn't necessarily require
#'    coding, you should at least write down your decision)
#' 
#' - TRY to interpret the factors you find and give them describing NAMES.
#' 
#' - show that you can work with the new **factor score variables** in the
#'   original data: join the factor score table into the original pt60 data,
#'   visualize those scores with histograms, box plots, scatter plots,
#'   using also some other variables of the PT60 (age, sex, etc.). You will
#'   find a lot of good R code for producing such visualizations in the
#'   earlier exercises.
#'      
#+

#'***************************************************************************
#'**TODO:** Render the full exercise into .html, print to .pdf, and submit to [Moodle](https://moodle.helsinki.fi/course/view.php?id=60844#section-7)
#'    
#'***************************************************************************