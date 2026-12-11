## Data dictionary

Each row is one effect-size estimate. Summaries use all estimates in `MetaLab.rds`. MetaLab age fields are in days unless marked as months.

### BEAR variables

| Variable | Definition | Summary |
|:--|:--|:--|
| `estimate_id` | Estimate identifier within MetaLab |  |
| `metaid` | Meta-analysis identifier |  |
| `studyid` | Identifier for the primary report or unpublished source |  |
| `doi_meta` | DOI of the meta-analysis publication |  |
| `doi_study` | DOI of the primary publication |  |
| `topic` | Research domain | early language acquisition 2,269 (76.5%); cognitive development 698 (23.5%) |
| `measure` | Effect measure |  |
| `effect_scale` | Effect-size scale |  |
| `b` | Effect estimate (Hedges' g) |  |
| `se` | Standard error of the effect estimate |  |
| `z` | Signed Wald z-statistic |  |
| `z_operator` | Relation of the z-value to the recorded value |  |
| `year` | Year of the primary report | median 2,010 [2,002, 2,015]; range 1,973-2,021; missing 65 |
| `ss` | Number of participants contributing to the estimate | median 22 [16, 31]; range 4-5,070; missing 10 |

### Meta-analysis provenance

| Variable | Definition | Summary |
|:--|:--|:--|
| `metalab_dataset` | Full dataset name (join to datasets.name) |  |
| `short_name` | Dataset short name (join key to datasets.short_name) |  |
| `domain` | Dataset domain (early_language or cognitive_development) |  |
| `meta_citation` | Citation for the meta-analysis supplied by MetaLab |  |
| `doi_meta_source` | DOI supplied in the MetaLab registry |  |
| `sheet_status` | Availability of the source coding spreadsheet at release | live 2,179 (73.4%); unavailable_upstream 788 (26.6%) |
| `data_as_of` | Date of the source snapshot used for the meta-analysis |  |

### Reports, experiments and participant groups

| Variable | Definition | Summary |
|:--|:--|:--|
| `unique_row` | Row identifier within dataset (character index) |  |
| `study_ID` | Primary report identifier as coded by MetaLab |  |
| `long_cite` | Long citation |  |
| `short_cite` | Short citation |  |
| `peer_reviewed` | Indicates whether study is from a peer-reviewed publication | yes 2,659 (89.6%); no 289 (9.7%); missing 19 (0.6%) |
| `coder` | Person(s) who coded entry |  |
| `expt_num` | Experiment/study number in study (for later identification of corresponding effect size in study) |  |
| `expt_condition` | Identifier of condition within same experiment number (for later identification of corresponding effect size in study) |  |
| `same_infant` | Identifier of group of infants within a study (for determining if effect sizes in multiple rows are statistically independent) |  |
| `same_infant_calc` | Participant group identifier within a meta-analysis |  |
| `metalab_year` | Year parsed by MetaLab from the study identifier |  |

### Participants

| Variable | Definition | Summary |
|:--|:--|:--|
| `participant_design` | Indicates the groups that are the comparison of interest for effect size | within_two 1,583 (53.4%); within_one 1,212 (40.8%); between 172 (5.8%) |
| `native_lang` | Participants' native language(s) |  |
| `infant_type` | Development characteristic of experiment participants |  |
| `group_name_1` | Name of participant group |  |
| `group_name_2` | Name of participant group |  |
| `n_1` | Number of participants in group | median 20 [15, 30]; range 4-5,070 |
| `n_2` | Number of participants in group | median 16 [12, 24]; range 4-96; missing 2,703 |
| `mean_age_1` | Mean age of participants in group in days (1 month = 30.44 days; 1 year = 365.25 days) |  |
| `mean_age_2` | Mean age of participants in group in days (1 month = 30.44 days; 1 year = 365.25 days) |  |
| `age_range_1` | Difference between max age and min age of participants in days (1 month = 30.44 days; 1 year = 365.25 days) |  |
| `age_range_2` | Difference between max age and min age of participants in days (1 month = 30.44 days; 1 year = 365.25 days) |  |
| `n_excluded_1` | Number participants excluded for any reason |  |
| `n_excluded_2` | Number participants excluded for any reason |  |
| `mean_age` | Mean of mean_age_1 and mean_age_2 weighted by n_1 and n_2 |  |
| `n` | Mean of the group sizes when both are present |  |
| `mean_age_months` | Mean_age converted from days to months (/30.44) | median 10 [6, 18]; range 0-336; missing 4 |

### Effect-size calculations

| Variable | Definition | Summary |
|:--|:--|:--|
| `corr_imputed` | Coded or imputed within-participant correlation |  |
| `d_calc` | Calculated Cohen's d |  |
| `d_var_calc` | Calculated Cohen's d variance |  |
| `g_calc` | Calculated Hedges' g |  |
| `g_var_calc` | Variance of calculated Hedges' g |  |
| `r_calc` | Calculated Pearson's r |  |
| `r_var_calc` | Variance of calculated Pearson's r |  |
| `z_calc` | Calculated Fisher's z |  |
| `z_var_calc` | Variance of calculated Fisher's z (1/(n_1-3)) |  |
| `log_odds_calc` | Calculated log odds ratio (d * pi/sqrt(3)) |  |
| `log_odds_var_calc` | Variance of calculated log odds ratio |  |
| `es_method` | Which branch of the effect-size decision tree produced this row's estimates | group_means_two 941 (31.7%); group_means_one 755 (25.4%); d_two 374 (12.6%); r_one 226 (7.6%); between 172 (5.8%); remaining 499 (16.8%) |
| `all_mod` | Constant empty string; legacy no-moderator grouping column |  |
| `used_imputed_corr` | Whether the estimate uses an imputed paired correlation | TRUE 494 (16.6%) |

### Coded measurements and moderators

| Variable | Definition | Summary |
|:--|:--|:--|
| `response_mode` | Way of measuring reponse in experiment |  |
| `exposure_phase` | Type of pre-test exposure phase |  |
| `metalab_method` | Experimental paradigm |  |
| `dependent_measure` | Type of dependent measure used in experiment |  |
| `x_1` | Mean of dependent variable for group |  |
| `x_2` | Mean of dependent variable for group |  |
| `SD_1` | Standard deviation of dependent variable for group |  |
| `SD_2` | Standard deviation of dependent variable for group |  |
| `t` | T-statistic for the comparison of interest as specified in participant_design |  |
| `F` | F-statistic for the comparison of interest as specified in participant_design (main effect comparing two measures) |  |
| `r` | Pearson's correlation coeffecient used to calculate effect size. |  |
| `d` | Cohen's d effect size measure |  |
| `d_var` | Cohen's d effect size variance |  |
| `corr` | Correlation between measures for participant_design within_two |  |
| `test_lang` | Testing language compared to infants' native language |  |
| `stimuli_link` | Link to stimulus material (ideally with documentation) |  |
| `data_link` | Link to dataset (ideally with documentation) |  |
| `gender_1` | Proportion of female participants |  |
| `gender_2` | Proportion of female participants |  |
| `num_trials` | Number of trials |  |
| `special_cases_measures` | Column to list variables for special cases of ES calculation |  |
| `x_dif` | Mean paired difference |  |
| `SD_dif` | Standard deviation of paired differences |  |
| `contrast_sampa` | Phonetic contrast in sampa notation |  |
| `audio_condition` | Audio condition |  |
| `speaker` | Audio source |  |
| `speech_type` | Is the speech filtered? |  |
| `object_stimulus` | Actual objects or on paper? |  |
| `cue_type` | Pointing? visual gaze? |  |
| `N_AFC` | How many alternatives? |  |
| `mean_comprehension_vocab` | Mean receptive vocabulary |  |
| `mean_production_vocab` | Mean expressive vocabulary |  |
| `pointing_modality` | Production or comprehension |  |
| `motive` | Declarative, imperative or general |  |
| `correlation_type` | Longitudinal or concurrent |  |
| `condition_type` | Critical or control |  |
| `stimulus_naturalness` | Is the speech stimulus a natural recording, a processed natural recording, or synthesized? |  |
| `contrast_pseudoIPA` | Phonetic contrast in pseudo-IPA |  |
| `sampa_comments` | Comments about sampa coding |  |
| `counterbalanced` | Were auditory stimuli counterbalanced? |  |
| `backness` | Phonological difference in backness |  |
| `height` | Phonological difference in height |  |
| `nasality` | Phonological difference in nasality |  |
| `roundness` | Phonological difference in roundness |  |
| `tenseness` | Phonological difference in tenseness |  |
| `length` | Phonological difference in length |  |
| `F1_1` | First formant of vowel or consonant 1 |  |
| `F2_1` | Second formant of vowel or consonant 1 |  |
| `F1_2` | First formant of vowel or consonant 2 |  |
| `F2_2` | Second formant of vowel or consonant 2 |  |
| `duration_word_1` | Duration of word 1 |  |
| `duration_word_2` | Duration of word 2 |  |
| `duration_vowel_1` | Duration of vowel 1 |  |
| `duration_vowel_2` | Duration of vowel 2 |  |
| `peripherality` | 1 = vowel 2 is peripheral to vowel 1, if 0 = vowel 1 is peripheral to vowel 2 |  |
| `Linguistic` | Linguistic manipulation of words in passages |  |
| `words_to_passage` | Is testing conducted from words to passages or vice versa? |  |
| `edge_alignment` | Edge alignment of words in passages |  |
| `familiarization_voice` | Gender of voice used in familiarization |  |
| `familiarization_register` | IDS or ADS used in familiarization |  |
| `familiarization_affect` | Affect used in familiarization |  |
| `test_voice` | Gender of voice used in test |  |
| `test_register` | IDS or ADS used in test |  |
| `indexical` | Indexical features varied |  |
| `rule.type` | Type of abstract rule |  |
| `repetitions` | Phonotactics |  |
| `types` | Phonotactics |  |
| `tokens` | Phonotactics |  |
| `expt_condition2` | Additional experimental condition |  |
| `word_round` | Symbolism |  |
| `word_spiky` | Symbolism |  |
| `multiple_age_groups_younger_older` | Inworddb |  |
| `replication` | StatSeg |  |
| `native` | Inworddb |  |
| `label_present` | Categorization bias MA - Is there a label in the categorization question? (e.g. "find another dax" vs. "find another one") |  |
| `instruction_code` | Categorization bias - What language was used in the categorization question? |  |
| `taxonomic_type` | Categorization bias - What is the semantic level of the categorization judgement? |  |
| `tokens_per_trial` | Number of items (e.g. words) in each trial |  |
| `word_types_per_cond` | Number of different word types in each condition (familiar, novel), regardless of whether all types appear in each trial or not |  |
| `publication_type` | Type of publication (paper, report, conference presentation, thesis, etc) |  |
| `main_or_baseline_study` | Whether the experiment was the main goal of the study or used as baseline to test other things (e.g. to test mispronunciations, or recognition with accented speech) |  |
| `Modality` | Abstract Rule Learning MA - Whether or not spoken syllables are used in the stimuli |  |
| `Semantics` | Abstract Rule Learning MA - Whether or not the stimuli are likely to be meaningful to the infant. |  |
| `TrainingRule` | Abstract Rule Learning MA - Repetition Rule patterns that was used in training trials |  |
| `Speech` | Abstract Rule Learning MA - Description unavailable. |  |
| `Nonspeech` | Abstract Rule Learning MA - Description unavailable. |  |
| `CorrectPronunciation` | Mispronunciation MA - Whether the pronunciation was correct. |  |
| `Mispronunciation` | Mispronunciation MA - Whether the pronunciation was incorrect. |  |
| `is_correct` | Mispronunciation MA - Identifier of whether condition is correct. |  |
| `n_feature` | Mispronunciation MA - The number of phonological features changed between the correct pronunciation and the mispronunciation |  |
| `type_feature` | Mispronunciation MA - Label that codes for the type of mispronunciations tested in the entire experiment. |  |
| `mispron_location` | Mispronunciation MA - Indicates the position within the word where the mispronunciation occured. |  |
| `scenarios` | Prosocial agents MA - Description not available. |  |
| `Hamlin_Lab` | Prosocial agents MA - Description not available. |  |
| `stimuli_type` | Statistical word segm MA - Description not available. |  |
| `minimal_pairs` | Switch MA - Description not available. |  |
| `cues_present` | Switch MA - Description not available. |  |
| `word_typicality` | Switch MA - Description not available. |  |
| `ME_trial_type` | Familiar-Novel (FN) or Novel-Novel (NN) paradigm |  |
| `preceding` | Preceding stimulus or condition |  |
| `task_difficulty` | Task difficulty |  |
| `median_production_vocab` | Median expressive vocabulary |  |
| `sentence_structure` | Structure of the stimulus sentence |  |
| `agent_argument_type` | Type of syntactic argument denoting the agent |  |
| `patient_argument_type` | Type of syntactic argument denoting the patient |  |
| `stimuli_modality` | Sensory modality of the stimuli |  |
| `stimuli_actor` | Actor depicted in the stimulus |  |
| `transitive_event` | Transitive event depicted in the stimulus |  |
| `intransitive_event` | Intransitive event depicted in the stimulus |  |
| `presentation_type` | Type of stimulus presentation |  |
| `character_identification` | Character identification task or condition |  |
| `practice_phase` | Practice phase |  |
| `test_mass_or_distributed` | Massed or distributed test trials |  |
| `n_train_test_pair` | Number of training and test pairs |  |
| `n_test_trial_per_pair` | Number of test trials per pair |  |
| `n_repetitions_sentence` | Number of repetitions of the sentence |  |
| `n_repetitions_video` | Number of repetitions of the video |  |
| `learning_domain` | Learning domain |  |
| `live_video` | Live or video presentation |  |
| `task` | Experimental task |  |
| `rhythm_class` | Rhythm class of the languages or varieties compared |  |
| `speech_manip` | Manipulation of the speech stimulus |  |
| `percentV` | Percentage of speech duration occupied by vocalic intervals |  |
| `deltaC` | Standard deviation of consonantal interval durations |  |
| `deltaV` | Standard deviation of vocalic interval durations |  |
| `VarcoV` | Normalised variability of vocalic interval durations |  |
| `nPVI_V` | Normalised pairwise variability index for vocalic intervals |  |
| `rPVI_C` | Raw pairwise variability index for consonantal intervals |  |
