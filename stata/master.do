* master.do — cd to the project root, then:  do stata/master.do
clear all
set more off
capture log close
capture mkdir "output"
log using "output/stata_log.smcl", replace
do "stata/00_config.do"
do "stata/01_clean.do"
do "stata/02_analysis.do"
log close
