usethis::proj_activate("E:/data/Projects/AI_4_TOGO/usecase_ecobank_TOGO/3_ecobank_togo—deeplearning_Customers_churn/computation/R/III_ecobank_togo—deeplearning_Customers_churn")

usethis::proj_get()   # check you are in the right folder

#3. Initialise Git and commit
usethis::use_git()    # accept the first commit

#4. Check which GitHub account R uses
usethis::git_sitrep()

#5. Create the repo and upload everything
usethis::use_github()

#7. Finish the repo page

usethis::use_readme_md()
usethis::use_mit_license("AI for Togo")