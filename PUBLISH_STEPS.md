# Publish RMAJournal (all free)

The package is built and passes `R CMD check --as-cran` with 0 errors and 0 warnings.
The ready-to-upload file is `RMAJournal_0.1.0.tar.gz` on your Desktop.

## 1. GitHub
1. Make a GitHub account. Use the username **rmajournal-dev**, or pick another and replace `rmajournal-dev` in `DESCRIPTION` (the URL and BugReports lines) and in `README.md`.
2. Make a new **public** repository called `RMAJournal`. Leave it empty: no README and no licence.
3. In PowerShell, run:

       cd "$env:USERPROFILE\OneDrive\Desktop\RMAJournal"
       git remote add origin https://github.com/rmajournal-dev/RMAJournal.git
       git push -u origin main

4. Anyone can now install it:

       remotes::install_github("rmajournal-dev/RMAJournal")

## 2. CRAN
1. Before you submit, put a real person's first and last name in `Authors@R` in `DESCRIPTION`. CRAN rejects made-up maintainer names like "RMA Journal".
2. Rebuild the package in RStudio: Build > Build Source Package.
3. Go to https://cran.r-project.org/submit.html and upload `RMAJournal_0.1.0.tar.gz`. Paste the contents of `cran-comments.md` into the comments box.
4. Open the email CRAN sends to **jmpgg1011@gmail.com** and click the confirm link.
5. Wait for the review, which usually takes 2 to 10 days. Fix anything CRAN asks for and resubmit.
6. After it is accepted, anyone can install it with `install.packages("RMAJournal")`.
