# Publish RMAJournal (all free)

The package is built and passes `R CMD check --as-cran` with 0 errors and 0 warnings.
The ready-to-upload file is `RMAJournal_0.1.0.tar.gz` on your Desktop.

## 1. GitHub
1. Make a GitHub account. Use the username **jmpgg1011-sketch**, or pick another and replace `jmpgg1011-sketch` in `DESCRIPTION` (the URL and BugReports lines) and in `README.md`.
2. Make a new **public** repository called `RMAJournal`. Leave it empty: no README and no licence.
3. In PowerShell, run:

       cd "$env:USERPROFILE\OneDrive\Desktop\RMAJournal"
       git remote add origin https://github.com/jmpgg1011-sketch/RMAJournal.git
       git push -u origin main

4. Anyone can now install it:

       remotes::install_github("jmpgg1011-sketch/RMAJournal")

## 2. CRAN
1. Rebuild the package in RStudio: Build > Build Source Package.
2. Go to https://cran.r-project.org/submit.html and upload `RMAJournal_0.1.0.tar.gz`. Paste the contents of `cran-comments.md` into the comments box.
3. Open the email CRAN sends to **jmpgg1011@gmail.com** and click the confirm link.
4. Wait for the review, which usually takes 2 to 10 days. Fix anything CRAN asks for and resubmit.
5. After it is accepted, anyone can install it with `install.packages("RMAJournal")`.
