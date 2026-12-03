library(dBlockmodeling)

data("nyt", package = "dBlockmodeling")
fit <- tmklm(nyt, RC = 9, CC = 5, TLIMIT = 1)

print(fit$vaf)
print(table(fit$RP))  # row groups
print(table(fit$CP))  # column groups
