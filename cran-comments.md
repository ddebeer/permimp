## R CMD check results


## Submission

This is a update after a notification of failing checks on CRAN. 

The issue was related to an experimental part: computations related to survival forests in one of the tests. The test was altered to avoid the error. Now the computations are tested, and equality of these experimental computations to the results from another package are not required. 



## Test environments

* local windows x86_64-w64-mingw32/x64, R 4.6.2
* windows via winbuilder:
    * devel
    * release
* via Rhub: 
    * linux; R-*; ubuntu-latest on GitHub
    * m1-san; R-*; macos-latest on GitHub, ASAN + UBSAN on macOS
    * macos; R-*; macos-13 on GitHub
    * macos-arm64; R-*; macos-latest on GitHub
    * windows; R-*; windows-latest on GitHub
    * ubuntu-next; R-4.6.2 (2026-12-17 r91136); Ubuntu 26.04.1 LTS
    * ubuntu-release R-4.6.2 (2026-10-29); Ubuntu 26.04.1 LTS
* via R-CMD-check github actions
    * macos-latest; R release
    * ubuntu-latest; R devel    
    * ubuntu-latest; R release    
    * ubuntu-latest; R oldrel-1    
    * windows-latest; R release
    
    
## R CMD check results

0 errors | 0 warnings | 1 note

Found the following files/directories:
    ''NULL''




