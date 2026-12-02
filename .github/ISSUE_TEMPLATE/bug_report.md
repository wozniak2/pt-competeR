---
name: Bug report
about: Something does not work as documented
labels: bug
---

**What happened**
A short description of the problem and the function involved.

**Reproducible example**
```r
# smallest code that shows the problem
```

**Inputs**
City / region, GTFS feeds and OSM extract used (names and dates; no need to attach large files).

**Session**
Output of `sessionInfo()` and `rJava::.jcall("java/lang/System", "S", "getProperty", "java.version")`.
