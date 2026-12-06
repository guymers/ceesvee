
`benchmark/Jmh/run -i 10 -wi 5 -f 1 -t 2 ceesvee.benchmark.ParserBenchmark`

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1
Benchmark                      Mode  Cnt    Score   Error  Units
ParserBenchmark.ceesvee        avgt   10   89.239 ± 0.119  us/op
ParserBenchmark.ceesveeVector  avgt   10   64.802 ± 0.222  us/op
ParserBenchmark.scalaCsv       avgt   10  795.997 ± 2.400  us/op
ParserBenchmark.univocity      avgt   10  200.799 ± 0.425  us/op
```

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1+2-jvmci-25.6-b29
Benchmark                      Mode  Cnt    Score   Error  Units
ParserBenchmark.ceesvee        avgt   10   91.244 ± 0.577  us/op
ParserBenchmark.ceesveeVector  avgt   10   67.647 ± 0.119  us/op
ParserBenchmark.scalaCsv       avgt   10  687.668 ± 0.787  us/op
ParserBenchmark.univocity      avgt   10  194.827 ± 1.183  us/op
```

`benchmark/Jmh/run -i 10 -wi 5 -f 1 -t 2 ceesvee.benchmark.DecoderBenchmark`

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1
Benchmark                   Mode  Cnt    Score   Error  Units
DecoderBenchmark.ceesvee    avgt   10   49.401 ± 0.473  ns/op
DecoderBenchmark.univocity  avgt   10  112.597 ± 3.586  ns/op
```

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1+2-jvmci-25.6-b29
Benchmark                   Mode  Cnt   Score   Error  Units
DecoderBenchmark.ceesvee    avgt   10  30.939 ± 4.661  ns/op
DecoderBenchmark.univocity  avgt   10  94.016 ± 5.481  ns/op
```

`benchmark/Jmh/run -i 10 -wi 5 -f 1 -t 2 ceesvee.benchmark.WriterBenchmark`

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1
Benchmark                                          Mode  Cnt   Score   Error  Units
WriterBenchmark.ceesveeEncodeWithHeader            avgt   10  92.881 ± 0.083  us/op
WriterBenchmark.ceesveeFieldsToLine                avgt   10  47.788 ± 0.031  us/op
WriterBenchmark.ceesveeFieldsToLineWithoutQuoting  avgt   10  33.479 ± 0.026  us/op
```

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1+2-jvmci-25.6-b29
Benchmark                                          Mode  Cnt   Score   Error  Units
WriterBenchmark.ceesveeEncodeWithHeader            avgt   10  92.911 ± 1.440  us/op
WriterBenchmark.ceesveeFieldsToLine                avgt   10  53.011 ± 0.065  us/op
WriterBenchmark.ceesveeFieldsToLineWithoutQuoting  avgt   10  37.658 ± 0.226  us/op
```
