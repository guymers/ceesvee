
`benchmark/Jmh/run -i 10 -wi 5 -f 1 -t 2 ceesvee.benchmark.ParserBenchmark`

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1
Benchmark                      Mode  Cnt    Score   Error  Units
ParserBenchmark.ceesvee        avgt   10   93.626 ± 2.972  us/op
ParserBenchmark.ceesveeVector  avgt   10   64.626 ± 0.149  us/op
ParserBenchmark.scalaCsv       avgt   10  837.146 ± 3.711  us/op
ParserBenchmark.univocity      avgt   10  200.703 ± 0.889  us/op
```

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1+2-jvmci-25.6-b29
Benchmark                      Mode  Cnt    Score   Error  Units
ParserBenchmark.ceesvee        avgt   10   87.620 ± 0.679  us/op
ParserBenchmark.ceesveeVector  avgt   10   65.926 ± 0.170  us/op
ParserBenchmark.scalaCsv       avgt   10  698.670 ± 1.259  us/op
ParserBenchmark.univocity      avgt   10  196.420 ± 0.612  us/op
```

`benchmark/Jmh/run -i 10 -wi 5 -f 1 -t 2 ceesvee.benchmark.DecoderBenchmark`

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1
Benchmark                   Mode  Cnt    Score   Error  Units
DecoderBenchmark.ceesvee    avgt   10   47.020 ± 0.060  ns/op
DecoderBenchmark.univocity  avgt   10  110.780 ± 0.312  ns/op
```

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1+2-jvmci-25.6-b29
Benchmark                   Mode  Cnt   Score   Error  Units
DecoderBenchmark.ceesvee    avgt   10  29.373 ± 0.063  ns/op
DecoderBenchmark.univocity  avgt   10  89.213 ± 0.058  ns/op
```

`benchmark/Jmh/run -i 10 -wi 5 -f 1 -t 2 ceesvee.benchmark.WriterBenchmark`

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1
Benchmark                                          Mode  Cnt   Score   Error  Units
WriterBenchmark.ceesveeEncodeWithHeader            avgt   10  91.479 ± 0.254  us/op
WriterBenchmark.ceesveeFieldsToLine                avgt   10  48.044 ± 1.808  us/op
WriterBenchmark.ceesveeFieldsToLineWithoutQuoting  avgt   10  32.952 ± 0.136  us/op
```

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1+2-jvmci-25.6-b29
Benchmark                                          Mode  Cnt   Score   Error  Units
WriterBenchmark.ceesveeEncodeWithHeader            avgt   10  89.787 ± 0.475  us/op
WriterBenchmark.ceesveeFieldsToLine                avgt   10  52.621 ± 0.158  us/op
WriterBenchmark.ceesveeFieldsToLineWithoutQuoting  avgt   10  38.066 ± 0.069  us/op
```
