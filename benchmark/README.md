
`benchmark/Jmh/run -i 10 -wi 5 -f 1 -t 2 ceesvee.benchmark.ParserBenchmark`

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1
Benchmark                      Mode  Cnt    Score   Error  Units
ParserBenchmark.ceesvee        avgt   10  101.395 ± 0.204  us/op
ParserBenchmark.ceesveeVector  avgt   10   71.564 ± 0.234  us/op
ParserBenchmark.scalaCsv       avgt   10  804.633 ± 2.043  us/op
ParserBenchmark.univocity      avgt   10  201.648 ± 0.475  us/op
```

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1+2-jvmci-25.6-b29
Benchmark                      Mode  Cnt    Score   Error  Units
ParserBenchmark.ceesvee        avgt   10   95.476 ± 0.339  us/op
ParserBenchmark.ceesveeVector  avgt   10  502.357 ± 3.020  us/op
ParserBenchmark.scalaCsv       avgt   10  690.650 ± 1.468  us/op
ParserBenchmark.univocity      avgt   10  198.360 ± 0.467  us/op
```

`benchmark/Jmh/run -i 10 -wi 5 -f 1 -t 2 ceesvee.benchmark.DecoderBenchmark`

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1
Benchmark                   Mode  Cnt    Score   Error  Units
DecoderBenchmark.ceesvee    avgt   10   46.129 ± 0.055  ns/op
DecoderBenchmark.univocity  avgt   10  107.692 ± 0.255  ns/op
```

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1+2-jvmci-25.6-b29
Benchmark                   Mode  Cnt    Score   Error  Units
DecoderBenchmark.ceesvee    avgt   10   30.127 ± 0.018  ns/op
DecoderBenchmark.univocity  avgt   10  109.852 ± 0.580  ns/op
```

`benchmark/Jmh/run -i 10 -wi 5 -f 1 -t 2 ceesvee.benchmark.WriterBenchmark`

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1
Benchmark                                          Mode  Cnt   Score   Error  Units
WriterBenchmark.ceesveeEncodeWithHeader            avgt   10  92.098 ± 0.234  us/op
WriterBenchmark.ceesveeFieldsToLine                avgt   10  50.401 ± 0.104  us/op
WriterBenchmark.ceesveeFieldsToLineWithoutQuoting  avgt   10  38.500 ± 0.143  us/op
```

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1+2-jvmci-25.6-b29
Benchmark                                          Mode  Cnt   Score   Error  Units
WriterBenchmark.ceesveeEncodeWithHeader            avgt   10  83.404 ± 0.160  us/op
WriterBenchmark.ceesveeFieldsToLine                avgt   10  59.292 ± 0.162  us/op
WriterBenchmark.ceesveeFieldsToLineWithoutQuoting  avgt   10  39.941 ± 0.060  us/op
```
