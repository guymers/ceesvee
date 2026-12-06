
`benchmark/Jmh/run -i 10 -wi 5 -f 1 -t 2 ceesvee.benchmark.ParserBenchmark`

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1
Benchmark                      Mode  Cnt    Score   Error  Units
ParserBenchmark.ceesvee        avgt   10  101.344 ± 0.348  us/op
ParserBenchmark.ceesveeVector  avgt   10   67.756 ± 0.144  us/op
ParserBenchmark.scalaCsv       avgt   10  799.899 ± 1.417  us/op
ParserBenchmark.univocity      avgt   10  201.306 ± 0.927  us/op
```

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1+2-jvmci-25.6-b29
Benchmark                      Mode  Cnt    Score   Error  Units
ParserBenchmark.ceesvee        avgt   10   98.344 ± 0.469  us/op
ParserBenchmark.ceesveeVector  avgt   10   66.999 ± 0.135  us/op
ParserBenchmark.scalaCsv       avgt   10  689.743 ± 0.754  us/op
ParserBenchmark.univocity      avgt   10  197.062 ± 0.761  us/op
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
WriterBenchmark.ceesveeEncodeWithHeader            avgt   10  95.873 ± 0.047  us/op
WriterBenchmark.ceesveeFieldsToLine                avgt   10  50.088 ± 0.043  us/op
WriterBenchmark.ceesveeFieldsToLineWithoutQuoting  avgt   10  38.478 ± 0.048  us/op
```

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1+2-jvmci-25.6-b29
Benchmark                                          Mode  Cnt   Score   Error  Units
WriterBenchmark.ceesveeEncodeWithHeader            avgt   10  86.219 ± 0.088  us/op
WriterBenchmark.ceesveeFieldsToLine                avgt   10  59.441 ± 0.423  us/op
WriterBenchmark.ceesveeFieldsToLineWithoutQuoting  avgt   10  40.454 ± 0.064  us/op
```
