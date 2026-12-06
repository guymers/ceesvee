
`benchmark/Jmh/run -i 10 -wi 5 -f 1 -t 2 ceesvee.benchmark.ParserBenchmark`

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1
Benchmark                      Mode  Cnt    Score   Error  Units
ParserBenchmark.ceesvee        avgt   10  100.825 ± 0.167  us/op
ParserBenchmark.ceesveeVector  avgt   10   67.653 ± 0.433  us/op
ParserBenchmark.scalaCsv       avgt   10  799.709 ± 1.305  us/op
ParserBenchmark.univocity      avgt   10  199.398 ± 0.421  us/op
```

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1+2-jvmci-25.6-b29
Benchmark                      Mode  Cnt    Score   Error  Units
ParserBenchmark.ceesvee        avgt   10   97.750 ± 0.391  us/op
ParserBenchmark.ceesveeVector  avgt   10   69.176 ± 0.246  us/op
ParserBenchmark.scalaCsv       avgt   10  690.837 ± 1.775  us/op
ParserBenchmark.univocity      avgt   10  197.048 ± 0.280  us/op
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
