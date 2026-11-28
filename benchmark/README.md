
`benchmark/Jmh/run -i 10 -wi 5 -f 1 -t 2 ceesvee.benchmark.ParserBenchmark`

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1
Benchmark                      Mode  Cnt    Score    Error  Units
ParserBenchmark.ceesvee        avgt   10  150.063 ±  0.504  us/op
ParserBenchmark.ceesveeVector  avgt   10   92.025 ±  0.248  us/op
ParserBenchmark.scalaCsv       avgt   10  813.448 ± 17.143  us/op
ParserBenchmark.univocity      avgt   10  201.016 ±  2.074  us/op
```

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1+2-jvmci-25.6-b29
Benchmark                      Mode  Cnt    Score    Error  Units
ParserBenchmark.ceesvee        avgt   10  121.818 ±  0.271  us/op
ParserBenchmark.ceesveeVector  avgt   10  527.190 ±  1.571  us/op
ParserBenchmark.scalaCsv       avgt   10  691.333 ±  0.545  us/op
ParserBenchmark.univocity      avgt   10  196.866 ±  0.418  us/op
```

`benchmark/Jmh/run -i 10 -wi 5 -f 1 -t 2 ceesvee.benchmark.DecoderBenchmark`

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1
Benchmark                   Mode  Cnt  Score    Error  Units
DecoderBenchmark.ceesvee    avgt   10  0.049 ±  0.001  us/op
DecoderBenchmark.univocity  avgt   10  0.006 ±  0.001  us/op
```

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1+2-jvmci-25.6-b29
Benchmark                   Mode  Cnt  Score    Error  Units
DecoderBenchmark.ceesvee    avgt   10  0.031 ±  0.001  us/op
DecoderBenchmark.univocity  avgt   10  0.006 ±  0.001  us/op
```

`benchmark/Jmh/run -i 10 -wi 5 -f 1 -t 2 ceesvee.benchmark.WriterBenchmark`

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1
Benchmark                                          Mode  Cnt    Score    Error  Units
WriterBenchmark.ceesveeEncodeWithHeader            avgt   10  138.902 ±  0.594  us/op
WriterBenchmark.ceesveeFieldsToLine                avgt   10   85.297 ±  0.225  us/op
WriterBenchmark.ceesveeFieldsToLineWithoutQuoting  avgt   10   45.930 ±  0.068  us/op
```

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1+2-jvmci-25.6-b29
Benchmark                                          Mode  Cnt    Score    Error  Units
WriterBenchmark.ceesveeEncodeWithHeader            avgt   10  119.112 ±  0.290  us/op
WriterBenchmark.ceesveeFieldsToLine                avgt   10   79.826 ±  0.227  us/op
WriterBenchmark.ceesveeFieldsToLineWithoutQuoting  avgt   10   58.149 ±  0.131  us/op
```
