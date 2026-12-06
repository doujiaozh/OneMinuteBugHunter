\# OneMinuteBugHunter



A ultra-fast static code analyzer written in pure C.



\## Performance

\- Scanned Files: \*\*229\*\*

\- Lines of Code: \*\*55587\*\*

\- Total Time: \*\*261.303 ms\*\*

\- Threads: \*\*8\*\*



\## Features

\- Multi-threaded scanning using memory-mapped files (`mmap`)

\- Detects: `NULL\_DEREF`, `INTEGER\_OVERFLOW`, `OVERLAP\_COPY`

\- Zero third-party static analysis frameworks used



\## Usage

```bat

cd /d F:\\Code\\ZeroBug\\OneMinuteBugHunter

build.bat

run.bat F:\\Code

