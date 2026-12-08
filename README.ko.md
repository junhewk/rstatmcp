# rstatmcp

CRAN에 공개되면 다음 명령으로 설치할 수 있습니다.

```r
install.packages("rstatmcp")
library(rstatmcp)
connect()
add_data()
review()
```

Windows에서는 패키지를 업데이트하기 전에 Claude와 ChatGPT를 완전히 종료하세요.

RStudio에서 `connect()`로 ChatGPT Work 또는 Claude Cowork에 연결하세요. ChatGPT에 연결할 때는 `~/.agents/plugins/marketplace.json` 파일을 갱신할지 확인합니다. `add_data()`에서 CSV 파일을 선택하고 AI에 보여 줄 열을 저장하세요. 앱에 `describe_data`를 호출하고 분석을 연습해 달라고 요청하세요. 앱이 분석을 요청하면 `review()`에서 실제 자료로 실행할지 결정할 수 있습니다.

앱에 등록된 `rstatmcp` 도구를 사용하세요. `add_data()`에서 저장하면 로컬 소켓 연결이 열리고 AI가 이 R 세션에서 연습 코드를 실행하고 변수를 만들 수 있습니다. `~/rstatmcp-results`의 `practice` 폴더에 연습 파일을, `log.csv`에 검토 기록을 저장합니다. `practice_data()`로 연습 자료를 직접 만들 수 있습니다.

콘솔은 R 세션의 언어를 따릅니다. `options(rstatmcp.language = "ko")`로 한국어를, `options(rstatmcp.language = "en")`으로 영어를 선택할 수 있습니다. Windows에서는 아직 테스트하지 않았습니다.

## 자료 보호 범위

AI에는 선택한 열의 설명, 연습 결과, 요청 상태가 전달됩니다. R 세션은 CSV의 암호화 사본을 보관합니다. 파일에 접근할 수 있는 앱이나 코드는 원본을 직접 열 수 있습니다. 연습용 R 작업 공간에는 실제 자료를 두지 말고, 실행을 승인하기 전에 코드를 확인하세요. macOS에서는 실제 분석을 샌드박스에서 실행합니다. Linux와 Windows에는 이 샌드박스가 없습니다. 저장된 결과는 공유하기 전에 확인하세요.
