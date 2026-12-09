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

RStudio에서 `connect()`로 ChatGPT Work 또는 Claude Cowork에 연결하세요. ChatGPT에 연결할 때는 `~/.agents/plugins/marketplace.json` 파일을 갱신할지 확인합니다. 플러그인이 이미 설치되어 있고 도구가 작동하지 않으면 "..." 메뉴에서 Uninstall을 선택한 다음 Install을 선택하세요. `add_data()`에서 CSV 파일을 선택하고 사용할 열과 자료 유형을 저장하세요. 앱에 `describe_data`를 호출하고 분석을 연습해 달라고 요청하세요.

R은 반올림한 요약으로 가상의 사람 자료를 만들고, 사람 절반에서 열 사이의 관계를 추정합니다. AI는 대략적인 결과를 알 수 있습니다. `review()`에서 연습 중 발견한 결과를 나머지 절반으로 확인하거나, 연습 전에 정한 분석을 전체 자료로 실행할 수 있습니다. 어느 한쪽이라도 100명 미만이면 열마다 독립적으로 연습 자료 200행을 만들고 실제 분석에는 전체 자료를 사용합니다.

한 사람이 여러 행에 있고 사람 번호를 표시하면, 미리보기에 사람마다 값이 하나라고 표시된 열은 연습 자료에서도 같은 사람의 모든 행에 같은 값을 사용합니다.

앱에 등록된 `rstatmcp` 도구를 사용하세요. `add_data()`에서 저장하면 로컬 소켓 연결이 열리고 AI가 이 R 세션에서 연습 코드를 실행하고 변수를 만들 수 있습니다. `~/rstatmcp-results`의 `practice` 폴더에 연습 파일을, `log.csv`에 검토 기록을 저장합니다. `practice_data()`로 연습 자료를 직접 만들 수 있습니다.

콘솔은 R 세션의 언어를 따릅니다. `options(rstatmcp.language = "ko")`로 한국어를, `options(rstatmcp.language = "en")`으로 영어를 선택할 수 있습니다.

0.4.0에서 Windows의 RStudio와 ChatGPT Work 간 연결을 테스트했습니다. CRAN의 R 패키지는 서명되어 있지 않아 Windows의 Smart App Control이 패키지의 컴파일된 파일을 차단할 수 있습니다. 파일별로 예외를 둘 수 없습니다. 이 설정을 끄면 PC 전체의 보호 수준이 낮아집니다. 설정을 변경할지는 사용자가 결정합니다.

## 자료 보호 범위

AI에는 선택한 열의 설명, 연습 결과, 요청 상태가 전달됩니다. R 세션은 CSV의 암호화 사본을 보관합니다. 파일에 접근할 수 있는 앱이나 코드는 원본을 직접 열 수 있습니다. 연습용 R 작업 공간에는 실제 자료를 두지 말고, 실행을 승인하기 전에 코드를 확인하세요. macOS에서는 실제 분석을 샌드박스에서 실행합니다. Linux와 Windows에는 이 샌드박스가 없습니다. 저장된 결과는 공유하기 전에 확인하세요.
