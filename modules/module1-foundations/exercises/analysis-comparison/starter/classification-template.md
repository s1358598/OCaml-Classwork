# Analysis Classification Exercise

## Instructions
For each code snippet in `code-samples.md`, fill in the table below.

**Objective categories:** Correctness, Security, Performance
**Detection method:** Static, Dynamic, Both

---

| Snippet | Issue Description | Objective | Detection Method | Explanation |
|---------|-------------------|-----------|-----------------|-------------|
| 1 | SQL Injection | Security  | Static  | allows a bad actor to input a SQL injection  |
| 2 | Unreachable code  | Correctness  | Static |console.log appears after a return statement and will never execute  |
| 3 | Unhandled Exception | Correctness |Both  | doesn't deal with scenario where numbers is an empty list  |
| 4 | Buffer Overflow  | Security  | Static  | the code never writes the null termination |
| 5 | Off-by-One  | Correctness | Static | loop iterates 1 past the last valid index  |
| 6 | exponential time complexity  | Performance | Both| dynamic profiling shows the blow-up  |
| 7 | resource leak | Correctness | Static | a file descriptor is leaked since FileInputStream is never closed |
| 8 | Command Injection | Security | Static | since user_input is concatenated directly into a shell command, an attacker can inject an attack|
| 9 | Unbounded Memory Growth / Memory Leak | Performance | Dynamic | The cache object accumulates entries forever with no eviction policy, leading memory to grow until the process crashes or is killed. |
| 10 | Unreachable Code | Correctness | Static | result.clear() appears after return  |
| 11 | Missing Transaction | Correctness | Both | If deposit is thrown after withdrawal, the amount is lost. |
| 12 | Inefficient | Performance | Static | Use a linear search instead of a nested loop (to get O(n) instead of O(n^2)) |
| 13 | Cross-Site Scripting | Security | Static | Assigning untrusted userInput to innerHTML executes any embedded <script> tags ir event-handler attributes| 
| 14 | Unhandled Exception | Correctness | Both | If divisor is 0, the first iteration raises ZeroDivisionError and no results are returned. The function should validate divisor != 0 or handle the exception. |
| 15 | Dangling Pointer | Correctness | Static | You shouldn't return the address of arr because it will cause a pointer to receive invalid memory. |

---

## Summary Questions

### How many snippets had Correctness issues? 8
### How many had Security issues? 4
### How many had Performance issues? 3

### Which issues are best caught by static analysis? Why? Static analysis is used for anything structurally visible in the code without running it, like unreachable code, injection vulnerabilities, memory or pointer errors, and off-by-one errors.


### Which issues require dynamic analysis? Why? Dynamic analysis is needed when the bug depends on values, timing, or accumulation over time. Unbounded memory growth or exponential performance are good examples of when dynamic analysis should be used.

