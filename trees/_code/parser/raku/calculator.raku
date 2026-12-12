grammar Calculator {
    token TOP { <calc-op> }

    proto rule calc-op          {*}
          rule calc-op:sym<mult> { <num> '*' <num> }
          rule calc-op:sym<div>  { <num> '/' <num> }
          rule calc-op:sym<add>  { <num> '+' <num> }
          rule calc-op:sym<sub>  { <num> '-' <num> }
    token num { \d+ }
}

class Calculations {
    method TOP               ($/) { make $<calc-op>.made }
    method calc-op:sym<mult> ($/) { make [*] $<num> }
    method calc-op:sym<div>  ($/) { make [/] $<num> }
    method calc-op:sym<add>  ($/) { make [+] $<num> }
    method calc-op:sym<sub>  ($/) { make [-] $<num> }
}

say '2+2 = ' ~ Calculator.parse('2+2', actions => Calculations).made;
say '2*3 = ' ~ Calculator.parse('2*3', actions => Calculations).made;
say '2*2+3 parsed: ' ~ so Calculator.parse('2*2+3');
