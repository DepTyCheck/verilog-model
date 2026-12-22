-- Seed: 5717008291021389449,413211961850910359

library ieee;
use ieee.std_logic_1164.all;

entity tceyyexd is
  port (hohkyuqkbs : linkage severity_level; dstkvyiq : in integer; shn : in std_logic; basvv : linkage bit_vector(2 to 0));
end tceyyexd;

architecture encaxaqtyg of tceyyexd is
  
begin
  
end encaxaqtyg;

library ieee;
use ieee.std_logic_1164.all;

entity e is
  port (ijftpuh : out std_logic; gnnudyuhe : in integer);
end e;

library ieee;
use ieee.std_logic_1164.all;

architecture usu of e is
  signal u : bit_vector(2 to 0);
  signal gxcpvw : std_logic;
  signal eaf : severity_level;
  signal ribgvs : bit_vector(2 to 0);
  signal jjwuq : std_logic;
  signal camum : severity_level;
  signal ll : bit_vector(2 to 0);
  signal cuza : integer;
  signal wou : severity_level;
  signal twnqj : bit_vector(2 to 0);
  signal fpmeynveep : std_logic;
  signal tqtd : severity_level;
begin
  ushxhrec : entity work.tceyyexd
    port map (hohkyuqkbs => tqtd, dstkvyiq => gnnudyuhe, shn => fpmeynveep, basvv => twnqj);
  bjspsfb : entity work.tceyyexd
    port map (hohkyuqkbs => wou, dstkvyiq => cuza, shn => ijftpuh, basvv => ll);
  cdy : entity work.tceyyexd
    port map (hohkyuqkbs => camum, dstkvyiq => cuza, shn => jjwuq, basvv => ribgvs);
  ekqija : entity work.tceyyexd
    port map (hohkyuqkbs => eaf, dstkvyiq => gnnudyuhe, shn => gxcpvw, basvv => u);
  
  -- Single-driven assignments
  cuza <= gnnudyuhe;
  
  -- Multi-driven assignments
  gxcpvw <= ijftpuh;
  ijftpuh <= 'X';
end usu;

entity f is
  port (nvom : inout time; ndrmqlorgi : buffer real);
end f;

library ieee;
use ieee.std_logic_1164.all;

architecture whjfe of f is
  signal yfibelpty : bit_vector(2 to 0);
  signal bxgfflwedu : std_logic;
  signal wemcjjf : integer;
  signal lim : severity_level;
begin
  yq : entity work.tceyyexd
    port map (hohkyuqkbs => lim, dstkvyiq => wemcjjf, shn => bxgfflwedu, basvv => yfibelpty);
  
  -- Multi-driven assignments
  bxgfflwedu <= bxgfflwedu;
  bxgfflwedu <= 'U';
end whjfe;



-- Seed after: 5030462948122780773,413211961850910359
