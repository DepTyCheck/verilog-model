-- Seed: 10573685191209344277,15087613411792430773

library ieee;
use ieee.std_logic_1164.all;

entity ip is
  port (yyc : inout std_logic_vector(3 downto 2); bh : linkage boolean_vector(1 to 3));
end ip;

architecture cz of ip is
  
begin
  -- Multi-driven assignments
  yyc <= yyc;
  yyc <= "XL";
  yyc <= "1U";
  yyc <= ('X', 'Z');
end cz;

library ieee;
use ieee.std_logic_1164.all;

entity s is
  port (ltlmqj : in std_logic; yqsrzz : linkage std_logic; nmum : linkage std_logic; plaahck : buffer character);
end s;

library ieee;
use ieee.std_logic_1164.all;

architecture huop of s is
  signal awrkgkxywl : boolean_vector(1 to 3);
  signal apgejhhd : boolean_vector(1 to 3);
  signal jqwghz : std_logic_vector(3 downto 2);
  signal lhfg : boolean_vector(1 to 3);
  signal k : boolean_vector(1 to 3);
  signal ldyzvdcsf : std_logic_vector(3 downto 2);
begin
  qfsmkelwk : entity work.ip
    port map (yyc => ldyzvdcsf, bh => k);
  bnxf : entity work.ip
    port map (yyc => ldyzvdcsf, bh => lhfg);
  jjzwv : entity work.ip
    port map (yyc => jqwghz, bh => apgejhhd);
  iqcdw : entity work.ip
    port map (yyc => ldyzvdcsf, bh => awrkgkxywl);
  
  -- Single-driven assignments
  plaahck <= plaahck;
end huop;

entity lrbjv is
  port (vnljcgma : out integer; dnyz : buffer real);
end lrbjv;

library ieee;
use ieee.std_logic_1164.all;

architecture dxqdxq of lrbjv is
  signal az : boolean_vector(1 to 3);
  signal qmt : character;
  signal obkxkzh : std_logic;
  signal b : boolean_vector(1 to 3);
  signal uqv : std_logic_vector(3 downto 2);
begin
  gfmfxe : entity work.ip
    port map (yyc => uqv, bh => b);
  eb : entity work.s
    port map (ltlmqj => obkxkzh, yqsrzz => obkxkzh, nmum => obkxkzh, plaahck => qmt);
  vaazyljt : entity work.ip
    port map (yyc => uqv, bh => az);
  
  -- Single-driven assignments
  vnljcgma <= 8#4_2_1#;
  dnyz <= 1_3.3_4_2_1_1;
  
  -- Multi-driven assignments
  uqv <= uqv;
  uqv <= "WW";
  uqv <= uqv;
  obkxkzh <= obkxkzh;
end dxqdxq;



-- Seed after: 5952991342897094772,15087613411792430773
