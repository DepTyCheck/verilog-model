-- Seed: 13258214499115513891,14388069477362555709

entity ombv is
  port (xhqv : in real; pvfcy : buffer time; vome : buffer integer);
end ombv;

architecture epfgdxw of ombv is
  
begin
  -- Single-driven assignments
  vome <= 8#2036#;
  pvfcy <= pvfcy;
end epfgdxw;

entity jhdossln is
  port (jppdm : buffer time; ftmpouotk : out time);
end jhdossln;

architecture pvcxprdzl of jhdossln is
  
begin
  -- Single-driven assignments
  ftmpouotk <= 1 hr;
  jppdm <= 1 min;
end pvcxprdzl;

library ieee;
use ieee.std_logic_1164.all;

entity t is
  port (tx : in std_logic_vector(0 downto 1); ukxoqav : linkage time; lyt : buffer real; zokycystdc : in integer);
end t;

architecture ukgofrq of t is
  signal zp : integer;
  signal flkq : time;
  signal bk : real;
begin
  ydl : entity work.ombv
    port map (xhqv => bk, pvfcy => flkq, vome => zp);
end ukgofrq;

entity xpjdocib is
  port (zre : linkage integer);
end xpjdocib;

library ieee;
use ieee.std_logic_1164.all;

architecture tlbydkexvi of xpjdocib is
  signal jnue : time;
  signal pkjcjt : time;
  signal fbkmmmjaqx : integer;
  signal lna : real;
  signal zctdlalr : time;
  signal bynspwxnkz : std_logic_vector(0 downto 1);
begin
  mzusj : entity work.t
    port map (tx => bynspwxnkz, ukxoqav => zctdlalr, lyt => lna, zokycystdc => fbkmmmjaqx);
  rm : entity work.jhdossln
    port map (jppdm => pkjcjt, ftmpouotk => jnue);
  
  -- Single-driven assignments
  fbkmmmjaqx <= 2_3_3_1_2;
end tlbydkexvi;



-- Seed after: 2351867714579162832,14388069477362555709
