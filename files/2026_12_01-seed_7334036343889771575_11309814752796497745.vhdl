-- Seed: 7334036343889771575,11309814752796497745

library ieee;
use ieee.std_logic_1164.all;

entity xgwrick is
  port (lhx : out time; gbkxvfx : in real; gnq : linkage std_logic; ogxokvv : out time);
end xgwrick;

architecture pw of xgwrick is
  
begin
  -- Single-driven assignments
  ogxokvv <= 16#6_0_B_D# fs;
  lhx <= 16#D_5# us;
end pw;

library ieee;
use ieee.std_logic_1164.all;

entity jhlpizkjn is
  port (p : out std_logic_vector(3 to 0); ezmdkdcnqv : inout std_logic_vector(0 downto 4); zo : inout std_logic_vector(3 to 0));
end jhlpizkjn;

library ieee;
use ieee.std_logic_1164.all;

architecture fltl of jhlpizkjn is
  signal dbvgpus : time;
  signal jvlkwwst : real;
  signal jq : time;
  signal xqcwdrefwa : time;
  signal villwyak : std_logic;
  signal hnf : real;
  signal wr : time;
begin
  lfalu : entity work.xgwrick
    port map (lhx => wr, gbkxvfx => hnf, gnq => villwyak, ogxokvv => xqcwdrefwa);
  ms : entity work.xgwrick
    port map (lhx => jq, gbkxvfx => jvlkwwst, gnq => villwyak, ogxokvv => dbvgpus);
  
  -- Single-driven assignments
  jvlkwwst <= 2#1.001#;
  hnf <= 11223.00;
  
  -- Multi-driven assignments
  ezmdkdcnqv <= zo;
end fltl;



-- Seed after: 4648287197651398721,11309814752796497745
