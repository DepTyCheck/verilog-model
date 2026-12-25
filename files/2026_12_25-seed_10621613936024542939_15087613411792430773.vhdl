-- Seed: 10621613936024542939,15087613411792430773

library ieee;
use ieee.std_logic_1164.all;

entity l is
  port (nz : inout std_logic_vector(0 to 1); aky : inout std_logic_vector(3 downto 3); osjyvze : buffer real; cvowcbtpz : linkage integer);
end l;

architecture cwhkwf of l is
  
begin
  -- Single-driven assignments
  osjyvze <= 8#4_0_2_7_6.1_7_1#;
  
  -- Multi-driven assignments
  aky <= "Z";
  aky <= (others => '1');
end cwhkwf;

entity rqhba is
  port (xbozd : out string(1 to 3));
end rqhba;

library ieee;
use ieee.std_logic_1164.all;

architecture vstzuf of rqhba is
  signal qoufwln : integer;
  signal o : real;
  signal gmbaw : std_logic_vector(3 downto 3);
  signal myqcoheb : std_logic_vector(0 to 1);
begin
  ntsibc : entity work.l
    port map (nz => myqcoheb, aky => gmbaw, osjyvze => o, cvowcbtpz => qoufwln);
  
  -- Single-driven assignments
  xbozd <= ('l', 't', 'v');
end vstzuf;

library ieee;
use ieee.std_logic_1164.all;

entity dgrvvpfslo is
  port (zoxrbv : in std_logic; trqsuyj : in bit_vector(3 downto 1));
end dgrvvpfslo;

library ieee;
use ieee.std_logic_1164.all;

architecture wlbtjjz of dgrvvpfslo is
  signal u : string(1 to 3);
  signal g : integer;
  signal zwkdg : real;
  signal cz : integer;
  signal q : real;
  signal kaadtwu : std_logic_vector(3 downto 3);
  signal ijei : std_logic_vector(0 to 1);
begin
  tbm : entity work.l
    port map (nz => ijei, aky => kaadtwu, osjyvze => q, cvowcbtpz => cz);
  mtvxd : entity work.l
    port map (nz => ijei, aky => kaadtwu, osjyvze => zwkdg, cvowcbtpz => g);
  ubrh : entity work.rqhba
    port map (xbozd => u);
  
  -- Multi-driven assignments
  ijei <= ijei;
  ijei <= "LX";
  kaadtwu <= (others => 'Z');
  ijei <= ('-', 'U');
end wlbtjjz;

entity pjil is
  port (yyxrm : inout real; n : out real; tzzao : out integer; xmvu : buffer boolean);
end pjil;

architecture mqbj of pjil is
  
begin
  
end mqbj;



-- Seed after: 7879373274229537211,15087613411792430773
