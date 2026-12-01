-- Seed: 11505896207897680767,11309814752796497745

library ieee;
use ieee.std_logic_1164.all;

entity ajsixjt is
  port (kiwsy : inout std_logic; v : buffer real_vector(0 downto 0); xrr : linkage std_logic; zall : buffer time);
end ajsixjt;

architecture kzr of ajsixjt is
  
begin
  -- Single-driven assignments
  v <= (others => 1_3_1_1.2);
  zall <= 8#0_5_6.0_0# ns;
  
  -- Multi-driven assignments
  kiwsy <= kiwsy;
  kiwsy <= 'Z';
end kzr;

entity mv is
  port (emdoyjrrb : in integer; liajrvmsc : buffer real_vector(0 to 0); gmtahfeqzn : in integer);
end mv;

library ieee;
use ieee.std_logic_1164.all;

architecture cxwqxrpzef of mv is
  signal zdhk : time;
  signal ebc : std_logic;
  signal dwogrszwj : real_vector(0 downto 0);
  signal urymvvttps : std_logic;
  signal spqsjoemj : time;
  signal ntcq : std_logic;
  signal hrc : real_vector(0 downto 0);
  signal fxgtgdt : time;
  signal ceu : std_logic;
  signal igqxg : std_logic;
begin
  mffqcqse : entity work.ajsixjt
    port map (kiwsy => igqxg, v => liajrvmsc, xrr => ceu, zall => fxgtgdt);
  u : entity work.ajsixjt
    port map (kiwsy => ceu, v => hrc, xrr => ntcq, zall => spqsjoemj);
  l : entity work.ajsixjt
    port map (kiwsy => urymvvttps, v => dwogrszwj, xrr => ebc, zall => zdhk);
  
  -- Multi-driven assignments
  ceu <= 'X';
end cxwqxrpzef;

entity zyhni is
  port (ralkpxdp : buffer bit_vector(2 to 4); evtqrfnxq : in severity_level; yuvs : out bit);
end zyhni;

library ieee;
use ieee.std_logic_1164.all;

architecture ub of zyhni is
  signal osr : time;
  signal b : real_vector(0 downto 0);
  signal e : time;
  signal c : real_vector(0 downto 0);
  signal ktwyx : std_logic;
begin
  t : entity work.ajsixjt
    port map (kiwsy => ktwyx, v => c, xrr => ktwyx, zall => e);
  oowgn : entity work.ajsixjt
    port map (kiwsy => ktwyx, v => b, xrr => ktwyx, zall => osr);
  
  -- Single-driven assignments
  ralkpxdp <= ('1', '1', '0');
  yuvs <= '1';
  
  -- Multi-driven assignments
  ktwyx <= 'H';
  ktwyx <= 'X';
end ub;

library ieee;
use ieee.std_logic_1164.all;

entity ozljcheo is
  port (au : inout std_logic; eocliwd : buffer time);
end ozljcheo;

library ieee;
use ieee.std_logic_1164.all;

architecture kcbbscp of ozljcheo is
  signal jlog : real_vector(0 downto 0);
  signal szdhuqnyhn : std_logic;
  signal ezlivxmq : bit;
  signal rrznz : bit_vector(2 to 4);
  signal qbcj : bit;
  signal lgwp : severity_level;
  signal bdpu : bit_vector(2 to 4);
  signal pru : time;
  signal laokzyiuv : real_vector(0 downto 0);
  signal cjmrr : std_logic;
begin
  sgzlutapm : entity work.ajsixjt
    port map (kiwsy => cjmrr, v => laokzyiuv, xrr => au, zall => pru);
  ebzqq : entity work.zyhni
    port map (ralkpxdp => bdpu, evtqrfnxq => lgwp, yuvs => qbcj);
  blxfpnrmxl : entity work.zyhni
    port map (ralkpxdp => rrznz, evtqrfnxq => lgwp, yuvs => ezlivxmq);
  fc : entity work.ajsixjt
    port map (kiwsy => szdhuqnyhn, v => jlog, xrr => au, zall => eocliwd);
  
  -- Single-driven assignments
  lgwp <= FAILURE;
end kcbbscp;



-- Seed after: 12078937547212625063,11309814752796497745
