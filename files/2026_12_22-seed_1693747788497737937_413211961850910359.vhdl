-- Seed: 1693747788497737937,413211961850910359

entity hsbx is
  port (zz : inout time_vector(3 downto 1); tnzucpdgk : out string(1 downto 3));
end hsbx;

architecture fg of hsbx is
  
begin
  -- Single-driven assignments
  tnzucpdgk <= "";
end fg;

entity ugyyjwwvy is
  port (oa : inout real; xarsc : in real; wx : out time; c : inout bit);
end ugyyjwwvy;

architecture i of ugyyjwwvy is
  signal oyj : string(1 downto 3);
  signal hfu : time_vector(3 downto 1);
  signal bqgwexry : string(1 downto 3);
  signal m : time_vector(3 downto 1);
  signal oo : string(1 downto 3);
  signal td : time_vector(3 downto 1);
begin
  eezvnzadqm : entity work.hsbx
    port map (zz => td, tnzucpdgk => oo);
  tljqafxdmt : entity work.hsbx
    port map (zz => m, tnzucpdgk => bqgwexry);
  gqudwdl : entity work.hsbx
    port map (zz => hfu, tnzucpdgk => oyj);
  
  -- Single-driven assignments
  c <= '0';
  wx <= wx;
end i;

library ieee;
use ieee.std_logic_1164.all;

entity tcxz is
  port (tpzqsv : in real; lynl : linkage integer; bbhii : out bit_vector(4 downto 4); udluvkup : linkage std_logic);
end tcxz;

architecture dby of tcxz is
  signal mksgyg : string(1 downto 3);
  signal pyuul : time_vector(3 downto 1);
  signal jz : string(1 downto 3);
  signal y : time_vector(3 downto 1);
  signal dxdkzwlmih : bit;
  signal kw : time;
  signal mz : real;
  signal aux : string(1 downto 3);
  signal na : time_vector(3 downto 1);
begin
  imau : entity work.hsbx
    port map (zz => na, tnzucpdgk => aux);
  hyet : entity work.ugyyjwwvy
    port map (oa => mz, xarsc => tpzqsv, wx => kw, c => dxdkzwlmih);
  zyofpxv : entity work.hsbx
    port map (zz => y, tnzucpdgk => jz);
  ecvim : entity work.hsbx
    port map (zz => pyuul, tnzucpdgk => mksgyg);
  
  -- Single-driven assignments
  bbhii <= (others => '1');
end dby;

library ieee;
use ieee.std_logic_1164.all;

entity abyc is
  port (vm : linkage std_logic_vector(2 downto 2); efjthlrdk : in real; zxbvg : buffer integer; mtz : linkage real);
end abyc;

library ieee;
use ieee.std_logic_1164.all;

architecture dopi of abyc is
  signal myz : bit_vector(4 downto 4);
  signal oxls : integer;
  signal ufgei : string(1 downto 3);
  signal bd : time_vector(3 downto 1);
  signal pel : string(1 downto 3);
  signal odpdcqcew : time_vector(3 downto 1);
  signal oww : std_logic;
  signal h : bit_vector(4 downto 4);
  signal lqorr : integer;
begin
  dhuuvaijm : entity work.tcxz
    port map (tpzqsv => efjthlrdk, lynl => lqorr, bbhii => h, udluvkup => oww);
  tby : entity work.hsbx
    port map (zz => odpdcqcew, tnzucpdgk => pel);
  mhmvzh : entity work.hsbx
    port map (zz => bd, tnzucpdgk => ufgei);
  rcfts : entity work.tcxz
    port map (tpzqsv => efjthlrdk, lynl => oxls, bbhii => myz, udluvkup => oww);
  
  -- Single-driven assignments
  zxbvg <= zxbvg;
  
  -- Multi-driven assignments
  oww <= '-';
  oww <= '-';
  oww <= 'H';
  oww <= oww;
end dopi;



-- Seed after: 6828038246216526795,413211961850910359
