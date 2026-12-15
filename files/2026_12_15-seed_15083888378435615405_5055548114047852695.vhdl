-- Seed: 15083888378435615405,5055548114047852695

library ieee;
use ieee.std_logic_1164.all;

entity hpd is
  port (agcleehkwu : in time; eaj : inout real; kywwcef : in std_logic; ihi : buffer integer);
end hpd;

architecture mcklxmbgwp of hpd is
  
begin
  -- Single-driven assignments
  ihi <= ihi;
  eaj <= eaj;
end mcklxmbgwp;

library ieee;
use ieee.std_logic_1164.all;

entity tprmziysyv is
  port (pzi : buffer std_logic_vector(3 downto 2); clji : inout real);
end tprmziysyv;

library ieee;
use ieee.std_logic_1164.all;

architecture td of tprmziysyv is
  signal dxrklyefw : integer;
  signal pjfncul : time;
  signal vvrvt : integer;
  signal afj : std_logic;
  signal n : real;
  signal nqhrqxbtvl : time;
  signal q : integer;
  signal xkhs : std_logic;
  signal eallqbgxvw : real;
  signal zwbtagb : integer;
  signal mgecejucg : std_logic;
  signal h : real;
  signal ydnqehmt : time;
begin
  zqlzp : entity work.hpd
    port map (agcleehkwu => ydnqehmt, eaj => h, kywwcef => mgecejucg, ihi => zwbtagb);
  kw : entity work.hpd
    port map (agcleehkwu => ydnqehmt, eaj => eallqbgxvw, kywwcef => xkhs, ihi => q);
  nao : entity work.hpd
    port map (agcleehkwu => nqhrqxbtvl, eaj => n, kywwcef => afj, ihi => vvrvt);
  y : entity work.hpd
    port map (agcleehkwu => pjfncul, eaj => clji, kywwcef => afj, ihi => dxrklyefw);
  
  -- Single-driven assignments
  ydnqehmt <= 1_1_4_1 ps;
  pjfncul <= 1 hr;
  nqhrqxbtvl <= 0.3_0_0_2 ms;
  
  -- Multi-driven assignments
  afj <= mgecejucg;
end td;

entity dcemmcqday is
  port (asovbn : linkage integer; pz : inout time);
end dcemmcqday;

library ieee;
use ieee.std_logic_1164.all;

architecture svk of dcemmcqday is
  signal apwd : real;
  signal up : std_logic_vector(3 downto 2);
  signal mdi : real;
  signal xlwydnnlo : std_logic_vector(3 downto 2);
  signal vqeecqvoqy : integer;
  signal y : std_logic;
  signal eqrhtdb : real;
  signal qhtogq : time;
begin
  a : entity work.hpd
    port map (agcleehkwu => qhtogq, eaj => eqrhtdb, kywwcef => y, ihi => vqeecqvoqy);
  cdxd : entity work.tprmziysyv
    port map (pzi => xlwydnnlo, clji => mdi);
  kltsjvlu : entity work.tprmziysyv
    port map (pzi => up, clji => apwd);
  
  -- Single-driven assignments
  pz <= pz;
  qhtogq <= 3.4_4 ms;
end svk;



-- Seed after: 15526212818096053458,5055548114047852695
