-- Seed: 1831149466534158236,9418493097342925883

library ieee;
use ieee.std_logic_1164.all;

entity zvxi is
  port (akmvgc : buffer std_logic; liyeiz : in std_logic);
end zvxi;

architecture roeepui of zvxi is
  
begin
  -- Multi-driven assignments
  akmvgc <= 'L';
  akmvgc <= liyeiz;
  akmvgc <= '1';
end roeepui;

library ieee;
use ieee.std_logic_1164.all;

entity bbedoan is
  port (qgvhzw : buffer time; rcwa : out std_logic; cmdek : out integer);
end bbedoan;

library ieee;
use ieee.std_logic_1164.all;

architecture lpnghwjtny of bbedoan is
  signal uvucqmsb : std_logic;
  signal uzza : std_logic;
  signal pg : std_logic;
  signal zn : std_logic;
  signal ffohojsgh : std_logic;
  signal itqgywmg : std_logic;
begin
  olehe : entity work.zvxi
    port map (akmvgc => itqgywmg, liyeiz => ffohojsgh);
  skn : entity work.zvxi
    port map (akmvgc => zn, liyeiz => ffohojsgh);
  b : entity work.zvxi
    port map (akmvgc => pg, liyeiz => uzza);
  qsxdaa : entity work.zvxi
    port map (akmvgc => uvucqmsb, liyeiz => rcwa);
  
  -- Multi-driven assignments
  pg <= '1';
  rcwa <= '-';
  rcwa <= 'W';
  uvucqmsb <= itqgywmg;
end lpnghwjtny;

library ieee;
use ieee.std_logic_1164.all;

entity h is
  port (vpclfuaq : out time; o : out std_logic; yjgueoku : in std_logic);
end h;

library ieee;
use ieee.std_logic_1164.all;

architecture ffztqgquk of h is
  signal xaku : std_logic;
  signal mwzca : std_logic;
  signal nngtgmc : std_logic;
  signal mfktimcuf : integer;
  signal lb : std_logic;
  signal elyjxtbux : time;
begin
  rg : entity work.bbedoan
    port map (qgvhzw => elyjxtbux, rcwa => lb, cmdek => mfktimcuf);
  jkpqxokeu : entity work.zvxi
    port map (akmvgc => nngtgmc, liyeiz => o);
  dxnntoxafx : entity work.zvxi
    port map (akmvgc => mwzca, liyeiz => xaku);
  
  -- Multi-driven assignments
  o <= nngtgmc;
end ffztqgquk;

entity uxctzni is
  port (jxoxxmmcd : buffer bit);
end uxctzni;

library ieee;
use ieee.std_logic_1164.all;

architecture cfny of uxctzni is
  signal ykstqzahiu : std_logic;
  signal sxrb : std_logic;
  signal ef : std_logic;
begin
  kwkh : entity work.zvxi
    port map (akmvgc => ef, liyeiz => sxrb);
  ikxhcikp : entity work.zvxi
    port map (akmvgc => ef, liyeiz => ykstqzahiu);
  
  -- Single-driven assignments
  jxoxxmmcd <= '1';
  
  -- Multi-driven assignments
  ef <= ef;
  ykstqzahiu <= '1';
end cfny;



-- Seed after: 13083869168079777529,9418493097342925883
