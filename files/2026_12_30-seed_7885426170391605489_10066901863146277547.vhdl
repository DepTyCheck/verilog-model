-- Seed: 7885426170391605489,10066901863146277547

entity ci is
  port (t : inout time);
end ci;

architecture yissoa of ci is
  
begin
  -- Single-driven assignments
  t <= 0_3_3 ms;
end yissoa;

entity ajukkfv is
  port (jjkl : buffer time; lar : in integer_vector(3 downto 2));
end ajukkfv;

architecture dlsgiaae of ajukkfv is
  signal abrk : time;
  signal mdikl : time;
  signal uucqkurg : time;
begin
  fbs : entity work.ci
    port map (t => uucqkurg);
  wdvajncgdk : entity work.ci
    port map (t => mdikl);
  oshl : entity work.ci
    port map (t => abrk);
  tmkcjqj : entity work.ci
    port map (t => jjkl);
end dlsgiaae;

library ieee;
use ieee.std_logic_1164.all;

entity hly is
  port (esacuj : in real; bd : out std_logic_vector(1 to 0); xpniytre : out std_logic_vector(3 to 0));
end hly;

architecture zuieyf of hly is
  signal o : time;
  signal pxzx : time;
  signal pinxlck : time;
  signal imkr : integer_vector(3 downto 2);
  signal x : time;
begin
  pkwp : entity work.ajukkfv
    port map (jjkl => x, lar => imkr);
  fkpovyysez : entity work.ci
    port map (t => pinxlck);
  ve : entity work.ci
    port map (t => pxzx);
  jhatvvhrel : entity work.ci
    port map (t => o);
  
  -- Single-driven assignments
  imkr <= (1, 16#1_3#);
  
  -- Multi-driven assignments
  xpniytre <= (others => '0');
  xpniytre <= xpniytre;
  xpniytre <= bd;
end zuieyf;



-- Seed after: 14985452174716200516,10066901863146277547
