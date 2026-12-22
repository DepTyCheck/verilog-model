-- Seed: 9566799999438241545,413211961850910359

entity mf is
  port (kgza : out time; zkhnoze : in time);
end mf;

architecture j of mf is
  
begin
  -- Single-driven assignments
  kgza <= 412.41212 us;
end j;

library ieee;
use ieee.std_logic_1164.all;

entity ntxxfrsg is
  port (mimrvj : linkage time_vector(2 downto 0); gigc : buffer bit; tgkjwve : in std_logic_vector(1 downto 0));
end ntxxfrsg;

architecture agz of ntxxfrsg is
  signal ddumnongxc : time;
  signal gcvsxx : time;
  signal oyr : time;
begin
  dhyor : entity work.mf
    port map (kgza => oyr, zkhnoze => gcvsxx);
  acxl : entity work.mf
    port map (kgza => gcvsxx, zkhnoze => ddumnongxc);
  
  -- Single-driven assignments
  gigc <= gigc;
  ddumnongxc <= gcvsxx;
end agz;

entity ryjhs is
  port (ymwsv : linkage real; rbev : buffer time);
end ryjhs;

library ieee;
use ieee.std_logic_1164.all;

architecture ziyqnudg of ryjhs is
  signal pqkesutlp : time;
  signal npooh : std_logic_vector(1 downto 0);
  signal zqz : bit;
  signal jvnojjvldl : time_vector(2 downto 0);
  signal q : std_logic_vector(1 downto 0);
  signal zdvpspw : bit;
  signal kyjpxixaem : time_vector(2 downto 0);
begin
  jqpjrwzxng : entity work.ntxxfrsg
    port map (mimrvj => kyjpxixaem, gigc => zdvpspw, tgkjwve => q);
  rioxapglv : entity work.ntxxfrsg
    port map (mimrvj => jvnojjvldl, gigc => zqz, tgkjwve => npooh);
  ctdvbpvabh : entity work.mf
    port map (kgza => pqkesutlp, zkhnoze => rbev);
  fvr : entity work.mf
    port map (kgza => rbev, zkhnoze => rbev);
  
  -- Multi-driven assignments
  q <= "01";
end ziyqnudg;



-- Seed after: 15352188047310170823,413211961850910359
