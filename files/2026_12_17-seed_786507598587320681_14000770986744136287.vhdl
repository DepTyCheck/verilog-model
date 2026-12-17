-- Seed: 786507598587320681,14000770986744136287

library ieee;
use ieee.std_logic_1164.all;

entity lkje is
  port (h : inout std_logic_vector(4 to 4));
end lkje;

architecture ir of lkje is
  
begin
  
end ir;

library ieee;
use ieee.std_logic_1164.all;

entity wi is
  port (wetirjmi : inout std_logic);
end wi;

library ieee;
use ieee.std_logic_1164.all;

architecture ywszlgsqpi of wi is
  signal umeyhia : std_logic_vector(4 to 4);
begin
  rimknp : entity work.lkje
    port map (h => umeyhia);
end ywszlgsqpi;

entity wmux is
  port (fenhj : in time);
end wmux;

library ieee;
use ieee.std_logic_1164.all;

architecture knwt of wmux is
  signal l : std_logic;
  signal d : std_logic_vector(4 to 4);
begin
  rafmg : entity work.lkje
    port map (h => d);
  fqfgbjbac : entity work.wi
    port map (wetirjmi => l);
  
  -- Multi-driven assignments
  d <= d;
end knwt;

library ieee;
use ieee.std_logic_1164.all;

entity ltjln is
  port (ocisaomuhj : inout integer; og : buffer std_logic_vector(3 to 1));
end ltjln;

library ieee;
use ieee.std_logic_1164.all;

architecture mnxt of ltjln is
  signal pghrb : std_logic_vector(4 to 4);
  signal eaixvbkzhu : time;
begin
  noh : entity work.wmux
    port map (fenhj => eaixvbkzhu);
  zkmaje : entity work.lkje
    port map (h => pghrb);
  yjmhw : entity work.lkje
    port map (h => pghrb);
  
  -- Multi-driven assignments
  og <= (others => '0');
  og <= og;
  og <= og;
  og <= og;
end mnxt;



-- Seed after: 10289952430871754493,14000770986744136287
