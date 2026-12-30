-- Seed: 15107968766070325925,10066901863146277547

library ieee;
use ieee.std_logic_1164.all;

entity tavebhtovo is
  port (st : inout std_logic_vector(0 downto 4));
end tavebhtovo;

architecture mikzn of tavebhtovo is
  
begin
  -- Multi-driven assignments
  st <= st;
  st <= st;
  st <= (others => '0');
  st <= st;
end mikzn;

library ieee;
use ieee.std_logic_1164.all;

entity ls is
  port (fv : in std_logic_vector(0 downto 4); kasv : out severity_level; efa : linkage string(4 to 5));
end ls;

library ieee;
use ieee.std_logic_1164.all;

architecture vde of ls is
  signal x : std_logic_vector(0 downto 4);
  signal thydwbhujx : std_logic_vector(0 downto 4);
begin
  pmtg : entity work.tavebhtovo
    port map (st => thydwbhujx);
  ebsc : entity work.tavebhtovo
    port map (st => x);
  kgxuqkinj : entity work.tavebhtovo
    port map (st => x);
  
  -- Single-driven assignments
  kasv <= kasv;
  
  -- Multi-driven assignments
  thydwbhujx <= (others => '0');
end vde;



-- Seed after: 10414325675593117917,10066901863146277547
