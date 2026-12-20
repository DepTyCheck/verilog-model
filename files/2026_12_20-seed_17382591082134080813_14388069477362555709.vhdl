-- Seed: 17382591082134080813,14388069477362555709

library ieee;
use ieee.std_logic_1164.all;

entity dtfqn is
  port (nseuky : in time; cjoialxbsi : out std_logic_vector(3 downto 1));
end dtfqn;

architecture i of dtfqn is
  
begin
  -- Multi-driven assignments
  cjoialxbsi <= ('0', 'H', 'X');
  cjoialxbsi <= cjoialxbsi;
  cjoialxbsi <= ('0', 'U', '1');
end i;

library ieee;
use ieee.std_logic_1164.all;

entity vza is
  port (sbvjlqc : linkage std_logic);
end vza;

library ieee;
use ieee.std_logic_1164.all;

architecture qqazb of vza is
  signal ng : time;
  signal imffdydp : std_logic_vector(3 downto 1);
  signal uv : std_logic_vector(3 downto 1);
  signal qlh : time;
begin
  tk : entity work.dtfqn
    port map (nseuky => qlh, cjoialxbsi => uv);
  yhxrzsaxw : entity work.dtfqn
    port map (nseuky => qlh, cjoialxbsi => imffdydp);
  bayhi : entity work.dtfqn
    port map (nseuky => ng, cjoialxbsi => uv);
  
  -- Single-driven assignments
  qlh <= qlh;
  ng <= 0 hr;
  
  -- Multi-driven assignments
  uv <= ('H', 'H', 'L');
  uv <= ('U', 'L', 'H');
end qqazb;

entity dyotrl is
  port (jv : out character);
end dyotrl;

library ieee;
use ieee.std_logic_1164.all;

architecture xohnov of dyotrl is
  signal xg : time;
  signal ueo : std_logic_vector(3 downto 1);
  signal ars : time;
begin
  xax : entity work.dtfqn
    port map (nseuky => ars, cjoialxbsi => ueo);
  hlqzci : entity work.dtfqn
    port map (nseuky => xg, cjoialxbsi => ueo);
  
  -- Single-driven assignments
  jv <= 's';
  
  -- Multi-driven assignments
  ueo <= ueo;
  ueo <= ('L', 'U', 'W');
  ueo <= "L-W";
end xohnov;

library ieee;
use ieee.std_logic_1164.all;

entity bwctjny is
  port (o : linkage std_logic; pnwyn : in bit; ia : buffer severity_level; l : linkage std_logic_vector(0 downto 3));
end bwctjny;

library ieee;
use ieee.std_logic_1164.all;

architecture xybw of bwctjny is
  signal id : std_logic_vector(3 downto 1);
  signal iwjpmo : time;
begin
  ygtmzr : entity work.dtfqn
    port map (nseuky => iwjpmo, cjoialxbsi => id);
end xybw;



-- Seed after: 819087534253080553,14388069477362555709
