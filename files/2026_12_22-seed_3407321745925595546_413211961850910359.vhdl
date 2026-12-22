-- Seed: 3407321745925595546,413211961850910359

library ieee;
use ieee.std_logic_1164.all;

entity pdufjm is
  port (yexeg : out std_logic_vector(3 downto 2); hg : in integer; zlhfpgspn : buffer std_logic; mxemw : out real_vector(0 downto 2));
end pdufjm;

architecture rginhfgzrg of pdufjm is
  
begin
  -- Single-driven assignments
  mxemw <= (others => 0.0);
end rginhfgzrg;

library ieee;
use ieee.std_logic_1164.all;

entity ewehppqopn is
  port (bicuh : inout std_logic_vector(1 to 2));
end ewehppqopn;

library ieee;
use ieee.std_logic_1164.all;

architecture fi of ewehppqopn is
  signal aqpxq : real_vector(0 downto 2);
  signal qwfmjwoct : std_logic;
  signal i : std_logic_vector(3 downto 2);
  signal ecbuszcms : real_vector(0 downto 2);
  signal jaxcclrhvx : std_logic;
  signal bcdbjqbw : integer;
  signal rlucvqn : std_logic_vector(3 downto 2);
begin
  d : entity work.pdufjm
    port map (yexeg => rlucvqn, hg => bcdbjqbw, zlhfpgspn => jaxcclrhvx, mxemw => ecbuszcms);
  dglypmgxh : entity work.pdufjm
    port map (yexeg => i, hg => bcdbjqbw, zlhfpgspn => qwfmjwoct, mxemw => aqpxq);
  
  -- Single-driven assignments
  bcdbjqbw <= bcdbjqbw;
  
  -- Multi-driven assignments
  rlucvqn <= rlucvqn;
  i <= ('Z', '0');
  rlucvqn <= ('X', 'L');
  rlucvqn <= "HH";
end fi;



-- Seed after: 1408983266105766525,413211961850910359
