-- Seed: 12655104992120553052,10066901863146277547

library ieee;
use ieee.std_logic_1164.all;

entity fqgst is
  port (forl : inout std_logic; igkmlekq : out character; ap : out std_logic_vector(0 to 1));
end fqgst;

architecture a of fqgst is
  
begin
  -- Single-driven assignments
  igkmlekq <= 'e';
  
  -- Multi-driven assignments
  ap <= ('L', 'W');
  ap <= ap;
end a;

library ieee;
use ieee.std_logic_1164.all;

entity cxessiiveg is
  port (pqoaznayen : linkage std_logic_vector(2 to 2); uxeumfpqst : in time; ec : inout time);
end cxessiiveg;

library ieee;
use ieee.std_logic_1164.all;

architecture v of cxessiiveg is
  signal hyiyuk : std_logic_vector(0 to 1);
  signal kjbc : character;
  signal pagvtluwc : std_logic;
  signal cavqiaqc : std_logic_vector(0 to 1);
  signal qtnnutcs : character;
  signal aiv : std_logic;
begin
  lg : entity work.fqgst
    port map (forl => aiv, igkmlekq => qtnnutcs, ap => cavqiaqc);
  ba : entity work.fqgst
    port map (forl => pagvtluwc, igkmlekq => kjbc, ap => hyiyuk);
  
  -- Single-driven assignments
  ec <= ec;
  
  -- Multi-driven assignments
  cavqiaqc <= hyiyuk;
  hyiyuk <= cavqiaqc;
  cavqiaqc <= ('0', '-');
  aiv <= aiv;
end v;



-- Seed after: 620606492022825851,10066901863146277547
