-- Seed: 1769262721528793631,12666732293717370003

library ieee;
use ieee.std_logic_1164.all;

entity rgwsasdb is
  port (de : out std_logic_vector(1 to 4); impz : linkage time_vector(3 to 4); iyjahrwn : out severity_level; csdoyoczvs : buffer boolean);
end rgwsasdb;

architecture jreebhkh of rgwsasdb is
  
begin
  -- Single-driven assignments
  iyjahrwn <= WARNING;
  csdoyoczvs <= FALSE;
  
  -- Multi-driven assignments
  de <= ('Z', '1', 'X', '0');
  de <= de;
end jreebhkh;

entity zyhjol is
  port (enxxicjmee : in time);
end zyhjol;

library ieee;
use ieee.std_logic_1164.all;

architecture ggt of zyhjol is
  signal gbl : boolean;
  signal hfg : severity_level;
  signal o : time_vector(3 to 4);
  signal zpxx : std_logic_vector(1 to 4);
begin
  io : entity work.rgwsasdb
    port map (de => zpxx, impz => o, iyjahrwn => hfg, csdoyoczvs => gbl);
  
  -- Multi-driven assignments
  zpxx <= zpxx;
end ggt;



-- Seed after: 1175620274829862217,12666732293717370003
