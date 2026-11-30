-- Seed: 4163496830636916122,7238686350823622105

library ieee;
use ieee.std_logic_1164.all;

entity tsef is
  port (wmzd : buffer real; plsnbkwc : in std_logic_vector(3 to 3); rcrk : out std_logic);
end tsef;

architecture zbgx of tsef is
  
begin
  -- Single-driven assignments
  wmzd <= 2#1_1_0_0.0011#;
  
  -- Multi-driven assignments
  rcrk <= 'Z';
  rcrk <= rcrk;
  rcrk <= rcrk;
  rcrk <= rcrk;
end zbgx;

entity fixovtl is
  port (zygnfualxb : in time; evcvwb : in time);
end fixovtl;

library ieee;
use ieee.std_logic_1164.all;

architecture wfacovlec of fixovtl is
  signal mlem : std_logic;
  signal lbxe : std_logic_vector(3 to 3);
  signal vd : real;
begin
  ghmhbxjq : entity work.tsef
    port map (wmzd => vd, plsnbkwc => lbxe, rcrk => mlem);
end wfacovlec;



-- Seed after: 1837522867558164896,7238686350823622105
