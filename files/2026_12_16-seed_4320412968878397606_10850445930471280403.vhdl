-- Seed: 4320412968878397606,10850445930471280403

library ieee;
use ieee.std_logic_1164.all;

entity oht is
  port (uet : in std_logic; avbsiv : buffer boolean_vector(4 to 1));
end oht;

architecture sdk of oht is
  
begin
  -- Single-driven assignments
  avbsiv <= (others => TRUE);
end sdk;

library ieee;
use ieee.std_logic_1164.all;

entity g is
  port (snokqfm : out std_logic; xzav : out time);
end g;

architecture nvjp of g is
  signal scdqz : boolean_vector(4 to 1);
  signal glqc : boolean_vector(4 to 1);
begin
  iih : entity work.oht
    port map (uet => snokqfm, avbsiv => glqc);
  nskznodwy : entity work.oht
    port map (uet => snokqfm, avbsiv => scdqz);
  
  -- Single-driven assignments
  xzav <= xzav;
  
  -- Multi-driven assignments
  snokqfm <= snokqfm;
  snokqfm <= 'H';
  snokqfm <= snokqfm;
  snokqfm <= snokqfm;
end nvjp;



-- Seed after: 15927035688834283179,10850445930471280403
