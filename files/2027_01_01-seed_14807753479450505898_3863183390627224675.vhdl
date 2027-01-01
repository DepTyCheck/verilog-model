-- Seed: 14807753479450505898,3863183390627224675

library ieee;
use ieee.std_logic_1164.all;

entity bxxlvxitit is
  port (bvocwfhou : inout std_logic_vector(2 to 4));
end bxxlvxitit;

architecture qgljd of bxxlvxitit is
  
begin
  -- Multi-driven assignments
  bvocwfhou <= bvocwfhou;
  bvocwfhou <= ('X', 'W', 'Z');
end qgljd;

entity nqahmomgq is
  port (orrsfs : inout severity_level; fekj : inout boolean_vector(4 downto 4));
end nqahmomgq;

library ieee;
use ieee.std_logic_1164.all;

architecture eksobdqzq of nqahmomgq is
  signal gwiwcozk : std_logic_vector(2 to 4);
  signal pqzdnobkbc : std_logic_vector(2 to 4);
  signal lakby : std_logic_vector(2 to 4);
begin
  mzqeykxdm : entity work.bxxlvxitit
    port map (bvocwfhou => lakby);
  t : entity work.bxxlvxitit
    port map (bvocwfhou => lakby);
  zql : entity work.bxxlvxitit
    port map (bvocwfhou => pqzdnobkbc);
  okvjfyrybj : entity work.bxxlvxitit
    port map (bvocwfhou => gwiwcozk);
  
  -- Single-driven assignments
  orrsfs <= orrsfs;
  fekj <= (others => TRUE);
  
  -- Multi-driven assignments
  lakby <= ('Z', 'W', 'Z');
end eksobdqzq;



-- Seed after: 15908227586420160505,3863183390627224675
