-- Seed: 2473978419317292019,9127757137519758991

entity wenqv is
  port (yocek : in time; qhcdjrmjyo : in time);
end wenqv;

architecture xo of wenqv is
  
begin
  
end xo;

library ieee;
use ieee.std_logic_1164.all;

entity a is
  port (bcvzzmiafj : buffer std_logic; gj : linkage std_logic);
end a;

architecture ke of a is
  signal plthougzpe : time;
  signal yeifp : time;
begin
  t : entity work.wenqv
    port map (yocek => yeifp, qhcdjrmjyo => plthougzpe);
  i : entity work.wenqv
    port map (yocek => yeifp, qhcdjrmjyo => plthougzpe);
  ape : entity work.wenqv
    port map (yocek => plthougzpe, qhcdjrmjyo => yeifp);
  vjbxmm : entity work.wenqv
    port map (yocek => yeifp, qhcdjrmjyo => yeifp);
  
  -- Single-driven assignments
  yeifp <= 3_3 ns;
  plthougzpe <= 14413 fs;
  
  -- Multi-driven assignments
  bcvzzmiafj <= bcvzzmiafj;
  bcvzzmiafj <= bcvzzmiafj;
  bcvzzmiafj <= bcvzzmiafj;
end ke;



-- Seed after: 10585955794949633241,9127757137519758991
