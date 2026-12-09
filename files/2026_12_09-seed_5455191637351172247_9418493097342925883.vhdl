-- Seed: 5455191637351172247,9418493097342925883

entity evjhnzxw is
  port (spqrcgyy : inout boolean_vector(0 to 2));
end evjhnzxw;

architecture kxoqvuxewp of evjhnzxw is
  
begin
  -- Single-driven assignments
  spqrcgyy <= (FALSE, FALSE, TRUE);
end kxoqvuxewp;

library ieee;
use ieee.std_logic_1164.all;

entity bszoehtiht is
  port (dp : buffer std_logic);
end bszoehtiht;

architecture wlmgdx of bszoehtiht is
  signal cifvhriupj : boolean_vector(0 to 2);
  signal kyetvpiql : boolean_vector(0 to 2);
begin
  eq : entity work.evjhnzxw
    port map (spqrcgyy => kyetvpiql);
  cmd : entity work.evjhnzxw
    port map (spqrcgyy => cifvhriupj);
  
  -- Multi-driven assignments
  dp <= 'Z';
  dp <= 'W';
  dp <= dp;
end wlmgdx;



-- Seed after: 8286441065581036476,9418493097342925883
