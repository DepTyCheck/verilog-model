-- Seed: 15687231660142283470,5055548114047852695

entity kudydv is
  port (uew : in time_vector(0 to 4); iuo : buffer integer);
end kudydv;

architecture sh of kudydv is
  
begin
  -- Single-driven assignments
  iuo <= 4_3_2_2;
end sh;

library ieee;
use ieee.std_logic_1164.all;

entity o is
  port (cpazg : linkage time; sfb : buffer std_logic_vector(4 downto 0));
end o;

architecture wjcj of o is
  signal kngn : integer;
  signal hltce : integer;
  signal haxtjrzjuc : time_vector(0 to 4);
  signal gufah : integer;
  signal ukqv : integer;
  signal yxslxluxeu : time_vector(0 to 4);
begin
  tohlu : entity work.kudydv
    port map (uew => yxslxluxeu, iuo => ukqv);
  wlpkeri : entity work.kudydv
    port map (uew => yxslxluxeu, iuo => gufah);
  hpzlqk : entity work.kudydv
    port map (uew => haxtjrzjuc, iuo => hltce);
  wtlyvgyqy : entity work.kudydv
    port map (uew => yxslxluxeu, iuo => kngn);
  
  -- Single-driven assignments
  yxslxluxeu <= yxslxluxeu;
  haxtjrzjuc <= yxslxluxeu;
  
  -- Multi-driven assignments
  sfb <= sfb;
end wjcj;



-- Seed after: 11432011815061788448,5055548114047852695
