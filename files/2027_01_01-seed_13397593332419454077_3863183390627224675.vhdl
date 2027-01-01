-- Seed: 13397593332419454077,3863183390627224675

entity emglro is
  port (vk : inout time_vector(3 downto 2); wubvcvxjt : in character; vocziff : in boolean);
end emglro;

architecture xeglzetmvk of emglro is
  
begin
  -- Single-driven assignments
  vk <= (3 min, 16#1_A_8_2_3.F_A_8_5# us);
end xeglzetmvk;

library ieee;
use ieee.std_logic_1164.all;

entity bj is
  port (fi : buffer std_logic_vector(0 downto 0); rkuxovbc : out character; vstlf : buffer std_logic_vector(3 downto 0));
end bj;

architecture kd of bj is
  signal fbkvdjrha : boolean;
  signal sza : character;
  signal ujlo : time_vector(3 downto 2);
begin
  oovlddytpn : entity work.emglro
    port map (vk => ujlo, wubvcvxjt => sza, vocziff => fbkvdjrha);
  
  -- Multi-driven assignments
  vstlf <= ('0', 'L', 'W', 'Z');
  vstlf <= ('Z', 'L', 'U', '0');
  vstlf <= ('Z', '1', 'U', 'L');
  vstlf <= vstlf;
end kd;



-- Seed after: 6649481445817687128,3863183390627224675
