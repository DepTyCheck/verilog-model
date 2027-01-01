-- Seed: 8130740213844919476,3863183390627224675

entity uypzfybbph is
  port (exjp : buffer integer_vector(4 to 2); hsyzxh : inout time);
end uypzfybbph;

architecture sj of uypzfybbph is
  
begin
  -- Single-driven assignments
  exjp <= (others => 0);
  hsyzxh <= hsyzxh;
end sj;

library ieee;
use ieee.std_logic_1164.all;

entity v is
  port (pvebra : buffer std_logic_vector(4 downto 2));
end v;

architecture fqq of v is
  signal zaptoklws : time;
  signal qozbjugbyj : integer_vector(4 to 2);
  signal ffimsuhscu : time;
  signal dhzdff : integer_vector(4 to 2);
begin
  x : entity work.uypzfybbph
    port map (exjp => dhzdff, hsyzxh => ffimsuhscu);
  bbzi : entity work.uypzfybbph
    port map (exjp => qozbjugbyj, hsyzxh => zaptoklws);
  
  -- Multi-driven assignments
  pvebra <= ('X', 'U', 'Z');
end fqq;



-- Seed after: 4533564822403811949,3863183390627224675
