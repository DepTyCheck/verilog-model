-- Seed: 17794220687806219441,1238525327552258959

library ieee;
use ieee.std_logic_1164.all;

entity pny is
  port (ck : inout std_logic_vector(2 downto 0));
end pny;

architecture v of pny is
  
begin
  -- Multi-driven assignments
  ck <= ck;
  ck <= ck;
  ck <= ck;
end v;

library ieee;
use ieee.std_logic_1164.all;

entity uh is
  port ( qyhsdcel : in std_logic_vector(0 downto 1)
  ; cnwkib : inout std_logic_vector(1 to 1)
  ; gsfjqpx : inout severity_level
  ; jhtestuc : inout std_logic
  );
end uh;

library ieee;
use ieee.std_logic_1164.all;

architecture fl of uh is
  signal gvlzsm : std_logic_vector(2 downto 0);
begin
  ixcspbxehs : entity work.pny
    port map (ck => gvlzsm);
  
  -- Single-driven assignments
  gsfjqpx <= gsfjqpx;
end fl;



-- Seed after: 7871124602276252544,1238525327552258959
