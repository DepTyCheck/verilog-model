-- Seed: 2537178525894341378,10850445930471280403

entity isjdvicwu is
  port (dvs : inout severity_level; lotwresrau : inout boolean);
end isjdvicwu;

architecture blvqzhl of isjdvicwu is
  
begin
  -- Single-driven assignments
  lotwresrau <= FALSE;
  dvs <= WARNING;
end blvqzhl;

library ieee;
use ieee.std_logic_1164.all;

entity phlvb is
  port (pjjzqbryd : linkage time; duphkd : in std_logic_vector(4 to 0));
end phlvb;

architecture nnc of phlvb is
  signal caobtmpjg : boolean;
  signal rinh : severity_level;
begin
  yt : entity work.isjdvicwu
    port map (dvs => rinh, lotwresrau => caobtmpjg);
end nnc;

library ieee;
use ieee.std_logic_1164.all;

entity ynpqqvmzcw is
  port (qjsr : out std_logic; xfddsvi : out bit);
end ynpqqvmzcw;

architecture ahltf of ynpqqvmzcw is
  signal fwzou : boolean;
  signal ggbl : severity_level;
begin
  gatfrx : entity work.isjdvicwu
    port map (dvs => ggbl, lotwresrau => fwzou);
  
  -- Single-driven assignments
  xfddsvi <= xfddsvi;
end ahltf;

library ieee;
use ieee.std_logic_1164.all;

entity hqrg is
  port (roy : buffer std_logic_vector(2 to 1); ivip : in boolean; gps : in severity_level);
end hqrg;

architecture ta of hqrg is
  
begin
  -- Multi-driven assignments
  roy <= roy;
  roy <= "";
  roy <= (others => '0');
end ta;



-- Seed after: 4197430891119791353,10850445930471280403
