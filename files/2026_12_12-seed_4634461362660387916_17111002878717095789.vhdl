-- Seed: 4634461362660387916,17111002878717095789

library ieee;
use ieee.std_logic_1164.all;

entity uh is
  port (iqkmgu : in std_logic_vector(1 downto 0); nhkhhp : in time; xtqgnce : linkage time; qdqvquzg : in boolean);
end uh;

architecture encrfwtmq of uh is
  
begin
  
end encrfwtmq;

library ieee;
use ieee.std_logic_1164.all;

entity seyvvnmi is
  port (pdwhtrvx : buffer time; oxsntesis : buffer std_logic);
end seyvvnmi;

library ieee;
use ieee.std_logic_1164.all;

architecture sgiggyvh of seyvvnmi is
  signal zdi : std_logic_vector(1 downto 0);
  signal hmxo : boolean;
  signal l : time;
  signal dgqivxnll : boolean;
  signal xq : time;
  signal msaiqqt : time;
  signal cpufzgktzz : std_logic_vector(1 downto 0);
begin
  hrsstfqkv : entity work.uh
    port map (iqkmgu => cpufzgktzz, nhkhhp => msaiqqt, xtqgnce => xq, qdqvquzg => dgqivxnll);
  cztotcng : entity work.uh
    port map (iqkmgu => cpufzgktzz, nhkhhp => msaiqqt, xtqgnce => l, qdqvquzg => hmxo);
  cgkphsephy : entity work.uh
    port map (iqkmgu => zdi, nhkhhp => pdwhtrvx, xtqgnce => pdwhtrvx, qdqvquzg => dgqivxnll);
  
  -- Single-driven assignments
  msaiqqt <= 8#7004# ps;
  
  -- Multi-driven assignments
  zdi <= zdi;
end sgiggyvh;



-- Seed after: 4123748395431809620,17111002878717095789
