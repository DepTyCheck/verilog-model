-- Seed: 1153009121454828823,15087613411792430773

entity zirem is
  port (chybr : out boolean_vector(2 to 0));
end zirem;

architecture b of zirem is
  
begin
  -- Single-driven assignments
  chybr <= (others => TRUE);
end b;

library ieee;
use ieee.std_logic_1164.all;

entity azwn is
  port (mkqlpdt : linkage std_logic_vector(0 downto 2));
end azwn;

architecture vep of azwn is
  signal idxqz : boolean_vector(2 to 0);
  signal rdks : boolean_vector(2 to 0);
begin
  qopylb : entity work.zirem
    port map (chybr => rdks);
  ftswaw : entity work.zirem
    port map (chybr => idxqz);
end vep;



-- Seed after: 751760512068599808,15087613411792430773
