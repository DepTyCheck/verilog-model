-- Seed: 7978273774774220402,14900487057628503029

library ieee;
use ieee.std_logic_1164.all;

entity exhzxlqwo is
  port (pkfz : buffer std_logic; zfh : linkage boolean_vector(3 to 4));
end exhzxlqwo;

architecture hcgoek of exhzxlqwo is
  
begin
  -- Multi-driven assignments
  pkfz <= 'H';
  pkfz <= 'W';
  pkfz <= pkfz;
end hcgoek;

entity zapxih is
  port (yhydmvzf : inout boolean; hjfeilqkcx : out time);
end zapxih;

library ieee;
use ieee.std_logic_1164.all;

architecture myw of zapxih is
  signal whpyfdorao : boolean_vector(3 to 4);
  signal ezrgom : boolean_vector(3 to 4);
  signal ziihqmbwfr : boolean_vector(3 to 4);
  signal sypj : std_logic;
begin
  dbylp : entity work.exhzxlqwo
    port map (pkfz => sypj, zfh => ziihqmbwfr);
  tznzhiyj : entity work.exhzxlqwo
    port map (pkfz => sypj, zfh => ezrgom);
  lzhtoacnw : entity work.exhzxlqwo
    port map (pkfz => sypj, zfh => whpyfdorao);
  
  -- Single-driven assignments
  hjfeilqkcx <= hjfeilqkcx;
  yhydmvzf <= FALSE;
  
  -- Multi-driven assignments
  sypj <= 'X';
  sypj <= sypj;
  sypj <= 'X';
  sypj <= 'X';
end myw;



-- Seed after: 5325772788775810069,14900487057628503029
