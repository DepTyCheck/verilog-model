-- Seed: 16657021767987712767,9127757137519758991

library ieee;
use ieee.std_logic_1164.all;

entity f is
  port (tiutoesdj : in std_logic; uc : buffer std_logic);
end f;

architecture oxcwxwpsbj of f is
  
begin
  -- Multi-driven assignments
  uc <= uc;
end oxcwxwpsbj;

library ieee;
use ieee.std_logic_1164.all;

entity u is
  port (xol : buffer std_logic);
end u;

library ieee;
use ieee.std_logic_1164.all;

architecture zgyd of u is
  signal svgosinske : std_logic;
  signal wmpspyiptc : std_logic;
  signal ul : std_logic;
begin
  j : entity work.f
    port map (tiutoesdj => ul, uc => xol);
  a : entity work.f
    port map (tiutoesdj => xol, uc => xol);
  gpnosdref : entity work.f
    port map (tiutoesdj => wmpspyiptc, uc => svgosinske);
end zgyd;



-- Seed after: 6600642767127755466,9127757137519758991
