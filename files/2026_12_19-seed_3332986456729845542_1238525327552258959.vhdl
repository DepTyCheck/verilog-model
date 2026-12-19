-- Seed: 3332986456729845542,1238525327552258959

library ieee;
use ieee.std_logic_1164.all;

entity rn is
  port (o : in real; mjolsqskg : out bit_vector(0 to 2); jup : linkage time; mjg : out std_logic_vector(1 downto 4));
end rn;

architecture bmum of rn is
  
begin
  -- Single-driven assignments
  mjolsqskg <= ('1', '1', '1');
  
  -- Multi-driven assignments
  mjg <= mjg;
end bmum;

entity og is
  port (siovuwdqe : in real_vector(3 to 4); r : inout real_vector(4 downto 1); xpcodd : out real; pnqdpe : inout real);
end og;

library ieee;
use ieee.std_logic_1164.all;

architecture cjdmgxslxf of og is
  signal wkccpadcbz : std_logic_vector(1 downto 4);
  signal ws : time;
  signal o : bit_vector(0 to 2);
  signal jaxgenhybh : std_logic_vector(1 downto 4);
  signal qfzed : time;
  signal dpwezo : bit_vector(0 to 2);
  signal g : std_logic_vector(1 downto 4);
  signal bv : time;
  signal oox : bit_vector(0 to 2);
begin
  rpxbbkg : entity work.rn
    port map (o => pnqdpe, mjolsqskg => oox, jup => bv, mjg => g);
  zvswv : entity work.rn
    port map (o => pnqdpe, mjolsqskg => dpwezo, jup => qfzed, mjg => jaxgenhybh);
  sb : entity work.rn
    port map (o => pnqdpe, mjolsqskg => o, jup => ws, mjg => wkccpadcbz);
  
  -- Single-driven assignments
  xpcodd <= pnqdpe;
end cjdmgxslxf;



-- Seed after: 8869207560011295428,1238525327552258959
