-- Seed: 10677127933459882727,11247572906553390835

library ieee;
use ieee.std_logic_1164.all;

entity jlcsukiv is
  port (zlry : linkage std_logic_vector(3 downto 0); owr : inout real);
end jlcsukiv;

architecture e of jlcsukiv is
  
begin
  
end e;

library ieee;
use ieee.std_logic_1164.all;

entity idmq is
  port (tkkpltsx : buffer integer; nphlgdg : out std_logic_vector(2 downto 4); smzts : inout real; dcpsxcaa : in bit_vector(3 downto 4));
end idmq;

library ieee;
use ieee.std_logic_1164.all;

architecture heuc of idmq is
  signal mdh : real;
  signal z : std_logic_vector(3 downto 0);
  signal tqhsumipjx : real;
  signal dsfij : real;
  signal iliz : std_logic_vector(3 downto 0);
begin
  dbzsntw : entity work.jlcsukiv
    port map (zlry => iliz, owr => dsfij);
  c : entity work.jlcsukiv
    port map (zlry => iliz, owr => tqhsumipjx);
  yuywszjhk : entity work.jlcsukiv
    port map (zlry => z, owr => mdh);
  y : entity work.jlcsukiv
    port map (zlry => z, owr => smzts);
  
  -- Multi-driven assignments
  nphlgdg <= (others => '0');
end heuc;



-- Seed after: 4261021535143163679,11247572906553390835
