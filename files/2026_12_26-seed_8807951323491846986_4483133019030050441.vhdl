-- Seed: 8807951323491846986,4483133019030050441

library ieee;
use ieee.std_logic_1164.all;

entity ybvako is
  port (rlwbnba : buffer std_logic; i : out std_logic_vector(2 downto 4); nyro : inout std_logic);
end ybvako;

architecture kcryf of ybvako is
  
begin
  -- Multi-driven assignments
  nyro <= nyro;
end kcryf;

library ieee;
use ieee.std_logic_1164.all;

entity avjk is
  port ( jak : buffer std_logic_vector(1 downto 3)
  ; yxqynq : in string(3 downto 2)
  ; ucfvan : in integer_vector(3 to 2)
  ; jxtal : buffer bit_vector(0 downto 2)
  );
end avjk;

library ieee;
use ieee.std_logic_1164.all;

architecture cfeipb of avjk is
  signal qdpuka : std_logic;
  signal vpxuic : std_logic_vector(2 downto 4);
  signal pz : std_logic;
  signal adnvpe : std_logic;
begin
  pg : entity work.ybvako
    port map (rlwbnba => adnvpe, i => jak, nyro => adnvpe);
  ym : entity work.ybvako
    port map (rlwbnba => pz, i => vpxuic, nyro => qdpuka);
  
  -- Single-driven assignments
  jxtal <= jxtal;
  
  -- Multi-driven assignments
  vpxuic <= jak;
end cfeipb;

library ieee;
use ieee.std_logic_1164.all;

entity fljsyiqqbq is
  port (evxhx : inout character; drgik : linkage std_logic);
end fljsyiqqbq;

library ieee;
use ieee.std_logic_1164.all;

architecture mrgdmz of fljsyiqqbq is
  signal cekpe : std_logic;
  signal hhskzmb : std_logic;
  signal cnniysy : bit_vector(0 downto 2);
  signal jbxqqv : integer_vector(3 to 2);
  signal cklvsa : string(3 downto 2);
  signal mq : std_logic_vector(2 downto 4);
begin
  ufwvxloh : entity work.avjk
    port map (jak => mq, yxqynq => cklvsa, ucfvan => jbxqqv, jxtal => cnniysy);
  xcbdyjutqv : entity work.ybvako
    port map (rlwbnba => hhskzmb, i => mq, nyro => hhskzmb);
  czswsfrpv : entity work.ybvako
    port map (rlwbnba => cekpe, i => mq, nyro => hhskzmb);
  
  -- Single-driven assignments
  cklvsa <= cklvsa;
  jbxqqv <= (others => 0);
  evxhx <= evxhx;
  
  -- Multi-driven assignments
  mq <= mq;
  hhskzmb <= 'W';
  mq <= mq;
  mq <= (others => '0');
end mrgdmz;



-- Seed after: 5833219267960883929,4483133019030050441
