-- Seed: 2642667330196409196,12666732293717370003

entity trenz is
  port (bxxskaxt : linkage bit_vector(1 downto 4));
end trenz;

architecture vq of trenz is
  
begin
  
end vq;

library ieee;
use ieee.std_logic_1164.all;

entity eunm is
  port (kxam : out time; vqmeryzxfe : linkage std_logic_vector(4 to 1); dvhhmqg : in boolean_vector(4 to 2); ko : buffer character);
end eunm;

architecture zelm of eunm is
  signal iyrq : bit_vector(1 downto 4);
  signal kiac : bit_vector(1 downto 4);
  signal fygtkfxkqd : bit_vector(1 downto 4);
  signal isgljgpqll : bit_vector(1 downto 4);
begin
  hkme : entity work.trenz
    port map (bxxskaxt => isgljgpqll);
  evzrcjap : entity work.trenz
    port map (bxxskaxt => fygtkfxkqd);
  gmess : entity work.trenz
    port map (bxxskaxt => kiac);
  zon : entity work.trenz
    port map (bxxskaxt => iyrq);
  
  -- Single-driven assignments
  ko <= 'k';
  kxam <= 2#1.1_1_0_1_1# ns;
end zelm;

entity rfutu is
  port (utakszc : out string(2 to 5); mruhiqd : linkage boolean_vector(2 downto 1); hyhcc : inout integer);
end rfutu;

architecture ef of rfutu is
  signal fyynckkk : bit_vector(1 downto 4);
begin
  vpgr : entity work.trenz
    port map (bxxskaxt => fyynckkk);
  
  -- Single-driven assignments
  hyhcc <= 2_2_2;
  utakszc <= "brvn";
end ef;

library ieee;
use ieee.std_logic_1164.all;

entity tv is
  port (ahgei : in time; rlluabh : in time; js : out std_logic_vector(4 to 0); vhieam : linkage std_logic_vector(0 to 4));
end tv;

architecture twcxhu of tv is
  signal zrskvo : bit_vector(1 downto 4);
  signal c : bit_vector(1 downto 4);
begin
  vpmnrs : entity work.trenz
    port map (bxxskaxt => c);
  n : entity work.trenz
    port map (bxxskaxt => zrskvo);
  
  -- Multi-driven assignments
  js <= (others => '0');
  js <= "";
  js <= "";
  js <= (others => '0');
end twcxhu;



-- Seed after: 11073382239502139673,12666732293717370003
