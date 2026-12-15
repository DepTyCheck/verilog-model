-- Seed: 7969234255730536901,5055548114047852695

library ieee;
use ieee.std_logic_1164.all;

entity nea is
  port ( mqlanz : linkage real_vector(2 downto 2)
  ; hqpswleiw : inout real
  ; nbdbkiefr : buffer std_logic_vector(1 downto 1)
  ; xx : buffer integer_vector(0 downto 2)
  );
end nea;

architecture n of nea is
  
begin
  -- Single-driven assignments
  xx <= (others => 0);
  
  -- Multi-driven assignments
  nbdbkiefr <= nbdbkiefr;
  nbdbkiefr <= nbdbkiefr;
end n;

entity rr is
  port (sume : inout real);
end rr;

library ieee;
use ieee.std_logic_1164.all;

architecture eghimqfibd of rr is
  signal cmoqumkt : integer_vector(0 downto 2);
  signal lnmeb : std_logic_vector(1 downto 1);
  signal tpndulx : real_vector(2 downto 2);
  signal yqndd : integer_vector(0 downto 2);
  signal eqje : std_logic_vector(1 downto 1);
  signal dsrjygqpus : real;
  signal wpu : real_vector(2 downto 2);
  signal dahxleb : integer_vector(0 downto 2);
  signal gbixvdo : std_logic_vector(1 downto 1);
  signal fqtmwpk : real;
  signal cdxbatigu : real_vector(2 downto 2);
begin
  vqtkfn : entity work.nea
    port map (mqlanz => cdxbatigu, hqpswleiw => fqtmwpk, nbdbkiefr => gbixvdo, xx => dahxleb);
  zkocyhmvs : entity work.nea
    port map (mqlanz => wpu, hqpswleiw => dsrjygqpus, nbdbkiefr => eqje, xx => yqndd);
  bfcsf : entity work.nea
    port map (mqlanz => tpndulx, hqpswleiw => sume, nbdbkiefr => lnmeb, xx => cmoqumkt);
end eghimqfibd;



-- Seed after: 3196924259034979893,5055548114047852695
