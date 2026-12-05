-- Seed: 4697126025359421554,2367547912866441307

library ieee;
use ieee.std_logic_1164.all;

entity fhezs is
  port (lsvsikae : buffer std_logic; bvngku : out bit_vector(2 downto 0); ir : buffer bit; jlahblo : in std_logic);
end fhezs;

architecture wko of fhezs is
  
begin
  -- Single-driven assignments
  ir <= '1';
  bvngku <= bvngku;
  
  -- Multi-driven assignments
  lsvsikae <= '0';
end wko;

entity cjafbpqbht is
  port (olcrieceu : inout time; xkfh : inout integer);
end cjafbpqbht;

library ieee;
use ieee.std_logic_1164.all;

architecture jwsdqwhj of cjafbpqbht is
  signal bzkdrkso : bit;
  signal cr : bit_vector(2 downto 0);
  signal yundbiccp : std_logic;
  signal m : bit;
  signal fzkgbbrzd : bit_vector(2 downto 0);
  signal dbotphdyo : std_logic;
  signal onnk : bit;
  signal hyzkmpn : bit_vector(2 downto 0);
  signal ar : std_logic;
begin
  ufmlketq : entity work.fhezs
    port map (lsvsikae => ar, bvngku => hyzkmpn, ir => onnk, jlahblo => ar);
  gbahvhhzgb : entity work.fhezs
    port map (lsvsikae => dbotphdyo, bvngku => fzkgbbrzd, ir => m, jlahblo => yundbiccp);
  ffaftw : entity work.fhezs
    port map (lsvsikae => yundbiccp, bvngku => cr, ir => bzkdrkso, jlahblo => ar);
  
  -- Single-driven assignments
  xkfh <= 04224;
end jwsdqwhj;



-- Seed after: 15686987322886358141,2367547912866441307
