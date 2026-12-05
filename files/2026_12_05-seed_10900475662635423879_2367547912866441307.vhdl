-- Seed: 10900475662635423879,2367547912866441307

entity g is
  port (taaqhzt : buffer real_vector(2 downto 3));
end g;

architecture d of g is
  
begin
  -- Single-driven assignments
  taaqhzt <= (others => 0.0);
end d;

entity yesdr is
  port (e : out bit_vector(4 to 3));
end yesdr;

architecture q of yesdr is
  signal cbbkdoho : real_vector(2 downto 3);
  signal c : real_vector(2 downto 3);
  signal pv : real_vector(2 downto 3);
  signal ccqglhn : real_vector(2 downto 3);
begin
  l : entity work.g
    port map (taaqhzt => ccqglhn);
  gcmmrlpjnm : entity work.g
    port map (taaqhzt => pv);
  wpwdhafle : entity work.g
    port map (taaqhzt => c);
  tltkl : entity work.g
    port map (taaqhzt => cbbkdoho);
end q;



-- Seed after: 587034607654985346,2367547912866441307
