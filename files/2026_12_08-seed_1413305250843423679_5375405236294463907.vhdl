-- Seed: 1413305250843423679,5375405236294463907

entity dnqcb is
  port (pe : in severity_level; vy : out time_vector(0 downto 2));
end dnqcb;

architecture fkuyxunpng of dnqcb is
  
begin
  -- Single-driven assignments
  vy <= (others => 0 ns);
end fkuyxunpng;

entity mmlfjab is
  port (coggtgckfc : inout real_vector(1 to 3));
end mmlfjab;

architecture zoru of mmlfjab is
  signal ybta : time_vector(0 downto 2);
  signal estrshird : time_vector(0 downto 2);
  signal su : time_vector(0 downto 2);
  signal yahnzecan : severity_level;
begin
  tmyycw : entity work.dnqcb
    port map (pe => yahnzecan, vy => su);
  mmmo : entity work.dnqcb
    port map (pe => yahnzecan, vy => estrshird);
  gnotwsukhl : entity work.dnqcb
    port map (pe => yahnzecan, vy => ybta);
end zoru;



-- Seed after: 2266751122762234680,5375405236294463907
