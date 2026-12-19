-- Seed: 12373504928446475796,1238525327552258959

entity ys is
  port (swnk : out boolean_vector(3 downto 2); fu : out bit);
end ys;

architecture zqsy of ys is
  
begin
  -- Single-driven assignments
  fu <= '1';
  swnk <= (TRUE, FALSE);
end zqsy;

entity aeod is
  port (vtapbwsn : out bit; mm : in real; dwtj : linkage bit);
end aeod;

architecture m of aeod is
  signal nwjkiddr : bit;
  signal wgqil : boolean_vector(3 downto 2);
  signal trtyfhup : boolean_vector(3 downto 2);
  signal u : bit;
  signal ezxwrtitf : boolean_vector(3 downto 2);
begin
  en : entity work.ys
    port map (swnk => ezxwrtitf, fu => u);
  vs : entity work.ys
    port map (swnk => trtyfhup, fu => vtapbwsn);
  stpi : entity work.ys
    port map (swnk => wgqil, fu => nwjkiddr);
end m;

entity wa is
  port (gfzpdnzjqi : buffer bit; pm : out bit; xhfvkprix : linkage boolean; mrc : buffer severity_level);
end wa;

architecture izynmvjt of wa is
  signal tbveulqw : real;
  signal ojhf : bit;
  signal oor : boolean_vector(3 downto 2);
begin
  ixcdnpiz : entity work.ys
    port map (swnk => oor, fu => ojhf);
  muttianx : entity work.aeod
    port map (vtapbwsn => pm, mm => tbveulqw, dwtj => gfzpdnzjqi);
  
  -- Single-driven assignments
  mrc <= FAILURE;
end izynmvjt;



-- Seed after: 11658433454279276317,1238525327552258959
