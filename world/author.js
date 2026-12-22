// Who made this. The story "Author", the About panel and the end of "All time" are written from here,
// so a new job, paper or profile only has to be entered once.
(root => {
  const Author = {
    name: 'Fabio Votta',
    role: 'Dr. Fabio Votta is a postdoctoral researcher in political communication at the University of Amsterdam (ASCoR). He studies political microtargeting and digital campaigns.',
    links: [   // name, handle, address; the first four are shown most prominently
      ['GitHub', 'favstats', 'https://github.com/favstats'],
      ['Website', 'favstats.eu', 'https://favstats.eu/'],
      ['Bluesky', '@favstats.eu', 'https://bsky.app/profile/favstats.eu'],
      ['Google Scholar', 'Fabio Votta', 'https://scholar.google.com/citations?user=ZAGacR0AAAAJ'],
      ['LinkedIn', 'Dr. Fabio Votta', 'https://www.linkedin.com/in/dr-fabio-votta-81a862131'],
      ['X', '@favstats', 'https://x.com/favstats'],
      ['ORCID', '0000-0002-3143-5942', 'https://orcid.org/0000-0002-3143-5942'],
      ['Buy Me a Coffee', 'favstats', 'https://buymeacoffee.com/favstats']],
    papers: [   // short title, full title, where, address
      ['Who Do Parties Target?', 'Who Do Parties Target?', 'Routledge, 2026', 'https://doi.org/10.4324/9781003359524-17'],
      ['Visual AI in the 2025 German election', 'Party Equalization or Normalization Through Visual Generative AI in the 2025 German Federal Election', 'Media and Communication, 2026', 'https://doi.org/10.17645/mac.11859'],
      ['The Cost of Reach', 'The Cost of Reach: Testing the Role of Ad Delivery Algorithms in Online Political Campaigns', 'Political Communication, 2024', 'https://doi.org/10.1080/10584609.2024.2439317'],
      ['Who Does(n’t) Target You?', 'Who Does(n’t) Target You? Mapping the Worldwide Usage of Online Political Microtargeting', 'Journal of Quantitative Description, 2024', 'https://doi.org/10.51685/jqd.2024.010'],
      ['Accepting Exclusion', 'Accepting Exclusion: Examining the (Un)Intended Consequences of Data-Driven Campaigns', 'Media and Communication, 2024', 'https://doi.org/10.17645/mac.8685'],
      ['Going Micro to Go Negative?', 'Going Micro to Go Negative? Targeting Toxicity using Facebook and Instagram Ads', 'Computational Communication Research, 2023', 'https://doi.org/10.5117/CCR2023.1.001.VOTT']],
    packages: [   // name, what it does, address
      ['metatargetr', 'Meta ad data, with Philipp Mendoza', 'https://github.com/favstats/metatargetr'],
      ['peRspective', 'Scores toxic language', 'https://github.com/favstats/peRspective'],
      ['dashboardr', 'Dashboards from R code', 'https://github.com/favstats/dashboardr'],
      ['liads', 'LinkedIn’s ad library', 'https://github.com/favstats/liads'],
      ['atrrr', 'Bluesky, with J. Gruber and B. Guinaudeau', 'https://github.com/JBGruber/atrrr'],
      ['reclamer', 'Dutch political ad spending', 'https://github.com/favstats/reclamer']],
    trackers: [
      ['CampAIgn Tracker', 'AI in election campaigns', 'https://campaigntracker.app/'],
      ['campaigntracker.de', 'German election 2025', 'https://www.campaigntracker.de/'],
      ['campaigntracker.nl', 'Dutch election 2025', 'https://www.campaigntracker.nl/'],
      ['Dutch ad spend tracker', 'Where the money went after the ad ban', 'https://favstats.github.io/reclamer/']],
    data: [
      ['meta_ad_targeting', 'Targeting files, page info and this page', 'https://github.com/favstats/meta_ad_targeting'],
      ['meta_ad_reports2', 'Spending reports since July 2025', 'https://github.com/favstats/meta_ad_reports2'],
      ['meta_ad_reports', 'Spending reports before that', 'https://github.com/favstats/meta_ad_reports'],
      ['metatargetr', 'The R package that reads all of it', 'https://github.com/favstats/metatargetr']],
    repoNote: '2023 stands out: that year brought one targeting dashboard for nearly every country.'
  };
  if (typeof module == 'object' && module.exports) module.exports = Author; else root.Author = Author;
})(globalThis);
