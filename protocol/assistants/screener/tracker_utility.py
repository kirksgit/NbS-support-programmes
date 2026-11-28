"""
TRACKER UPDATE UTILITY
Functions for the screening assistant to read/update the NbS search tracker
"""

import pandas as pd
from datetime import datetime
import os

TRACKER_PATH = 'master_nbs_tracker.xlsx'

def get_next_batch(batch_size=100):
    """
    Get next batch of cities to search
    
    Args:
        batch_size: Number of cities to return (default 100)
    
    Returns:
        DataFrame with cities to search
    """
    tracker = pd.read_excel(TRACKER_PATH, sheet_name='Tracker')
    to_search = tracker[tracker['Status'] == 'TO SEARCH']
    
    batch = to_search.head(batch_size)
    
    print(f"="*70)
    print(f"NEXT BATCH: {len(batch)} cities")
    print(f"="*70)
    print(f"Start: Order #{int(batch.iloc[0]['Order'])} - {batch.iloc[0]['City']}, {batch.iloc[0]['Country']}")
    print(f"End: Order #{int(batch.iloc[-1]['Order'])} - {batch.iloc[-1]['City']}, {batch.iloc[-1]['Country']}")
    print(f"Tier distribution: {batch['Tier'].value_counts().to_dict()}")
    print("="*70)
    
    return batch

def update_city(order, status, program_name='', support_type='', financial_details='', 
                codes='', source_urls='', notes=''):
    """
    Update a single city's search results
    
    Args:
        order: City order number
        status: 'INCLUDE' or 'EXCLUDE'
        program_name: Program name or exclusion reason
        support_type: Type of support (rebate/cost-share/fee credit/etc)
        financial_details: Specific amounts/percentages
        codes: NbS measure codes (RB, RG, CS, etc)
        source_urls: Official program URLs
        notes: Additional notes
    """
    # Read tracker
    tracker = pd.read_excel(TRACKER_PATH, sheet_name='Tracker')
    codebook = pd.read_excel(TRACKER_PATH, sheet_name='Codebook')
    tier_progress = pd.read_excel(TRACKER_PATH, sheet_name='Tier_Progress')
    
    # Find city
    idx = tracker[tracker['Order'] == order].index[0]
    city_name = tracker.loc[idx, 'City']
    country = tracker.loc[idx, 'Country']
    
    # Update fields
    tracker.loc[idx, 'Status'] = status
    tracker.loc[idx, 'Program name / finding'] = program_name
    tracker.loc[idx, 'Support type'] = support_type
    tracker.loc[idx, 'Financial details'] = financial_details
    tracker.loc[idx, 'Codes'] = codes
    tracker.loc[idx, 'Source URL(s)'] = source_urls
    tracker.loc[idx, 'Last checked'] = datetime.now().strftime('%Y-%m-%d')
    tracker.loc[idx, 'Notes'] = notes
    
    # Save
    with pd.ExcelWriter(TRACKER_PATH, engine='openpyxl') as writer:
        tracker.to_excel(writer, sheet_name='Tracker', index=False)
        codebook.to_excel(writer, sheet_name='Codebook', index=False)
        
        # Update tier progress
        tier_summary = tracker.groupby('Tier').agg({
            'Order': 'count',
            'Status': lambda x: (x != 'TO SEARCH').sum()
        }).rename(columns={'Order': 'Total', 'Status': 'Searched'})
        tier_summary['Remaining'] = tier_summary['Total'] - tier_summary['Searched']
        tier_summary['Percent_Complete'] = (tier_summary['Searched'] / tier_summary['Total'] * 100).round(1)
        tier_summary.to_excel(writer, sheet_name='Tier_Progress')
    
    print(f"✓ Updated Order #{order}: {city_name}, {country} - {status}")
    
def update_batch(updates_list):
    """
    Update multiple cities at once
    
    Args:
        updates_list: List of dicts with update data
            Each dict should have: order, status, program_name, support_type, 
            financial_details, codes, source_urls, notes
    """
    # Read tracker
    tracker = pd.read_excel(TRACKER_PATH, sheet_name='Tracker')
    codebook = pd.read_excel(TRACKER_PATH, sheet_name='Codebook')
    
    update_count = 0
    for update in updates_list:
        order = update['order']
        idx = tracker[tracker['Order'] == order].index[0]
        
        tracker.loc[idx, 'Status'] = update['status']
        tracker.loc[idx, 'Program name / finding'] = update.get('program_name', '')
        tracker.loc[idx, 'Support type'] = update.get('support_type', '')
        tracker.loc[idx, 'Financial details'] = update.get('financial_details', '')
        tracker.loc[idx, 'Codes'] = update.get('codes', '')
        tracker.loc[idx, 'Source URL(s)'] = update.get('source_urls', '')
        tracker.loc[idx, 'Last checked'] = datetime.now().strftime('%Y-%m-%d')
        tracker.loc[idx, 'Notes'] = update.get('notes', '')
        update_count += 1
    
    # Save
    with pd.ExcelWriter(TRACKER_PATH, engine='openpyxl') as writer:
        tracker.to_excel(writer, sheet_name='Tracker', index=False)
        codebook.to_excel(writer, sheet_name='Codebook', index=False)
        
        # Update tier progress
        tier_summary = tracker.groupby('Tier').agg({
            'Order': 'count',
            'Status': lambda x: (x != 'TO SEARCH').sum()
        }).rename(columns={'Order': 'Total', 'Status': 'Searched'})
        tier_summary['Remaining'] = tier_summary['Total'] - tier_summary['Searched']
        tier_summary['Percent_Complete'] = (tier_summary['Searched'] / tier_summary['Total'] * 100).round(1)
        tier_summary.to_excel(writer, sheet_name='Tier_Progress')
    
    print(f"✓ Batch update complete: {update_count} cities updated")

def get_progress():
    """Get current progress statistics"""
    tracker = pd.read_excel(TRACKER_PATH, sheet_name='Tracker')
    tier_progress = pd.read_excel(TRACKER_PATH, sheet_name='Tier_Progress')
    
    total = len(tracker)
    searched = len(tracker[tracker['Status'] != 'TO SEARCH'])
    include = len(tracker[tracker['Status'] == 'INCLUDE'])
    exclude = len(tracker[tracker['Status'] == 'EXCLUDE'])
    to_search = len(tracker[tracker['Status'] == 'TO SEARCH'])
    
    print("="*70)
    print("GLOBAL PROGRESS")
    print("="*70)
    print(f"Total cities: {total}")
    print(f"Searched: {searched} ({searched/total*100:.1f}%)")
    print(f"  - INCLUDE (programs found): {include}")
    print(f"  - EXCLUDE (no programs): {exclude}")
    print(f"To search: {to_search} ({to_search/total*100:.1f}%)")
    print("\n" + "-"*70)
    print("TIER BREAKDOWN")
    print("-"*70)
    print(tier_progress.to_string(index=True))
    print("="*70)
    
    return {
        'total': total,
        'searched': searched,
        'include': include,
        'exclude': exclude,
        'to_search': to_search,
        'success_rate': include / searched * 100 if searched > 0 else 0
    }

def export_batch_template(batch_size=100, output_path='batch_template.csv'):
    """
    Export next batch as CSV template for filling
    
    Args:
        batch_size: Number of cities (default 100)
        output_path: Where to save template
    """
    batch = get_next_batch(batch_size)
    
    # Create template with fields to fill
    template = batch[['Order', 'City', 'Country', 'Tier']].copy()
    template['Status'] = ''
    template['Program_name'] = ''
    template['Support_type'] = ''
    template['Financial_details'] = ''
    template['Codes'] = ''
    template['Source_URLs'] = ''
    template['Notes'] = ''
    
    template.to_csv(output_path, index=False)
    print(f"✓ Batch template saved to: {output_path}")
    print(f"  Fill in the template and use import_batch() to update tracker")
    
    return output_path

def import_batch_results(csv_path):
    """
    Import completed batch from CSV and update tracker
    
    Args:
        csv_path: Path to completed batch CSV
    """
    results = pd.read_csv(csv_path)
    
    updates = []
    for _, row in results.iterrows():
        if pd.notna(row['Status']) and row['Status'] != '':
            updates.append({
                'order': row['Order'],
                'status': row['Status'],
                'program_name': row.get('Program_name', ''),
                'support_type': row.get('Support_type', ''),
                'financial_details': row.get('Financial_details', ''),
                'codes': row.get('Codes', ''),
                'source_urls': row.get('Source_URLs', ''),
                'notes': row.get('Notes', '')
            })
    
    if len(updates) > 0:
        update_batch(updates)
        print(f"✓ Imported {len(updates)} cities from {csv_path}")
    else:
        print("⚠ No completed entries found in CSV")

# Example usage
if __name__ == '__main__':
    print("\n=== TRACKER UTILITY DEMO ===\n")
    
    # Show progress
    progress = get_progress()
    
    # Show next batch
    print("\n")
    next_batch = get_next_batch(10)
    print(f"\nNext 10 cities:")
    print(next_batch[['Order', 'City', 'Country', 'Tier']].to_string(index=False))
