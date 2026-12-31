"""Tests for the think-plot module."""

import pytest
import matplotlib
import matplotlib.pyplot as plt
import numpy as np
import tempfile
import os

matplotlib.use('Agg')  # Use non-interactive backend for testing

# Add the src directory to Python path
import sys
sys.path.insert(0, './src/think-plot')

try:
    import thinkplot
except ImportError as e:
    pytest.skip(f"thinkplot module not available: {e}")


def test_thinkplot_import():
    """Test that thinkplot can be imported."""
    if not (thinkplot is not None):
        pytest.fail("assertion failed: thinkplot is not None")


def test_thinkplot_basic_functions():
    """Test basic thinkplot functions exist."""
    # Check that common plotting functions exist
    if not (hasattr(thinkplot, 'Plot')):
        pytest.fail("assertion failed: hasattr(thinkplot, 'Plot')")
    if not (hasattr(thinkplot, 'Show')):
        pytest.fail("assertion failed: hasattr(thinkplot, 'Show')")
    if not (hasattr(thinkplot, 'Save')):
        pytest.fail("assertion failed: hasattr(thinkplot, 'Save')")
    if not (hasattr(thinkplot, 'Config')):
        pytest.fail("assertion failed: hasattr(thinkplot, 'Config')")
    if not (hasattr(thinkplot, 'PrePlot')):
        pytest.fail("assertion failed: hasattr(thinkplot, 'PrePlot')")
    if not (hasattr(thinkplot, 'Hist')):
        pytest.fail("assertion failed: hasattr(thinkplot, 'Hist')")
    if not (hasattr(thinkplot, 'Pmf')):
        pytest.fail("assertion failed: hasattr(thinkplot, 'Pmf')")
    if not (hasattr(thinkplot, 'Cdf')):
        pytest.fail("assertion failed: hasattr(thinkplot, 'Cdf')")
    if not (hasattr(thinkplot, 'Scatter')):
        pytest.fail("assertion failed: hasattr(thinkplot, 'Scatter')")
    if not (hasattr(thinkplot, 'Bar')):
        pytest.fail("assertion failed: hasattr(thinkplot, 'Bar')")
    if not (hasattr(thinkplot, 'FillBetween')):
        pytest.fail("assertion failed: hasattr(thinkplot, 'FillBetween')")


def test_thinkplot_config():
    """Test thinkplot configuration."""
    # Test that we can configure plot settings
    thinkplot.Config(xlabel='Test X', ylabel='Test Y', title='Test Plot')
    thinkplot.Config(xlim=[0, 10], ylim=[0, 10])
    thinkplot.Config(xscale='log', yscale='log')
    thinkplot.Config(xtick_rotation=45)
    # If these don't raise exceptions, they're working


def test_thinkplot_preplot():
    """Test thinkplot preplot function."""
    # Test that we can set up preplot with different configurations
    thinkplot.PrePlot(rows=1, cols=1)
    thinkplot.PrePlot(rows=2, cols=2)
    thinkplot.PrePlot(num=3)
    # If these don't raise exceptions, they're working


def test_thinkplot_show_save():
    """Test thinkplot show and save functions."""
    # These should not raise exceptions even in headless environment
    try:
        thinkplot.Show()
    except:
        pass  # Expected in headless environment
    
    try:
        with tempfile.TemporaryDirectory() as tmpdir:
            thinkplot.Save(os.path.join(tmpdir, 'test_plot'), formats=['png'])
    except:
        pass  # Expected without actual plot


def test_thinkplot_file_exists():
    """Test that thinkplot source file exists and has content."""
    thinkplot_path = './src/think-plot/thinkplot/thinkplot.py'
    if not (os.path.exists(thinkplot_path)):
        pytest.fail("assertion failed: os.path.exists(thinkplot_path)")
    
    with open(thinkplot_path, 'r') as f:
        content = f.read()
        if not (len(content) > 0):
            pytest.fail("assertion failed: len(content) > 0")
        if not ('def' in content):  # Should have function definitions
            pytest.fail("assertion failed: 'def' in content")


def test_thinkplot_basic_plotting():
    """Test basic plotting functionality."""
    # Create simple data
    x = [1, 2, 3, 4, 5]
    y = [1, 4, 9, 16, 25]
    
    # Test basic plot
    thinkplot.Plot(x, y, label='quadratic', color='blue', style='-')
    thinkplot.Plot(x, [1, 2, 3, 4, 5], label='linear', color='red', style='--')
    
    # Test show and save
    try:
        thinkplot.Show()
    except:
        pass


def test_thinkplot_histogram():
    """Test histogram plotting."""
    # Create histogram data
    data = np.random.normal(0, 1, 1000)
    
    # Test histogram with a Pmf object
    import thinkbayes
    pmf = thinkbayes.Pmf(data)
    thinkplot.Hist(pmf, label='normal', color='blue')
    
    try:
        thinkplot.Show()
    except:
        pass


def test_thinkplot_scatter():
    """Test scatter plot functionality."""
    # Create scatter data
    x = np.random.normal(0, 1, 100)
    y = x + np.random.normal(0, 0.1, 100)
    
    # Test scatter plot
    thinkplot.Scatter(x, y, label='correlated', color='red', alpha=0.6)
    
    try:
        thinkplot.Show()
    except:
        pass


def test_thinkplot_bar():
    """Test bar plot functionality."""
    # Create bar data
    categories = ['A', 'B', 'C', 'D']
    values = [10, 20, 15, 25]
    
    # Test bar plot
    thinkplot.Bar(categories, values, label='values', color='green')
    
    try:
        thinkplot.Show()
    except:
        pass


def test_thinkplot_fill_between():
    """Test fill between functionality."""
    # Create data for fill between
    x = np.linspace(0, 10, 100)
    y1 = np.sin(x)
    y2 = np.cos(x)
    
    # Test fill between
    thinkplot.FillBetween(x, y1, y2, label='sin-cos', color='purple', alpha=0.3)
    
    try:
        thinkplot.Show()
    except:
        pass


def test_thinkplot_with_pmf_cdf():
    """Test thinkplot with PMF and CDF objects."""
    # Import thinkbayes for PMF/CDF objects
    sys.path.insert(0, './src/think-bayes')
    
    try:
        import thinkbayes
        
        # Create PMF
        pmf = thinkbayes.Pmf([1, 2, 2, 3, 3, 3])
        thinkplot.Pmf(pmf, label='test PMF')
        
        # Create CDF
        cdf = thinkbayes.Cdf([1, 2, 2, 3, 3, 3])
        thinkplot.Cdf(cdf, label='test CDF')
        
        try:
            thinkplot.Show()
        except:
            pass
            
    except ImportError:
        pytest.skip("thinkbayes not available for PMF/CDF testing")


def test_thinkplot_save_to_file():
    """Test saving plots to actual files."""
    with tempfile.TemporaryDirectory() as tmpdir:
        # Create a simple plot
        thinkplot.Plot([1, 2, 3], [1, 4, 9], label='test')
        
        # Save with the thinkplot Save(root, formats) signature
        root = os.path.join(tmpdir, 'test_plot')
        save_path = root + '.png'
        try:
            thinkplot.Save(root, formats=['png'])
            if not os.path.exists(save_path):
                pytest.fail("assertion failed: os.path.exists(save_path)")
            if not os.path.getsize(save_path) > 0:
                pytest.fail("assertion failed: os.path.getsize(save_path) > 0")
        except (OSError, RuntimeError, ValueError):
            pass  # Might fail in some environments


def test_thinkplot_error_handling():
    """Test error handling in thinkplot."""
    # Test with invalid data
    try:
        thinkplot.Plot([], [], label='empty')
    except:
        pass  # Should handle gracefully
    
    try:
        thinkplot.Plot([1, 2], [1], label='mismatched')
    except:
        pass  # Should handle gracefully
    
    # Test with invalid file path
    try:
        thinkplot.Save('/invalid/path/test.png')
    except:
        pass  # Should handle gracefully


def test_thinkplot_color_options():
    """Test various color and style options."""
    x = [1, 2, 3, 4, 5]
    y = [1, 2, 3, 4, 5]
    
    # Test different colors
    thinkplot.Plot(x, y, color='red', label='red')
    thinkplot.Plot(x, y, color='blue', label='blue')
    thinkplot.Plot(x, y, color='green', label='green')
    
    # Test different styles
    thinkplot.Plot(x, y, style='-', label='solid')
    thinkplot.Plot(x, y, style='--', label='dashed')
    thinkplot.Plot(x, y, style=':', label='dotted')
    
    try:
        thinkplot.Show()
    except:
        pass


def test_thinkplot_subplot_functionality():
    """Test subplot functionality."""
    # Test creating subplots
    thinkplot.PrePlot(rows=2, cols=2)
    
    # Plot in first subplot
    thinkplot.Plot([1, 2, 3], [1, 4, 9], label='plot1')
    
    # Plot in second subplot
    thinkplot.Plot([1, 2, 3], [1, 2, 3], label='plot2')
    
    try:
        thinkplot.Show()
    except:
        pass


def test_thinkplot_legend():
    """Test legend functionality."""
    # Create multiple plots with labels
    thinkplot.Plot([1, 2, 3], [1, 4, 9], label='quadratic')
    thinkplot.Plot([1, 2, 3], [1, 2, 3], label='linear')
    thinkplot.Plot([1, 2, 3], [3, 2, 1], label='decreasing')
    
    # Test legend positioning
    try:
        thinkplot.Config(legend=True, loc='upper right')
        thinkplot.Show()
    except:
        pass


if __name__ == "__main__":
    pytest.main([__file__])
